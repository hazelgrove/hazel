/* STATICS.re

      This module determines the statics semantics of a program. This
      includes the type information and the elaboration for expressions
      and patterns.

   */

open Util;

/* During a traversal of a large type there is one map in use. Accumulate
   its new infos in a table and build the search tree once. Otherwise a
   record with n² projections takes n² log n work to index its tiles.
   Publish before going into a different sort or marking an earlier info. */
module Written = {
  type t = ref(option(Hashtbl.t(Id.t, Info.t)));
  let start = pending =>
    if (Option.is_none(pending^)) {
      pending := Some(Hashtbl.create((module Id)));
    };
  let put = (pending, ids, info, m) =>
    switch (pending^) {
    | None => StaticsBase.Map.add_info(ids, info, m)
    | Some(table) =>
      List.iter(ids, ~f=key => Hashtbl.set(table, ~key, ~data=info));
      m;
    };
  let lookup_typ = (pending, m, id) =>
    switch (Option.bind(pending^, ~f=table => Hashtbl.find(table, id))) {
    | Some(Info.InfoTyp(info)) => Some(info)
    /* An entry of another sort still shadows an older type at this id. */
    | Some(_) => None
    | None => StaticsBase.Map.lookup_typ(id, m)
    };
  let publish = (pending, m) =>
    switch (pending^) {
    | None => m
    | Some(table) =>
      pending := None;
      let added = Id.Map.of_table(table);
      Id.Map.merge_skewed(m, added, ~combine=(~key as _, _, info) => info);
    };
};

/* The infos of the types gone through in one written type: of each object, by
   whether a type is expected (or one of any kind). See
   resolved_utyp_to_info_map. */
type typ_infos = {
  infos: TypWalk.visits(list((bool, Info.typ))),
  forms: Typ.normal_forms,
  pending: Written.t,
};
let new_typ_infos = ctx => {
  infos: TypWalk.visits(),
  forms: Typ.normal_forms_in(ctx),
  pending: ref(None),
};

/* A binder changes only the entries that depend on it. An outer record T
   read under a fresh rec U can still use all the results for T's fields. */
let under_type_binder = (tp, seen: typ_infos) => {
  let names = TPat.tyvars_of(tp);
  {
    infos: TypWalk.under(names, seen.infos),
    forms: Typ.under_names(names, seen.forms),
    pending: seen.pending,
  };
};
include StaticsBase;
let add_info = Map.add_info;
let add_missing_info = Map.add_missing_info;

let set_sibling_tys =
    (ctx: Ctx.t, m: Map.t, siblings: list((Exp.t, Typ.t, Typ.t => Typ.t)))
    : Map.t => {
  let unknown = Unknown(Internal) |> Typ.temp;
  let both = (a, b) =>
    Option.bind(a, ~f=a => Option.bind(b, ~f=Typ.meet(ctx, a)));
  let tys =
    List.map(siblings, ~f=((_, ty, _)) => Some(TypSource.unsourced(ty)));
  let before =
    List.folding_map(tys, ~init=Some(unknown), ~f=(met, ty) =>
      (both(met, ty), met)
    );
  let after =
    List.rev(tys)
    |> List.folding_map(~init=Some(unknown), ~f=(met, ty) =>
         (both(ty, met), met)
       )
    |> List.rev;
  let agreements =
    switch (siblings) {
    | []
    | [_] => List.map(siblings, ~f=_ => None)
    | _ => List.map2_exn(before, after, ~f=both)
    };
  List.fold2_exn(
    siblings,
    agreements,
    ~init=m,
    ~f=(m, (e, own, frame), agreed) => {
      let rec record = (e: Exp.t, sibling_ty: Typ.t, m: Map.t): Map.t => {
        let m =
          switch (Map.lookup(Exp.rep_id(e), m)) {
          | Some(Info.InfoExp(info)) =>
            Map.add_info(
              IdTagged.ids(info.user_term),
              InfoExp({
                ...info,
                sibling_ty: Some(sibling_ty),
              }),
              m,
            )
          | _ => m
          };
        switch (e.term) {
        | Parens(inner) => record(inner, sibling_ty, m)
        | _ => m
        };
      };
      switch (agreed) {
      | Some(agreed) when Option.is_some(Typ.meet(ctx, own, agreed)) =>
        record(e, frame(agreed), m)
      | _ => m
      };
    },
  );
};

let slice_var = (me: Id.t, binder: Id.t): Slicer.t => {
  syn: (_, q) =>
    Slicer.is_gap(q)
      ? Slicer.gap
      : {
        kept: Id.Set.singleton(me),
        gamma: [(binder, q)],
      },
  ana_of: [],
};

let slice_ascription = (me: Id.t, child: Id.t, ann: Typ.t): Slicer.t => {
  let cut = (eng: Slicer.engine, q) =>
    Slicer.mine(me, [eng.annotation(ann, q)]);
  {
    syn: cut,
    ana_of: [(child, cut)],
  };
};

let slice_within =
    (ctx: Ctx.t, me: Id.t, syn_ty: Typ.t, s: Slicer.t): Slicer.t => {
  ...s,
  syn: (eng, q) =>
    Slicer.is_gap(q)
      ? Slicer.gap
      : Slicer.mine(
          me,
          [
            s.syn(eng, Slicer.within(ctx, syn_ty, q)),
            Slicer.ask(eng, me, Ana, Slicer.beyond(ctx, syn_ty, q)),
          ],
        ),
};

let slice_cast_unknown =
    (ctx: Ctx.t, me: Id.t, ~ana: Typ.t, syn_ty: Typ.t, s: Slicer.t): Slicer.t => {
  let within = slice_within(ctx, me, syn_ty, s);
  let evidence = lazy(Slicer.label_evidence(ctx, ana));
  {
    ...within,
    syn: (eng, q) =>
      Slicer.is_gap(q)
        ? Slicer.gap
        : Slicer.union([
            within.syn(eng, q),
            Option.value_map(
              Lazy.force(evidence),
              ~default=Slicer.gap,
              ~f=Slicer.ask(eng, me, Ana),
            ),
          ]),
  };
};
let slice_mismatch =
    (ctx: Ctx.t, me: Id.t, ~ana: Typ.t, own_ty: Typ.t, s: Slicer.t): Slicer.t => {
  let own = lazy(Slicer.conflict_evidence(ctx, ana, own_ty));
  let expected = lazy(Slicer.conflict_evidence(ctx, own_ty, ana));
  let settled_either_way = q =>
    TypGap.leq(ctx, q, Lazy.force(own))
    && TypGap.leq(ctx, q, Lazy.force(expected));
  {
    ...s,
    syn: (eng, q) => {
      let q = TypGap.known(q);
      let shape_only =
        !List.is_empty(TypGap.children(q)) && TypGap.all_gaps(q);
      let with_expected = q =>
        TypGap.slice_join(ctx, q, Lazy.force(expected));
      let in_full = () => TypGap.slice_meet(ctx, Typ.normalize(ctx, ana), q);
      let (from_ana, from_rule) =
        if (!eng.probed(me) && settled_either_way(q)) {
          (shape_only ? TypGap.gap : q, q);
        } else {
          let from_ana =
            switch (with_expected(q)) {
            | Some(_) as joined => joined
            | None => with_expected(in_full())
            };
          (Option.value(from_ana, ~default=q), Lazy.force(own));
        };
      Slicer.mine(
        me,
        Slicer.is_gap(q)
          ? [] : [Slicer.ask(eng, me, Ana, from_ana), s.syn(eng, from_rule)],
      );
    },
  };
};

let slice_signed_members = (me: Id.t, s: Slicer.t): Slicer.t => {
  ...s,
  syn: (eng, q) => {
    let q = TypGap.known(q);
    let names =
      TypGap.rebuild_entries(TypGap.unparen(q), (_, e) =>
        TypGap.is_gap_entry(e) ? e : TypGap.without_value(e)
      );
    let shape_only =
      !List.is_empty(TypGap.children(q)) && TypGap.all_gaps(q);
    Slicer.mine(
      me,
      [
        shape_only ? Slicer.gap : Slicer.ask(eng, me, Ana, q),
        List.is_empty(TypGap.entries(q)) ? Slicer.gap : s.syn(eng, names),
      ],
    );
  },
};

let slice_join =
    (
      me: Id.t,
      ~whole: Typ.t,
      ~inner: Typ.t => Typ.t=q => q,
      ~outer: Typ.t => Typ.t=q => q,
      arms: list((Id.t, Typ.t)),
    )
    : Slicer.t => {
  syn: (eng, q) =>
    Slicer.mine(me, Slicer.split(eng, ~case=me, ~whole, arms, inner(q))),
  ana_of: List.map(arms, ~f=((id, _)) => (id, Slicer.up(me, outer))),
};

let slice_tuple =
    (
      ctx: Ctx.t,
      me: Id.t,
      ana: Typ.t,
      ~written: list(Slicer.written_entry),
      ~shell: Id.t => list(Id.t)=id => [id],
      items: list((Slicer.written_entry, option(string))),
    )
    : Slicer.t => {
  let own_place = entry =>
    Slicer.keep(
      switch (Slicer.label_marks(entry)) {
      | [] => shell(TupleEntry.value(entry))
      | marks => marks
      },
      [],
    );
  let slot_of = (i, entry, inferred) =>
    Slicer.label_index(
      ctx,
      ana,
      i,
      Option.first_some(TupleEntry.known_label_name(entry), inferred),
    );
  let expected_name = (eng, slot) =>
    Slicer.ask(
      eng,
      me,
      Ana,
      Slicer.wrap_entry(ctx, ana, slot, TypGap.without_value),
    );
  let placing = (eng, i) =>
    Slicer.labels_placing(ctx, ana, written, i)
    |> List.map(~f=((slot, marks)) =>
         Slicer.keep(marks, [expected_name(eng, slot)])
       );
  {
    syn: (eng, q) => {
      let q = Slicer.is_gap(q) ? q : Slicer.shaped(ctx, q);
      Slicer.keep(
        [me],
        List.concat_mapi(
          items,
          ~f=(i, (entry, inferred)) => {
            let asked = Slicer.slot(q, i);
            let value = TupleEntry.value(asked);
            let named = Slicer.labelled(asked);
            let from_ana = named && Option.is_some(inferred);
            TypGap.is_gap_entry(asked)
              ? []
              : Slicer.is_marker(value)
                  ? [own_place(entry)]
                  : [
                    Slicer.keep(
                      named ? Slicer.label_marks(entry) : [],
                      [
                        Slicer.ask(eng, TupleEntry.value(entry), Syn, value),
                        ...Slicer.is_gap(value)
                             ? []
                             : Slicer.labels_placing(ctx, ana, written, i)
                               |> List.map(~f=((_, marks)) =>
                                    Slicer.keep(marks, [])
                                  ),
                      ],
                    ),
                    ...from_ana
                         ? [
                           expected_name(eng, slot_of(i, entry, inferred)),
                         ]
                         : [],
                  ];
          },
        ),
      );
    },
    ana_of:
      List.mapi(items, ~f=(i, (entry, inferred)) =>
        (
          TupleEntry.value(entry),
          (eng, q) => {
            let slot = slot_of(i, entry, inferred);
            let placed_by_name =
              List.length(items) == 1
              || slot != i
              || Slicer.moved(ctx, ana, written, i);
            Slicer.keep(
              [me, ...placed_by_name ? Slicer.label_marks(entry) : []],
              [
                Slicer.ask(eng, me, Ana, Slicer.wrap_slot(ctx, ana, slot, q)),
                ...placing(eng, i),
              ],
            );
          },
        )
      ),
  };
};

let rec singleton_labels =
        (inference: option(Info.label_inference(Info.exp))): list(string) =>
  switch (inference) {
  | Some(SingletonLabelInference({ label, pre_labeled_info })) => [
      label,
      ...singleton_labels(pre_labeled_info.label_inference),
    ]
  | Some(MultiLabelInference(_))
  | None => []
  };

let slice_lifted =
    (
      ctx: Ctx.t,
      me: Id.t,
      ~parent: option(Id.t),
      ~labels: list(string),
      ~inner_labels: list(string),
      ~leaves: list((Id.t, Typ.t)),
      own_ty: Typ.t,
      s: Slicer.t,
    )
    : Slicer.t => {
  let all_labels = labels @ inner_labels;
  let in_labels = (labels, q) =>
    List.fold_right(labels, ~init=q, ~f=(l, ty) =>
      Prod([Typ.labeled_entry(l, ty)]) |> Typ.temp
    );
  let rec under = (labels, q): option(Typ.t) =>
    switch (labels, TypGap.entries(q)) {
    | ([], _) => Some(q)
    | (_, _) when Slicer.is_gap(q) => Some(TypGap.gap)
    | ([l, ...inner], [entry]) =>
      TypGap.is_gap_entry(entry)
      || Option.exists(TypGap.entry_name(entry), ~f=String.equal(l))
        ? under(inner, TupleEntry.value(entry)) : None
    | _ => None
    };
  let own_head = Typ.weak_head_normalize(ctx, own_ty);
  let labelled_itself = Option.is_some(under(all_labels, own_head));
  let lifted_part = q =>
    switch (under(all_labels, q)) {
    | Some(part)
        when !labelled_itself || Option.is_some(under(all_labels, part)) =>
      under(labels, q)
    | _ => None
    };
  let not_labelled = (eng: Slicer.engine) =>
    switch (leaves) {
    | [_, _, ..._] =>
      List.map(leaves, ~f=((leaf, ty)) =>
        Slicer.ask(eng, leaf, Syn, Slicer.outermost(ty))
      )
      |> Slicer.union
    | _ => Slicer.ask(eng, me, Syn, Slicer.outermost(own_head))
    };
  let within_labels = (eng: Slicer.engine): Slicer.engine => {
    ...eng,
    query: (id, side, q) =>
      Id.equal(id, me) && Slicer.equal_side(side, Ana)
        ? eng.query(me, Ana, in_labels(labels, q)) : eng.query(id, side, q),
  };
  {
    syn: (eng, q) =>
      switch (Slicer.is_gap(q) ? None : lifted_part(q)) {
      | Some(part) =>
        Slicer.mine(
          me,
          [
            eng.query(me, Ana, in_labels(labels, TypGap.gap)),
            Slicer.is_gap(part)
              ? Slicer.gap : s.syn(within_labels(eng), part),
            not_labelled(eng),
          ],
        )
      | None => s.syn(eng, q)
      },
    ana_of:
      Option.value_map(parent, ~default=[], ~f=parent =>
        [
          (
            parent,
            (eng: Slicer.engine, q) =>
              Slicer.is_gap(q)
                ? Slicer.gap
                : Slicer.mine(
                    me,
                    [
                      eng.query(
                        me,
                        Ana,
                        Option.is_some(lifted_part(q))
                          ? q : in_labels(all_labels, q),
                      ),
                      not_labelled(eng),
                    ],
                  ),
          ),
        ]
      )
      @ List.filter(s.ana_of, ~f=((c, _)) =>
          !Id.equal(c, me) && !Option.exists(parent, ~f=Id.equal(c))
        ),
  };
};

let first_mention = (wrapped: Exp.t, e: Exp.t, m: Map.t): option(Id.t) => {
  let binders =
    switch (Exp.term_of(wrapped)) {
    | TypFun(tp, _, _) => List.map(TPat.binders_of(tp), ~f=TPat.rep_id)
    | _ => []
    };
  let found = ref(None);
  let is_mention = (t: Typ.t) =>
    switch (Id.Map.find(m, Typ.rep_id(t))) {
    | Some(Info.InfoTyp({ user_term: { term: Var(x), _ }, ctx, _ })) =>
      Ctx.lookup_tvar_id(ctx, x)
      |> Option.exists(~f=List.mem(binders, _, ~equal=Id.equal))
    | _ => false
    };
  ignore(
    Exp.map_term(
      ~f_typ=
        (continue, t) => {
          if (Option.is_none(found^) && is_mention(t)) {
            found := Some(Typ.rep_id(t));
          };
          continue(t);
        },
      e,
    ): Exp.t,
  );
  found^;
};

let slice_implicit_typfun =
    (
      ctx: Ctx.t,
      me: Id.t,
      ~ana: Typ.t,
      ~wrapper: Id.t,
      ~binders: list(Id.t),
      ~is_expected: bool,
      ~mention: option(Id.t),
      ~conflict: Typ.t,
      ~outer: Slicer.t,
      ~inner: Slicer.t,
    )
    : Slicer.t => {
  let expected_poly =
    lazy({
      let head = MatchedTyp.head(ctx, ana);
      switch (head.term) {
      | Poly(tp, _) when is_expected => (
          TPat.binders_of(tp)
          |> List.concat_map(~f=b => IdTagged.ids(b))
          |> List.filter(~f=Id.is_implicit),
          TypGap.rebuild(head, (_, _) => TypGap.kept_marker),
        )
      | _ => ([], TypGap.gap)
      };
    });
  let lift = (eng, q) => {
    let lifted =
      Slicer.ana_of(outer, me)
      |> Option.value(~default=(eng, q) => Slicer.ask(eng, wrapper, Ana, q));
    let (binder, shape) = Lazy.force(expected_poly);
    Slicer.is_gap(q)
      ? Slicer.gap
      : Slicer.keep(
          Option.to_list(mention),
          [
            lifted(eng, q),
            List.is_empty(binder)
              ? Slicer.ask(eng, wrapper, Ana, shape) : Slicer.gap,
          ],
        );
  };
  let in_body = (f: Slicer.fn): Slicer.fn =>
    (eng, q) =>
      f(
        {
          ...eng,
          query: (id, side, q') =>
            Id.equal(id, me) && Slicer.equal_side(side, Ana)
              ? lift(eng, q') : eng.query(id, side, q'),
        },
        q,
      );
  let under_wrapper = (f: Slicer.fn): Slicer.fn =>
    (eng, q) =>
      f(
        {
          ...eng,
          query: (id, side, q') =>
            Id.equal(id, me) && Slicer.equal_side(side, Syn)
              ? in_body(inner.syn, eng, q') : eng.query(id, side, q'),
        },
        q,
      );
  {
    syn:
      Slicer.rename(
        wrapper,
        me,
        {
          syn: (eng, q) =>
            Slicer.is_gap(q)
              ? Slicer.gap
              : {
                let (binder, shape) = Lazy.force(expected_poly);
                Slicer.keep(
                  Option.to_list(mention) @ binders @ binder,
                  [
                    under_wrapper(outer.syn, eng, q),
                    Slicer.is_gap(conflict) || !eng.probed(me)
                      ? Slicer.gap : in_body(inner.syn, eng, conflict),
                    Slicer.ask(eng, wrapper, Ana, shape),
                  ],
                );
              },
          ana_of: [],
        },
      ).
        syn,
    ana_of: List.map(inner.ana_of, ~f=((id, f)) => (id, in_body(f))),
  };
};
let slice_passing_ana =
    (~around: Id.t, ~child: option(Id.t)=?, me: Id.t, s: Slicer.t): Slicer.t => {
  ...s,
  ana_of:
    List.concat_map(s.ana_of, ~f=((id, f)) =>
      Id.equal(id, me)
        ? [
          (id, (eng, q) => Slicer.ask(eng, around, Ana, q)),
          ...Option.to_list(child) |> List.map(~f=child => (child, f)),
        ]
        : [(id, f)]
    ),
};

/* A dot asks for all the labels that can follow it. Judge their kinds
   only if a type function would need to be applied at that dot. */
type product = {
  head: Typ.t,
  labels: list(string),
  to_apply: Lazy.t(list(string)),
};
let product: (typ_infos, Ctx.t, Typ.t) => product = {
  let read = (ctx, ty) => {
    let head = MatchedTyp.head(ctx, ty);
    let fields =
      switch (Typ.tuple_type(head)) {
      | Entries(ts) => List.filter_map(ts, ~f=Typ.match_tup_label)
      | NoTuple
      | MayBeTuple => []
      };
    {
      head,
      labels: List.map(fields, ~f=fst),
      to_apply:
        lazy(
          List.filter_map(fields, ~f=((name, ty)) =>
            switch (Kinding.kind_of_typ(ctx, ty)) {
            | Arrow(_) => Some(name)
            | Unknown
            | Type => None
            }
          )
        ),
    };
  };
  /* VALID while checking one written type in one scope. Each use of
     A(t) has ids of its own. They have no part in the labels or the
     shape shown in the inspector. The actual projection keeps them. */
  let scopes = ObjectTable.create();
  (seen, ctx, ty) =>
    switch (TypHash.hash(ty)) {
    | None => read(ctx, ty)
    | Some(key) =>
      let table =
        ObjectTable.find_or_add(
          scopes, TypWalk.table_for([ty], seen.infos), () =>
          Hashtbl.Poly.create()
        );
      Hashtbl.find_or_add(table, key, ~default=() =>
        read(ctx, Typ.all_ids_temp(ty))
      );
    };
};

/* The custom statics of a call's head: a builtin named by a variable, or
   the builtin value itself, which a stuck call keeps as its head after
   evaluation (#3289) */
let custom_statics_of_head =
    (ctx: Ctx.t, fn: Exp.t): option(Ctx.custom_statics) =>
  switch (Exp.strip_wrappers(fn).term) {
  | Var(v) =>
    switch (Ctx.lookup_value(ctx, v)) {
    | Some(Variable({ custom_statics, _ })) => custom_statics
    | Some(Constructor(_))
    | None => None
    }
  | BuiltinFun(name) =>
    Ctx.lookup_var(Builtins.ctx_init(None), name)
    |> Option.bind(_, ~f=(e: Ctx.var_entry) => e.custom_statics)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | DynamicErrorHole(_)
  | Deferral(_)
  | Undefined
  | Atom(_)
  | DrvQuote(_)
  | ListLit(_)
  | Constructor(_)
  | Fun(_)
  | TypFun(_)
  | Tuple(_)
  | LabelLit(_)
  | Dot(_)
  | LivelitName(_)
  | Let(_)
  | Theorem(_)
  | Forall(_)
  | FixF(_)
  | TyAlias(_)
  | Use(_)
  | Ap(_)
  | TypAp(_)
  | DeferredAp(_)
  | If(_)
  | Seq(_)
  | Test(_)
  | HintedTest(_)
  | Filter(_)
  | Closure(_)
  | Cons(_)
  | ListConcat(_)
  | UnOp(_)
  | BinOp(_)
  | Match(_)
  | TupleExtension(_)
  | Asc(_)
  | Module(_)
  | ModuleExp(_)
  | Parens(_)
  | Projector(_) => None
  };

/* Whether a branch of the ifs and cases that give `e`'s value is of unknown
   type, given the infos `e` was synthesized with. */
let rec has_branch_of_unknown_type = (ctx: Ctx.t, m: Map.t, e: Exp.t): bool => {
  let is_unknown = (branch: Exp.t) =>
    switch (Map.lookup_exp(Exp.rep_id(branch), m)) {
    | Some({ elab_syn_ty, ctx, _ }) =>
      Typ.is_unknown(MatchedTyp.head(ctx, elab_syn_ty))
    | None => false
    };
  List.exists(LabeledTupleStaticsHelpers.value_positions(e), ~f=branch =>
    is_unknown(branch) || has_branch_of_unknown_type(ctx, m, branch)
  );
};

/* Does the pattern name a field the type leaves open, including inside
   nested tuples? A written label hole (?=1, b=2) must stay on the value. */
let rec names_open_field = (ctx, p: Pat.t, ty: Typ.t): bool => {
  let named = entry => Option.is_some(TupleEntry.known_label_name(entry));
  let bare = Pat.unannotated(p);
  let source =
    switch (Pat.strip_wrappers(p).term) {
    | Asc(_, ty) => ty
    /* Only an explicit pattern ascription supplies its own type. */
    | _ => ty
    };
  switch (bare.term) {
  | Tuple(ps) =>
    let has_labeled =
      Option.is_some(LabeledTupleStaticsHelpers.labeled_pattern(bare));
    switch (Typ.tuple_type(MatchedTyp.head(ctx, source))) {
    | Entries(ts) when List.length(ts) == List.length(ps) =>
      List.exists2_exn(ps, ts, ~f=(p_entry, t_entry) =>
        has_labeled
        && Poly.equal(Typ.label_claim(t_entry), Open)
        && named(p_entry)
        || names_open_field(
             ctx,
             TupleEntry.value(p_entry),
             TupleEntry.value(t_entry),
           )
      )
    | MayBeTuple =>
      has_labeled
      && List.exists(ps, ~f=named)
      || List.exists(ps, ~f=p_entry =>
           names_open_field(ctx, TupleEntry.value(p_entry), source)
         )
    | Entries(_)
    | NoTuple => false
    };
  /* Only tuple patterns carry field labels. */
  | _ => false
  };
};

/* Check a label demand at the boundary where the definition meets the
   pattern. In (a=x,y):? the tuple under the ? supplies the labels. In
   (p:T):? it is T that comes next. Using p's labels instead could reorder
   the value before T has seen it. */
let cast_for_let_labels = (ctx, p, pat_ty, d, def_ty, m) =>
  if (names_open_field(ctx, p, def_ty)) {
    let p = Pat.strip_wrappers(p);
    let (inner, source) =
      switch (p.term) {
      | Asc(inner, ty) => (Pat.strip_wrappers(inner), ty)
      /* With no annotation the pattern meets the definition itself. */
      | _ => (p, def_ty)
      };
    let target =
      switch (Map.lookup_pat(Pat.rep_id(inner), m)) {
      | Some(info) => info.ty
      | None => pat_ty
      };
    let d =
      phys_equal(source, def_ty)
        ? d : cast_unless_equal(ctx, source, d, def_ty);
    Typ.is_consistent(ctx, source, target)
      ? cast_in_program(ascribe_argument(ctx, target), d, source, m)
      : (d, m);
  } else {
    (d, m);
  };

/* Whether every variable `p` binds is under an ascription, which alone then
   says the variable's type: what the pattern is matched with does not refine
   it, also where the ascription has a `?` in it. Nor does that reorder a
   tuple's entries, so that another of two variables with one name would be the
   last: it was settled against the pattern's own type. */
let rec ascribes_all_variables = (p: Pat.t): bool =>
  switch (p.term) {
  | Var(_) => false
  | Asc(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | Wild
  | Atom(_)
  | LabelLit(_)
  | Constructor(_) => true
  | Parens(p)
  | Projector(_, p) => ascribes_all_variables(p)
  | Tuple(ps) =>
    List.for_all(ps, ~f=entry =>
      ascribes_all_variables(TupleEntry.value(entry))
    )
  | ListLit(ps) => List.for_all(ps, ~f=ascribes_all_variables)
  | Cons(p1, p2) => ascribes_all_variables(p1) && ascribes_all_variables(p2)
  /* The head binds nothing (Pat.bindings). */
  | Ap(_, p) => ascribes_all_variables(p)
  };

/* The parts of `e` that its type does not depend on, so that a pass for the
   type alone leaves them out. This is the one place that says so: a rule goes
   to its parts as ever, and its `go` does nothing at these.
   `go` knows them by object, not by place. That is enough, as no term has one
   object in two places: substitution copies a value wherever it puts it.

   It lists the parts that are checked against a type written elsewhere. A
   labeled tuple type written there has the part looked at twice, once for its
   type alone (see the end of uexp_to_info_map). If that pass went into such
   parts of its own, the passes would double at each level of nesting.

   Nothing may read what comes of such a part, be it by way of the info map:
   `reads_binders` says that the caller reads the types that `e`'s binders have
   there. */
let parts_type_ignores =
    (~reads_binders: bool, ctx: Ctx.t, e: Exp.t): list(Exp.t) =>
  switch (e.term) {
  | Asc(e, _) => [e]
  /* A fact binds no value whose type the body could need. Only the
     full pass needs the statement, to check it and record the rule. */
  | Theorem(_, statement, _) => [statement]
  /* The binders have their types in the body from the definition, unless
     each is ascribed one. */
  | Let(p, def, _) =>
    !reads_binders && ascribes_all_variables(p) ? [def] : []
  /* A call has the type the function returns, whatever it is given. But a
     builtin with statics of its own reads the type of its argument. */
  | Ap(_, fn, arg) =>
    Option.is_none(custom_statics_of_head(ctx, fn)) ? [arg] : []
  /* What is left to give depends on which arguments are a `_`, and on their
     labels, which are not among these, but not on what the others are. Nor
     does it for those builtins, which read a type only once they have all. */
  | DeferredAp(_, args) => List.map(args, ~f=TupleEntry.value)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | DynamicErrorHole(_)
  | Deferral(_)
  | Undefined
  | Atom(_)
  | DrvQuote(_)
  | ListLit(_)
  | Constructor(_)
  | Fun(_)
  | TypFun(_)
  | Tuple(_)
  | LabelLit(_)
  | Dot(_)
  | LivelitName(_)
  | Var(_)
  | Forall(_)
  | FixF(_)
  | TyAlias(_)
  | Use(_)
  | TypAp(_)
  | If(_)
  | Seq(_)
  | Test(_)
  | HintedTest(_)
  | Filter(_)
  | Closure(_)
  | Parens(_)
  | Cons(_)
  | ListConcat(_)
  | UnOp(_)
  | BinOp(_)
  | BuiltinFun(_)
  | Match(_)
  | TupleExtension(_)
  | Module(_)
  /* Stands for a let, which has the definition as a part of its own. */
  | ModuleExp(_)
  | Projector(_) => []
  };

/* What stands for the info of a part that is left out: nothing reads it but to
   build other parts of an info that nothing reads. */
let ignored_info = (~ctx, ~ana: Typ.t, ~ancestors, e: Exp.t): Info.exp => {
  cls: Cls.Exp(Exp.cls_of_term(e.term)),
  elab_syn_ty: ana,
  syn_ty: ana,
  marks: [],
  ana,
  message: Message.Exp(Default),
  warnings: [],
  ctx,
  typ_ctx: ctx,
  co_ctx: CoCtx.empty,
  probe_targets: SubexpProbeTargets.empty,
  ancestors,
  user_term: e,
  elab_term: e,
  program: {
    program_term: e,
    inserted: [],
    co_ctx: CoCtx.empty,
    probe_targets: SubexpProbeTargets.empty,
  },
  label_inference: None,
  inferred_label: None,
  sibling_ty: None,
  slicer: Slicer.opaque,
  ana_slicer: Slicer.Made,
};

let rec annotates_parts = (ctx: Ctx.t, p: Pat.t): bool =>
  switch (Pat.term_of(p)) {
  | Asc(p, ann) =>
    !
      List.is_empty(
        TypGap.children(TypGap.unparen(Typ.weak_head_normalize(ctx, ann))),
      )
    || annotates_parts(ctx, p)
  | Parens(p)
  | Projector(_, p) => annotates_parts(ctx, p)
  | Tuple(ps) =>
    List.exists(ps, ~f=e => annotates_parts(ctx, TupleEntry.value(e)))
  | ListLit(ps) => List.exists(ps, ~f=annotates_parts(ctx))
  | Cons(p, q)
  | Ap(p, q) => annotates_parts(ctx, p) || annotates_parts(ctx, q)
  | _ => false
  };

let slice_pattern_within =
    (ctx: Ctx.t, p: Pat.t, ~ana: Typ.t, syn_ty: Typ.t, s: Slicer.t): Slicer.t => {
  let me = Pat.rep_id(p);
  let is_variable =
    switch (p.term) {
    | Var(_) => true
    | _ => false
    };
  let relabelled = q =>
    annotates_parts(ctx, p)
      ? Slicer.entries_relabelled(ctx, ~beside=syn_ty, ana, q) : TypGap.gap;
  let shares = q => {
    let relabelled = relabelled(q);
    if (Slicer.is_gap(relabelled)) {
      (q, Slicer.beyond(ctx, syn_ty, q));
    } else {
      let own = TypGap.slice_diff(ctx, q, relabelled);
      let outside =
        TypGap.slice_join(ctx, relabelled, Slicer.beyond(ctx, syn_ty, own))
        |> Option.value(~default=q);
      (own, outside);
    };
  };
  {
    ...s,
    syn: (eng, q) =>
      if (Slicer.is_gap(q)) {
        Slicer.gap;
      } else {
        let (own, outside) = shares(q);
        let own = Slicer.within(ctx, syn_ty, own);
        let expected = Slicer.ask(eng, me, Ana, outside);
        Slicer.is_gap(own) && !is_variable
          ? expected : Slicer.mine(me, [s.syn(eng, own), expected]);
      },
  };
};

let slice_lifted_pattern =
    (
      ctx: Ctx.t,
      me: Id.t,
      ~original: Id.t,
      ~labels: list(string),
      own_ty: Typ.t,
    )
    : Slicer.t => {
  let with_labels = q =>
    List.fold_right(labels, ~init=q, ~f=(l, ty) =>
      Prod([Typ.labeled_entry(l, ty)]) |> Typ.temp
    );
  let under = q =>
    List.fold(labels, ~init=q, ~f=(q, l) =>
      TypGap.named_value(q, l) |> Option.value(~default=TypGap.gap)
    );
  let not_labelled = eng =>
    Slicer.ask(
      eng,
      original,
      Syn,
      Slicer.outermost(Typ.weak_head_normalize(ctx, own_ty)),
    );
  let lifted = (eng: Slicer.engine, q, outs) =>
    Slicer.is_gap(q)
      ? Slicer.gap : Slicer.mine(me, [not_labelled(eng), ...outs]);
  {
    syn: (eng, q) =>
      lifted(
        eng,
        q,
        [
          Slicer.ask(eng, original, Syn, under(q)),
          eng.query(me, Ana, with_labels(TypGap.gap)),
        ],
      ),
    ana_of: [
      (
        original,
        (eng, q) =>
          lifted(eng, q, [Slicer.ask(eng, me, Ana, with_labels(q))]),
      ),
    ],
  };
};

let slice_list_pattern =
    (
      ctx: Ctx.t,
      me: Id.t,
      ~inner_ty: Typ.t,
      ~whole: Typ.t,
      items: list((Id.t, Typ.t)),
    )
    : Slicer.t => {
  syn: (eng, q) =>
    Slicer.keep(
      [],
      Slicer.split(eng, ~case=me, ~whole, items, Slicer.element(ctx, q)),
    ),
  ana_of:
    List.map(items, ~f=((id, _)) =>
      (
        id,
        (eng, q) => {
          let (itself, siblings) =
            List.partition_tf(items, ~f=((j, _)) => Id.equal(j, id));
          let (_, from_items) =
            siblings
            @ itself
            |> List.fold_map(
                 ~init=Slicer.beyond(ctx, inner_ty, q), ~f=(rest, (j, ty)) =>
                 (
                   Slicer.beyond(ctx, ty, rest),
                   Slicer.ask(eng, j, Syn, Slicer.within(ctx, ty, rest)),
                 )
               );
          Slicer.mine(
            me,
            [
              Slicer.ask(
                eng,
                me,
                Ana,
                Slicer.list_of(Slicer.given_by(ctx, inner_ty, q)),
              ),
              ...from_items,
            ],
          );
        },
      )
    ),
};

let slice_cons_pattern =
    (ctx: Ctx.t, me: Id.t, ~inner_ty: Typ.t, hd: Id.t, tl: Id.t): Slicer.t => {
  let from_elem = (eng, elem) =>
    Slicer.mine(
      me,
      [
        Slicer.ask(
          eng,
          me,
          Ana,
          Slicer.list_of(Slicer.given_by(ctx, inner_ty, elem)),
        ),
        Slicer.ask(eng, hd, Syn, Slicer.beyond(ctx, inner_ty, elem)),
      ],
    );
  {
    syn: (eng, q) =>
      Slicer.keep([], [Slicer.ask(eng, hd, Syn, Slicer.element(ctx, q))]),
    ana_of: [
      (hd, from_elem),
      (tl, (eng, q) => from_elem(eng, Slicer.element(ctx, q))),
    ],
  };
};

let slice_of_result = (me: Id.t): Slicer.fn =>
  (eng, q) =>
    Slicer.is_gap(q)
      ? Slicer.gap
      : Slicer.mine(me, [Slicer.ask(eng, me, Ana, Slicer.part(q, 1))]);

let names_module = (ctx: Ctx.t, name: TyVar.t): bool =>
  switch (
    Ctx.lookup_var(ctx, TyVar.written(name)),
    Ctx.lookup_tvar_id(ctx, name),
  ) {
  | (Some({ id, _ }), Some(at)) => Id.equal(id, at)
  | _ => false
  };

let rec within_module = (ctx: Ctx.t, t: Typ.t): bool =>
  switch (Typ.term_of(t)) {
  | Var(name) => names_module(ctx, name)
  | Parens(inner)
  | ProdProjection(inner, _) => within_module(ctx, inner)
  | _ => false
  };

let member_source =
    (ctx: Ctx.t, ~ana: Typ.t, def: Exp.t, m: Map.t): Slicer.type_members =>
  switch (Exp.strip_wrappers(def).term) {
  | Module(items) =>
    Declared(
      List.map(
        ModuleHelpers.collect_type_exports(ctx, ~ana, items),
        ~f=(x: ModuleHelpers.type_export) =>
        {
          Slicer.name: x.name,
          binder: x.binding_id,
          typ: x.typ,
          nested:
            switch (Id.Map.find(m, x.binding_id)) {
            | Some(Info.InfoPat(_)) => true
            | _ => false
            },
        }
      ),
    )
  | Var(rhs)
  | Constructor(rhs, _) =>
    let rhs = TyVar.of_written(rhs);
    switch (Ctx.lookup_alias(ctx, rhs), Ctx.lookup_tvar_id(ctx, rhs)) {
    | (Some(ty), Some(id)) => Renamed(Exp.rep_id(def), id, ty)
    | _ => Declared([])
    };
  | _ => Declared([])
  };

let rec pattern_spine = (p: Pat.t): list(Pat.t) =>
  switch (p.term) {
  | Parens(inner)
  | Projector(_, inner)
  | Asc(inner, _) => [p, ...pattern_spine(inner)]
  | _ => [p]
  };

let slice_type_members =
    (
      ctx: Ctx.t,
      ~ana: Typ.t,
      ~local: TyVar.t,
      ~def: Exp.t,
      p: Pat.t,
      m: Map.t,
    )
    : Map.t => {
  let source = member_source(ctx, ~ana, def, m);
  let types = Slicer.exports_type(source);
  let written = pattern_spine(p);
  let spine = List.map(written, ~f=Pat.rep_id);
  let with_members = (info: Info.pat): Info.pat => {
    ...info,
    slicer: {
      ...info.slicer,
      syn: (eng, q) =>
        !Slicer.is_gap(q)
        && Slicer.demands_types(ctx, ~name=local, ~types, ~values=info.ty, q)
          ? Slicer.keep(spine, Slicer.members(~name=local, ~source, eng, q))
          : info.slicer.syn(eng, q),
    },
  };
  Slicer.has_members(source)
    ? List.fold(written, ~init=m, ~f=(m, p) =>
        switch (Map.lookup_pat(Pat.rep_id(p), m)) {
        | Some(info) =>
          add_info(Pat.info_ids(p), Info.InfoPat(with_members(info)), m)
        | None => m
        }
      )
    : m;
};

let slice_type_decl =
    (ctx_body: Ctx.t, typat: TPat.t, decl: TypeDecl.t)
    : (list(Id.t), Slicer.fn) => {
  let binders =
    List.dedup_and_sort(
      ~compare=Id.compare,
      [TPat.rep_id(decl.binder), TPat.rep_id(typat)],
    );
  let head =
    List.is_empty(decl.params)
      ? decl.binder : TPat.temp(Param(decl.binder, decl.params));
  let rec names_alias = a =>
    switch (Typ.term_of(TypGap.unparen(a))) {
    | Var(x) =>
      Ctx.lookup_tvar_id(ctx_body, x)
      |> Option.for_all(~f=id => List.mem(binders, id, ~equal=Id.equal))
    | TypParamAp(family, _) => names_alias(family)
    | _ => true
    };
  let rec defined = (eng: Slicer.engine, a) =>
    if (Slicer.is_gap(a)) {
      Slicer.gap;
    } else {
      let o =
        eng.annotation(
          decl.def,
          Slicer.folded(a) && names_alias(a)
            ? Slicer.applied(head, decl.def, a)
            : Slicer.without_params(head, a),
        );
      let (recursive, gamma) =
        List.partition_tf(o.gamma, ~f=((b, q)) =>
          List.mem(binders, b, ~equal=Id.equal) && Slicer.folded(q)
        );
      Slicer.keep(
        Slicer.alias_head(typat),
        [
          {
            ...o,
            gamma,
          },
          ...Slicer.folded(a) || Slicer.closed_rec(a)
               ? [] : List.map(recursive, ~f=((_, q)) => defined(eng, q)),
        ],
      );
    };
  (binders, defined);
};

let slice_type_params = (me: Id.t, typat: TPat.t): list((Id.t, Slicer.fn)) =>
  List.map(Slicer.alias_params(typat), ~f=b =>
    (
      b,
      (_, q) =>
        Slicer.is_gap(q)
          ? Slicer.gap : Slicer.keep([me, ...Slicer.alias_head(typat)], []),
    )
  );

let slice_alias =
    (me: Id.t, ctx_body: Ctx.t, typat: TPat.t, decl: TypeDecl.t, body: Id.t)
    : Slicer.t => {
  let (binders, defined) = slice_type_decl(ctx_body, typat, decl);
  {
    syn: (eng, q) => {
      let o = Slicer.ask(eng, body, Syn, q);
      Slicer.mine(
        me,
        [
          Slicer.discharge(binders, o),
          ...Slicer.assumptions_apart(binders, ~ctx=ctx_body, o)
             |> List.map(~f=defined(eng)),
        ],
      );
    },
    ana_of: [
      (body, Slicer.up(me, Typ.subst(decl.typ, decl.binder))),
      ...List.map(binders, ~f=b =>
           (b, (eng, a) => Slicer.mine(me, [defined(eng, a)]))
         )
         @ slice_type_params(me, typat),
    ],
  };
};

type signature_line = {
  name: string,
  binder: Pat.t,
  ascribed: Pat.t,
  headers: list(Pat.t),
};

let rec signature_lines = (expanded: Exp.t): list(signature_line) => {
  let rec line = (headers, p: Pat.t) =>
    switch (p.term) {
    | Asc(binder, _)
        when ImplicitQuantification.has_implicit_id(IdTagged.ids(p)) =>
      Pat.is_var(binder)
      |> Option.map(~f=name =>
           {
             name,
             binder,
             ascribed: p,
             headers,
           }
         )
      |> Option.to_list
    | Asc(inner, _)
    | Ap(inner, _) => line([p, ...headers], inner)
    | Parens(inner)
    | Projector(_, inner) => line(headers, inner)
    | _ => []
    };
  switch (expanded.term) {
  | Let(p, _, body) => line([], p) @ signature_lines(body)
  | TyAlias(_, _, body) => signature_lines(body)
  | _ => []
  };
};

let slice_signature_lines =
    (ctx: Ctx.t, me: Id.t, signature: Typ.t, expanded: Exp.t, m: Map.t): Map.t => {
  let entries = TypGap.entries(signature);
  let leaving =
    Typ.normalize(~expand=name =>
      Option.is_none(Ctx.lookup_tvar(ctx, name))
    );
  signature_lines(expanded)
  |> List.concat_map(~f=line =>
       List.map([line.ascribed, ...line.headers], ~f=p => (line, p))
     )
  |> List.fold(~init=m, ~f=(m, ({ name, binder, ascribed, _ }, p)) =>
       switch (Map.lookup_pat(Pat.rep_id(p), m)) {
       | Some(info) =>
         let cut = (eng, q) =>
           Slicer.keep(
             [Pat.rep_id(ascribed), Pat.rep_id(binder)],
             [
               Slicer.ask(
                 eng,
                 me,
                 Ana,
                 Slicer.projection(name, entries, leaving(info.ctx, q)),
               ),
             ],
           );
         add_info(
           [Pat.rep_id(p)],
           Info.InfoPat({
             ...info,
             slicer: {
               syn: cut,
               ana_of: [(Pat.rep_id(binder), cut)],
             },
           }),
           m,
         );
       | None => m
       }
     );
};

let slice_module =
    (
      ctx: Ctx.t,
      me: Id.t,
      ~signature: Typ.t,
      ~actual: Typ.t,
      ~written: list(string),
      ~placed: list(string),
      expanded: Id.t,
    )
    : Slicer.t => {
  let pass = Slicer.pass(me, expanded);
  let by_position =
    lazy({
      let expected = TypGap.entries(Slicer.shaped(ctx, signature));
      List.length(expected) > 1
      && List.length(expected) == List.length(written)
      && List.exists(expected, ~f=e => !Slicer.labelled(e));
    });
  let moved = name => {
    let at = names =>
      List.findi(names, ~f=(_, n) => String.equal(n, name))
      |> Option.map(~f=fst);
    !Option.equal(Int.equal, at(written), at(placed));
  };
  let placing = (eng, q) =>
    TypGap.entries(q)
    |> List.filter(~f=e => !TypGap.is_gap_entry(e))
    |> List.filter_map(~f=TypGap.entry_name)
    |> List.filter(~f=moved)
    |> List.map(~f=name =>
         Slicer.ask(
           eng,
           me,
           Ana,
           TypGap.rebuild_entries(TypGap.unparen(signature), (_, e) =>
             Option.exists(TypGap.entry_name(e), ~f=String.equal(name))
               ? TypGap.without_value(e) : TypGap.gap_entry
           ),
         )
       );
  {
    ...pass,
    syn: (eng, q) =>
      if (Slicer.is_gap(q)) {
        Slicer.gap;
      } else if (!eng.probed(me)
                 && Slicer.members_annotated(ctx, signature, actual)) {
        Slicer.mine(me, [Slicer.ask(eng, me, Ana, q)]);
      } else {
        Slicer.keep(
          [],
          [
            pass.syn(eng, q),
            Lazy.force(by_position)
              ? pass.syn(
                  eng,
                  TypGap.rebuild_entries(TypGap.unparen(actual), (_, e) =>
                    TypGap.without_value(e)
                  ),
                )
              : Slicer.gap,
            ...placing(eng, q),
          ],
        );
      },
  };
};

let slice_sugared = (p: Pat.t, ~f_name: Pat.t, ~def: Exp.t, m: Map.t): Map.t => {
  let (args, ret_ty) =
    switch (FunctionSugar.detect(p)) {
    | Some((_, args, ret_ty)) => (args, ret_ty)
    | None => ([], None)
    };
  let surface =
    FunctionSugar.surface_of(p)
    @ (
      switch (ret_ty) {
      | Some(ty) => [(Id.next(Typ.rep_id(ty)), Pat.rep_id(p))]
      | None => []
      }
    );
  let lift = (surface, ancestors) =>
    List.concat_map(ancestors, ~f=a =>
      switch (List.Assoc.find(surface, a, ~equal=Id.equal)) {
      | Some(user) => [user, a]
      | None => [a]
      }
    );
  let m =
    List.fold(surface, ~init=m, ~f=(m, (inner, user)) =>
      switch (Map.lookup_exp(inner, m)) {
      | Some(info) =>
        add_info(
          [inner],
          Info.InfoExp({
            ...info,
            ancestors: [user, Pat.rep_id(f_name), ...info.ancestors],
          }),
          m,
        )
      | None => m
      }
    );
  List.fold(
    [Exp.rep_id(def), ...List.map(args, ~f=Pat.rep_id)],
    ~init=m,
    ~f=(m, id) =>
    switch (Id.Map.find(m, id)) {
    | Some(Info.InfoExp(info)) =>
      add_info(
        [id],
        Info.InfoExp({
          ...info,
          ancestors: lift(surface, info.ancestors),
        }),
        m,
      )
    | Some(Info.InfoPat(info)) =>
      add_info(
        [id],
        Info.InfoPat({
          ...info,
          ancestors:
            lift(
              List.filter(surface, ~f=((inner, _)) =>
                List.find(info.ancestors, ~f=a => !Id.equal(a, id))
                |> Option.exists(~f=Id.equal(inner))
              ),
              info.ancestors,
            ),
        }),
        m,
      )
    | _ => m
    }
  );
};

let slice_types = (syn: Slicer.fn): Slicer.t => {
  syn,
  ana_of: [],
};

let slice_components = (me: Id.t, utyp: Typ.t): Slicer.fn =>
  (eng, q) => {
    let term = Typ.term_of(utyp);
    let only_poly = List.exists(TypGap.children(q), ~f=TypGap.is_marker);
    let shell =
      switch (term) {
      | Poly(tp, _) when ImplicitQuantification.is_implicit_tpat(tp) =>
        let binders = List.map(TPat.binders_of(tp), ~f=TPat.rep_id);
        [me, ...only_poly ? [] : binders];
      | Poly(tp, _) when only_poly => [
          me,
          ...List.map(TPat.binders_of(tp), ~f=TPat.rep_id),
        ]
      | Poly(tp, _)
      | TypAbs(tp, _)
      | Rec(tp, _) => [me, ...Slicer.binder_shape(tp)]
      | _ => [me]
      };
    let q = TypGap.unparen(q);
    switch (term, Typ.term_of(q)) {
    | (Prod(items), Prod(asked))
        when List.length(items) == List.length(asked) =>
      Slicer.mine(
        me,
        List.map2_exn(items, asked, ~f=(item, asked) =>
          TypGap.is_gap_entry(asked)
            ? Slicer.gap
            : Slicer.is_marker(TupleEntry.value(asked))
                ? Slicer.keep(Slicer.label_marks(item), [])
                : Slicer.keep(
                    Slicer.labelled(asked) ? Slicer.label_marks(item) : [],
                    [
                      Slicer.ask(
                        eng,
                        Typ.rep_id(TupleEntry.value(item)),
                        Syn,
                        TupleEntry.value(asked),
                      ),
                    ],
                  )
        ),
      )
    | (Prod(items), _) =>
      Slicer.mine(
        me,
        List.map(
          items,
          ~f=item => {
            let value = TupleEntry.value(item);
            Slicer.keep(
              Slicer.label_marks(item),
              [Slicer.ask(eng, Typ.rep_id(value), Syn, value)],
            );
          },
        ),
      )
    | _ =>
      let ts = TypGap.children(utyp);
      let qs =
        switch (term, Typ.term_of(q)) {
        | (Sum(_), Sum(_)) => TypGap.children(Slicer.aligned(utyp, q))
        | (TypAbs(_), TypAbs(_)) => TypGap.children(q)
        | (TypAbs(_), _) => [q]
        | _ => TypGap.children(q)
        };
      let qs = List.map(qs, ~f=q => TypGap.is_marker(q) ? TypGap.gap : q);
      let asked = List.length(ts) == List.length(qs) ? qs : ts;
      Slicer.keep(
        shell,
        List.map2_exn(ts, asked, ~f=(t, q) =>
          Slicer.ask(eng, Typ.rep_id(t), Syn, q)
        ),
      );
    };
  };

let slice_typ_var = (ctx: Ctx.t, me: Id.t, name: TyVar.t): Slicer.fn =>
  (eng, q) =>
    switch (Ctx.lookup_tvar_id(ctx, name)) {
    | Some(id) =>
      slice_var(me, id).syn(
        eng,
        switch (Ctx.lookup_alias(ctx, name)) {
        | Some(alias) when names_module(ctx, name) =>
          Slicer.marked_members(ctx, alias, q)
        | _ => q
        },
      )
    | None => Slicer.leaf(me, q)
    };

let slice_typ_param_ap =
    (ctx: Ctx.t, me: Id.t, t1: Typ.t, t2: Typ.t): Slicer.fn => {
  let slots = TypDeferral.slots(t2);
  let deferred = TypDeferral.has_deferral(t2);
  let arguments_shell =
    (Option.is_some(TypDeferral.group(t2)) ? [Typ.rep_id(t2)] : [])
    @ List.filter_map(slots, ~f=slot =>
        switch (Typ.term_of(slot)) {
        | Deferral => Some(Typ.rep_id(slot))
        | _ => None
        }
      );
  let instance = (eng: Slicer.engine, q) => {
    let q =
      switch (Typ.term_of(q)) {
      | TypAbs(_, body) when deferred => body
      | _ => q
      };
    let qa =
      switch (Typ.term_of(TypGap.unparen(Typ.weak_head_normalize(ctx, t1)))) {
      | Rec(_, { term: TypAbs(p, body), _ })
      | TypAbs(p, body) =>
        let qs = snd(Slicer.instance(ctx, TPat.tyvars_of(p), body, q));
        List.length(slots) == List.length(qs)
          ? qs : List.map(slots, ~f=TypGap.known);
      | _ => List.map(slots, ~f=TypGap.known)
      };
    Slicer.mine(
      me,
      [
        Slicer.ask(eng, Typ.rep_id(t1), Syn, q),
        ...List.map2_exn(slots, qa, ~f=(slot, q) =>
             Slicer.ask(eng, Typ.rep_id(slot), Syn, q)
           ),
      ]
      @ [Slicer.keep(arguments_shell, [])],
    );
  };
  let folded = (eng: Slicer.engine, q) => {
    let qa = Slicer.part(q, 1);
    let family = Slicer.part(q, 0);
    let qf =
      Slicer.is_gap(family)
        ? family
        : TypGap.with_deferrals_read(
            ~written=TypGap.unparen(t1),
            TypGap.unparen(family),
            TypGap.unparen(qa),
          );
    let arity_only =
      Slicer.is_gap(qa) && Option.is_some(TypDeferral.group(t2));
    let head =
      switch (Typ.term_of(TypGap.unparen(t1))) {
      | Var(name) when !Slicer.is_gap(qf) =>
        Ctx.lookup_tvar_id(ctx, name)
        |> Option.map(~f=id =>
             {
               Slicer.kept: Id.Set.singleton(Typ.rep_id(t1)),
               gamma: [(id, q)],
             }
           )
      | _ => None
      };
    Slicer.mine(
      me,
      [
        switch (head) {
        | Some(o) => o
        | None =>
          Slicer.is_gap(qf) && !Slicer.is_gap(qa)
            ? Slicer.keep([Typ.rep_id(t1)], [])
            : Slicer.ask(eng, Typ.rep_id(t1), Syn, qf)
        },
        arity_only ? Slicer.gap : Slicer.ask(eng, Typ.rep_id(t2), Syn, qa),
        Slicer.keep(arity_only || deferred ? arguments_shell : [], []),
      ],
    );
  };
  (eng, q) =>
    switch (Typ.term_of(TypGap.unparen(q))) {
    | TypParamAp(_) => folded(eng, TypGap.unparen(q))
    | _ => instance(eng, TypGap.unparen(q))
    };
};

let slice_typ_projection =
    (ctx: Ctx.t, me: Id.t, utyp: Typ.t, t: Typ.t, label: Label.t): Slicer.fn => {
  let of_module = within_module(ctx, t);
  let index_in = (whole: Typ.t) =>
    Option.bind(Label.name(label), ~f=name =>
      List.findi(TypGap.entries(whole), ~f=(_, e) =>
        Option.exists(TypGap.entry_name(e), ~f=String.equal(name))
      )
    )
    |> Option.map(~f=fst);
  let projected = (eng: Slicer.engine, q: Typ.t) => {
    let whole = Typ.weak_head_normalize(ctx, t);
    let asked =
      switch (index_in(whole), Label.name(label)) {
      | (Some(_), Some(name)) when of_module => Slicer.member(name, q)
      | (Some(i), _) =>
        Slicer.wrap_entry(ctx, whole, i, TypGap.with_value(_, q))
      | (None, _) => t
      };
    Slicer.keep(
      [me, Label.rep_id(label)],
      [Slicer.ask(eng, Typ.rep_id(t), Syn, asked)],
    );
  };
  (eng, q) =>
    switch (Typ.term_of(TypGap.unparen(q))) {
    | ProdProjection(qt, _) =>
      switch (index_in(qt)) {
      | Some(i) =>
        projected(
          eng,
          TupleEntry.value(Slicer.slot(TypGap.unparen(qt), i)),
        )
      | None =>
        let whole = Typ.weak_head_normalize(ctx, utyp);
        switch (Typ.term_of(whole)) {
        | ProdProjection(_) => slice_components(me, utyp, eng, q)
        | _ => projected(eng, TypGap.known(whole))
        };
      }
    | _ =>
      projected(eng, of_module ? Slicer.marked_members(ctx, utyp, q) : q)
    };
};

let slice_typ_extension =
    (ctx: Ctx.t, me: Id.t, utyp: Typ.t, t1: Typ.t, t2: Typ.t): Slicer.fn =>
  (eng, q) =>
    switch (Typ.term_of(TypGap.unparen(q))) {
    | ProdExtension(_) => slice_components(me, utyp, eng, q)
    | _ =>
      let (q1, q2) =
        Slicer.extension(ctx, t1, t2, q) |> Option.value(~default=(t1, t2));
      Slicer.mine(
        me,
        [
          Slicer.ask(eng, Typ.rep_id(t1), Syn, q1),
          Slicer.ask(eng, Typ.rep_id(t2), Syn, q2),
        ],
      );
    };

let slice_rec = (ctx: Ctx.t, me: Id.t, utyp: Typ.t, utpat: TPat.t): Slicer.t => {
  let binder = TPat.rep_id(utpat);
  {
    syn: (eng, q) =>
      slice_components(
        me,
        utyp,
        eng,
        switch (Typ.term_of(TypGap.unparen(q))) {
        | Rec(qtp, _) =>
          switch (Typ.unroll(ctx, TypGap.unparen(q))) {
          | Some(unrolled) => Typ.temp(Rec(qtp, unrolled))
          | None => q
          }
        | _ => Typ.temp(Rec(utpat, q))
        },
      ),
    ana_of: [
      (
        binder,
        (eng, q) => {
          let own =
            switch (Typ.term_of(TypGap.unparen(q))) {
            | Var(v) =>
              List.mem(TPat.tyvars_of(utpat), v, ~equal=TyVar.equal)
            | _ => false
            };
          Slicer.is_gap(q)
            ? Slicer.gap
            : Slicer.keep(
                [me, binder],
                [Slicer.ask(eng, me, Syn, own ? utyp : q)],
              );
        },
      ),
    ],
  };
};

let slice_signature = (ctx: Ctx.t, me: Id.t, items: list(Sig.t)): Slicer.t => {
  let declared = (item: Sig.t) =>
    switch (item.term) {
    | SigLet(pat) =>
      Typ.sig_let_field(pat)
      |> Option.map(~f=((name, typ)) =>
           (name, typ, List.map(pattern_spine(pat), ~f=Pat.rep_id))
         )
    | SigModule(mp) =>
      let { name, name_pat, typ }: MPat.parts = MPat.parts(mp);
      Option.map(name, ~f=name =>
        (name, typ, [MPat.rep_id(mp), MPat.rep_id(name_pat)])
      );
    | _ => None
    };
  let types =
    List.fold(
      items,
      ~init=(ctx, []),
      ~f=((ctx, acc), item) => {
        let inside = TypeDecl.bind_sig_item(ctx, item);
        let found =
          switch (item.term) {
          | SigType(tp, t) =>
            TypeDecl.resolve(ctx, tp, t)
            |> Option.map(~f=decl => {
                 let id = IdTagged.rep_id(item);
                 let typat = TPat.to_written(tp);
                 let (binders, defined) =
                   slice_type_decl(inside, typat, decl);
                 List.map(binders, ~f=b =>
                   (
                     b,
                     (
                       (eng, a) => Slicer.keep([me, id], [defined(eng, a)])
                     ),
                   )
                 )
                 @ slice_type_params(id, typat);
               })
            |> Option.value(~default=[])
          | _ => []
          };
        (inside, found @ acc);
      },
    )
    |> snd;
  {
    syn: (eng, q) => {
      let q = TypGap.unparen(Typ.desugar_sig(ctx, q));
      Slicer.mine(
        me,
        List.filter_map(items, ~f=item =>
          Option.bind(declared(item), ~f=((name, typ, spine)) =>
            TypGap.named_entry(q, name)
            |> Option.map(~f=entry =>
                 Slicer.keep(
                   [IdTagged.rep_id(item), ...spine],
                   Option.to_list(typ)
                   |> List.map(~f=t =>
                        Slicer.ask(
                          eng,
                          Typ.rep_id(t),
                          Syn,
                          TupleEntry.value(entry),
                        )
                      ),
                 )
               )
          )
        ),
      );
    },
    ana_of: types,
  };
};

/* only_type is set when the caller reads nothing but the type of the
   expression it is working out. An expression inside a type, or inside a hole
   of any sort but expressions, has no part in that type, so the functions below
   for the other sorts then go no further than the node they are given. Patterns
   are still walked, for the types they bind.

   A label says what it is itself, so nothing inside a malformed one is walked
   either.

   All of these take only_type as a required argument, so that a new rule cannot
   forget to pass it on: one full pass where the type would do makes the time
   exponential in the nesting of recursive lets (see Let). */
let slice_ctr_name =
    (ctx: Ctx.t, name: string, ana: Typ.t, ty: option(option(Typ.t)))
    : Slicer.ctr => {
  let { entry, _ }: ConstructorStaticsHelpers.resolved =
    ConstructorStaticsHelpers.resolve(ctx, name, ana, ty);
  {
    name,
    head:
      Option.bind(entry, ~f=(e: Ctx.var_entry) =>
        Ctx.result_head_name_of(e.typ)
      ),
  };
};

let slice_ctr =
    (
      ctx: Ctx.t,
      me: Id.t,
      name: string,
      ~ana: Typ.t,
      ~resolved: Lazy.t(ConstructorStaticsHelpers.resolved),
    )
    : Slicer.t => {
  let ctr =
    lazy({
      let { entry, _ }: ConstructorStaticsHelpers.resolved =
        Lazy.force(resolved);
      let ctr: Slicer.ctr = {
        name,
        head:
          Option.bind(entry, ~f=(e: Ctx.var_entry) =>
            Ctx.result_head_name_of(e.typ)
          ),
      };
      ctr;
    });
  let instance = q =>
    switch (Lazy.force(resolved)) {
    | { entry: Some({ typ: { term: Poly(tp, body), _ }, _ }), typ, _ }
        when !ConstructorStaticsHelpers.is_poly(typ) =>
      let folded =
        Slicer.instantiated(ctx, TPat.tyvars_of(tp), body, ana, q);
      let projected = result =>
        switch (Typ.term_of(TypGap.unparen(result))) {
        | ProdProjection(_) => true
        | _ => false
        };
      switch (
        Typ.term_of(TypGap.unparen(q)),
        Typ.term_of(TypGap.unparen(ana)),
      ) {
      | (Arrow(qa, qr), Arrow(_, result))
          when !Slicer.is_gap(folded) && Slicer.is_gap(qr) =>
        Typ.temp(
          Arrow(
            TypGap.gap,
            Slicer.variant(ctx, result, Lazy.force(ctr), qa),
          ),
        )
      | (Arrow(qa, qr), Arrow(_, result))
          when !Slicer.is_gap(folded) && projected(result) =>
        Typ.temp(
          Arrow(
            TypGap.gap,
            Slicer.is_gap(qa)
              ? qr
              : TypGap.slice_join(
                  ctx,
                  Slicer.variant(ctx, result, Lazy.force(ctr), qa),
                  qr,
                )
                |> Option.value(~default=qr),
          ),
        )
      | _ when !Slicer.is_gap(folded) && projected(ana) => q
      | _ => folded
      };
    | _ => TypGap.gap
    };
  let join = (a, b) =>
    TypGap.slice_join(ctx, a, b) |> Option.value(~default=a);
  let rec in_family = (owner, q) =>
    switch (Typ.term_of(TypGap.unparen(q))) {
    | Arrow(_) =>
      TypGap.rebuild(TypGap.unparen(q), (i, part) =>
        i == 1 ? in_family(owner, part) : part
      )
    | Var(_)
    | TypParamAp(_) => Typ.unfold_to_family(ctx, ~owner, q)
    | _ => q
    };
  {
    syn: (eng, q) => {
      let ctr = Lazy.force(ctr);
      let q =
        Option.value_map(ctr.head, ~default=q, ~f=owner =>
          in_family(owner, q)
        );
      let own_type =
        Option.both(Ctx.result_head_name_of(ana), ctr.head)
        |> Option.exists(~f=((a, b)) => TyVar.equal(a, b));
      let declared = q =>
        Slicer.is_gap(q)
          ? Slicer.gap
          : {
            kept: Id.Set.singleton(me),
            gamma: Slicer.declared(ctx, ctr, q),
          };
      let { entry, marks, _ }: ConstructorStaticsHelpers.resolved =
        Lazy.force(resolved);
      let from_ana = Option.is_none(entry) && List.is_empty(marks);
      from_ana && !Slicer.reads_no_argument(ctx, ctr, q)
        ? Slicer.mine(
            me,
            [
              Slicer.ask(
                eng,
                me,
                Ana,
                join(q, Slicer.sum_head(ctx, ana, ctr)),
              ),
              own_type ? declared(q) : Slicer.gap,
            ],
          )
        : Slicer.mine(
            me,
            [declared(q), Slicer.ask(eng, me, Ana, instance(q))],
          );
    },
    ana_of: [],
  };
};

let slice_fn_position =
    (
      ctx: Ctx.t,
      me: Id.t,
      fid: Id.t,
      ~result_by_ctr: bool,
      ~ctr_ana: option((string, Typ.t)),
    )
    : Slicer.fn =>
  switch (ctr_ana) {
  | None => Slicer.made(me)
  | Some((name, ana)) =>
    let ctr = lazy(slice_ctr_name(ctx, name, ana, None));
    (
      (eng, q) =>
        if (Slicer.is_gap(q)) {
          Slicer.gap;
        } else {
          let ctr = Lazy.force(ctr);
          let qa =
            Slicer.is_gap(Slicer.part(q, 0))
              ? Slicer.part(q, 1)
              : {
                let v = Slicer.variant(ctx, ana, ctr, Slicer.part(q, 0));
                TypGap.slice_join(ctx, v, Slicer.part(q, 1))
                |> Option.value(~default=v);
              };
          let names_ctr =
            !Slicer.is_unknown(Slicer.part(q, 0))
            || result_by_ctr
            && !Slicer.is_unknown(Slicer.part(q, 1));
          Slicer.keep(
            names_ctr ? [me, fid] : [me],
            [
              Slicer.ask(
                eng,
                me,
                Ana,
                Slicer.is_gap(qa) || !names_ctr
                  ? qa
                  : TypGap.slice_join(
                      ctx,
                      qa,
                      Slicer.sum_head(ctx, ana, ctr),
                    )
                    |> Option.value(~default=qa),
              ),
            ],
          );
        }
    );
  };

let slice_ap =
    (
      ctx: Ctx.t,
      me: Id.t,
      ~fn: Id.t,
      ~fn_ty: Typ.t,
      ~arg: Id.t,
      ~fn_position: Slicer.fn,
    )
    : Slicer.t => {
  let of_fn = (i, eng, q) =>
    Slicer.mine(
      me,
      [Slicer.ask(eng, fn, Syn, Slicer.wrap(ctx, fn_ty, i, q))],
    );
  {
    syn: of_fn(1),
    ana_of: [(fn, fn_position), (arg, of_fn(0))],
  };
};

let slice_typ_ap =
    (
      ctx: Ctx.t,
      me: Id.t,
      ~fn: Id.t,
      ~literal: option((list(Id.t), Id.t)),
      ~binder: option(TPat.t),
      ~body: Typ.t,
      ~written: Typ.t,
    )
    : Slicer.t => {
  syn: (eng, q) =>
    switch (binder) {
    | None => Slicer.mine(me, [])
    | Some(tp) =>
      let binders = TPat.binders_of(tp);
      let (q_body, arg_qs) =
        Slicer.instance(
          ctx,
          List.map(binders, ~f=b =>
            TPat.tyvar_of_utpat(b)
            |> Option.value(~default=TyVar.of_written(""))
          ),
          body,
          q,
        );
      let unread = List.for_all(arg_qs, ~f=Slicer.is_gap) ? literal : None;
      let arity_read =
        List.length(binders) > 1
        && !Slicer.is_gap(q)
        && Option.is_none(unread);
      let arg_q =
        switch (arg_qs) {
        | [one] => one
        | qs when !arity_read && List.for_all(qs, ~f=Slicer.is_gap) => TypGap.gap
        | qs => TypTuple(qs) |> Typ.temp
        };
      Slicer.mine(
        me,
        [
          switch (unread) {
          | Some((typfun, written_body)) =>
            Slicer.keep(
              typfun,
              [Slicer.ask(eng, written_body, Syn, q_body)],
            )
          | None =>
            Slicer.ask(
              eng,
              fn,
              Syn,
              Slicer.is_gap(q_body) && !arity_read
                ? TypGap.gap : Poly(tp, q_body) |> Typ.temp,
            )
          },
          Slicer.is_gap(arg_q) ? Slicer.gap : eng.annotation(written, arg_q),
        ],
      );
    },
  ana_of: [(fn, Slicer.made(me))],
};

let slice_deferred_ap =
    (
      ctx: Ctx.t,
      me: Id.t,
      ~fn: Id.t,
      ~fn_ty: Typ.t,
      ~ty_in: Typ.t,
      ~fn_position: Slicer.fn,
      ~written: list(TupleEntry.t(Exp.t)),
      partial: LabeledTupleStaticsHelpers.partial_application,
    )
    : Slicer.t => {
  let args = List.map(partial.placed, ~f=snd);
  let entry_of = TupleEntry.map(Exp.rep_id);
  let written = List.map(written, ~f=entry_of);
  let deferred =
    List.filter_mapi(args, ~f=(slot, arg) =>
      Exp.deferral_number(TupleEntry.value(arg))
      |> Option.map(~f=number => (number, slot))
    )
    |> List.sort(~compare=((a, _), (b, _)) => Int.compare(a, b))
    |> List.map(~f=snd);
  let id_at = slot =>
    Exp.rep_id(TupleEntry.value(List.nth_exn(args, slot)));
  let marks_at = slot => Slicer.label_marks(List.nth_exn(args, slot));
  let domain = (at: (int, TypGap.entry) => TypGap.entry): Typ.t => {
    let shape = Slicer.shaped(ctx, ty_in);
    List.length(TypGap.entries(shape)) == List.length(args)
      ? TypGap.or_gap(TypGap.rebuild_entries(shape, at))
      : TupleEntry.value(at(0, Unlabeled(ty_in)));
  };
  let of_fn = (eng, dom, cod) =>
    Slicer.ask(
      eng,
      fn,
      Syn,
      Slicer.is_gap(dom) && Slicer.is_gap(cod)
        ? TypGap.gap
        : TypGap.rebuild(Slicer.shaped(ctx, fn_ty), (i, _) =>
            i == 0 ? dom : cod
          ),
    );
  let only = (slot, f) =>
    domain((i, field) => i == slot ? f(field) : TypGap.gap_entry);
  let placing = (eng, slot) =>
    Slicer.labels_placing(ctx, ty_in, written, slot)
    |> List.map(~f=((named, marks)) =>
         Slicer.keep(
           marks,
           [of_fn(eng, only(named, TypGap.without_value), TypGap.gap)],
         )
       );
  let by_name = slot => Slicer.moved(ctx, ty_in, written, slot);
  let left_alone =
    switch (deferred) {
    | [slot] =>
      List.nth(partial.placed, slot)
      |> Option.exists(~f=((field, _)) =>
           phys_equal(TupleEntry.value(field), partial.left)
         )
    | _ => false
    };
  {
    syn: (eng, q) =>
      if (Slicer.is_gap(q)) {
        Slicer.gap;
      } else {
        let (dom, cod) = (Slicer.part(q, 0), Slicer.part(q, 1));
        let asked = k =>
          left_alone ? Grammar.Unlabeled(dom) : Slicer.slot(dom, k);
        let wanted =
          List.mapi(deferred, ~f=(k, slot) => (slot, asked(k)))
          |> List.filter(~f=((_, e)) => !TypGap.is_gap_entry(e));
        let query =
          domain((slot, field) =>
            switch (List.Assoc.find(wanted, slot, ~equal=Int.equal)) {
            | Some(e) => TypGap.with_value(field, TupleEntry.value(e))
            | None => TypGap.gap_entry
            }
          );
        let ids = List.map(deferred, ~f=id_at);
        let only_written_labels =
          !List.is_empty(wanted)
          && List.for_all(wanted, ~f=((slot, e)) =>
               Slicer.is_gap(TupleEntry.value(e))
               && !List.is_empty(marks_at(slot))
             );
        Slicer.keep(
          [me, ...Slicer.is_gap(dom) ? List.take(ids, 1) : ids],
          [
            of_fn(eng, only_written_labels ? TypGap.gap : query, cod),
            ...List.concat_map(wanted, ~f=((slot, e)) =>
                 [
                   Slicer.keep(
                     by_name(slot) || Slicer.labelled(e)
                       ? marks_at(slot) : [],
                     [],
                   ),
                   ...placing(eng, slot),
                 ]
               ),
          ],
        );
      },
    ana_of: [
      (fn, fn_position),
      ...List.mapi(args, ~f=(slot, _) =>
           (
             id_at(slot),
             (eng, q) =>
               Slicer.keep(
                 [me, ...by_name(slot) ? marks_at(slot) : []],
                 [
                   of_fn(
                     eng,
                     Slicer.is_gap(q)
                       ? TypGap.gap : only(slot, TypGap.with_value(_, q)),
                     TypGap.gap,
                   ),
                   ...placing(eng, slot),
                 ],
               ),
           )
         ),
    ],
  };
};

let rec unannotated = (p: Pat.t): bool =>
  switch (Pat.term_of(p)) {
  | Var(_)
  | Wild
  | EmptyHole => true
  | Parens(p) => unannotated(p)
  | Asc(_, t) => Slicer.is_unknown(t)
  | Tuple(ps) => List.for_all(ps, ~f=e => unannotated(TupleEntry.value(e)))
  | _ => false
  };

let expected_supplies =
    (ctx: Ctx.t, p: Pat.t, own: Typ.t, expected: Typ.t): bool =>
  unannotated(p)
  && !Slicer.is_unknown(expected)
  && (
    Slicer.is_unknown(own)
    || Slicer.covers(ctx, expected, Slicer.written_parts(own))
  );

let slice_fun =
    (
      ctx: Ctx.t,
      me: Id.t,
      ~ana: Typ.t,
      ~mode_pat: Typ.t,
      ~recorded: bool,
      p: Info.pat,
      body: Id.t,
    )
    : Slicer.t => {
  let pid = Pat.rep_id(p.user_term);
  let from_ana = (i, eng, q) =>
    Slicer.ask(eng, me, Ana, Slicer.wrap(ctx, ana, i, q));
  let expected =
    lazy(
      !recorded && expected_supplies(ctx, p.user_term, p.syn_ty, mode_pat)
    );
  {
    syn: (eng, q) => {
      let domain = Slicer.part(q, 0);
      let written = () =>
        Slicer.asks_only_unknowns(ctx, p.ty, domain) ? TypGap.gap : domain;
      Slicer.mine(
        me,
        [
          Lazy.force(expected)
            ? from_ana(0, eng, domain) : Slicer.ask(eng, pid, Syn, written()),
          Slicer.ask(eng, body, Syn, Slicer.part(q, 1)),
        ],
      );
    },
    ana_of: [
      (
        pid,
        (eng, q) =>
          Slicer.mine(
            me,
            [
              from_ana(0, eng, Slicer.given_by(ctx, mode_pat, q)),
              Slicer.ask(eng, pid, Syn, Slicer.beyond(ctx, mode_pat, q)),
            ],
          ),
      ),
      (
        body,
        (eng, q) =>
          Slicer.keep(
            Typ.is_syn_switch(ana) ? [] : [me],
            [from_ana(1, eng, q)],
          ),
      ),
    ],
  };
};

let slice_typ_fun =
    (
      ctx: Ctx.t,
      me: Id.t,
      ~ana: Typ.t,
      ~expected: option(TPat.t),
      ~mode_body: Typ.t,
      tp: TPat.t,
      body: Id.t,
    )
    : Slicer.t => {
  let own = TPat.binders_of(tp);
  let as_expected = q => {
    let expected =
      Option.value_map(expected, ~default=[], ~f=TPat.binders_of);
    switch (List.zip(expected, own)) {
    | Unequal_lengths => q
    | Ok(pairs) =>
      let (names, binders) =
        List.filter_map(pairs, ~f=((exp_b, own_b)) =>
          Option.both(
            TPat.tyvar_of_utpat(exp_b),
            TPat.tyvar_of_utpat(own_b),
          )
          |> Option.map(~f=((name, _)) =>
               ((Var(name): Typ.term) |> Typ.temp, own_b)
             )
        )
        |> List.unzip;
      Typ.subst_many(names, binders, q);
    };
  };
  let shell = q => {
    let used = Typ.free_vars(q);
    [
      me,
      ...Slicer.binder_shape(tp)
         @ (
           List.filter(own, ~f=b =>
             Option.exists(
               TPat.tyvar_of_utpat(b),
               ~f=List.mem(used, _, ~equal=TyVar.equal),
             )
           )
           |> List.map(~f=TPat.rep_id)
         ),
    ];
  };
  {
    syn: (eng, q) => {
      let q = Slicer.body_under(tp, q);
      Slicer.keep(shell(q), [Slicer.ask(eng, body, Syn, q)]);
    },
    ana_of: [
      (
        body,
        (eng, q) =>
          Slicer.keep(
            Slicer.is_gap(Slicer.within(ctx, mode_body, q))
              ? [me] : shell(q),
            [
              Slicer.ask(
                eng,
                me,
                Ana,
                Slicer.wrap(ctx, ana, 0, as_expected(q)),
              ),
            ],
          ),
      ),
    ],
  };
};

let signed_by = (ctx: Ctx.t, def: Exp.t, ana: Typ.t, q: Typ.t): bool =>
  switch (Exp.term_of(Exp.strip_wrappers(def))) {
  | Module(_) =>
    let signed = Slicer.labels(MatchedTyp.head(ctx, ana));
    let asked = Slicer.labels(q);
    !List.is_empty(asked)
    && List.for_all(asked, ~f=l => List.mem(signed, l, ~equal=String.equal));
  | _ => false
  };

let rec placed_entries =
        (ctx: Ctx.t, p: Pat.t, e: Exp.t, m: Map.t)
        : list((Id.t, Id.t, Slicer.engine => list(Slicer.out))) => {
  let bare = Pat.strip_wrappers(p);
  let evidence = (ps, ana, ~claim, written, ~entry_label, slot, eng) =>
    Slicer.placing_evidence(ctx, ana, ~claim, written, slot)
    |> List.map(
         ~f=
           fun
           | Slicer.PlaceLabel(j) =>
             Slicer.keep(Slicer.label_marks(List.nth_exn(ps, j)), [])
           | PlaceShape(j) =>
             Slicer.ask(
               eng,
               Pat.rep_id(TupleEntry.value(List.nth_exn(ps, j))),
               Syn,
               Slicer.kept_marker,
             )
           | EntryLabel(k) => entry_label(eng, k),
       );
  let at_slots = (ps, evidence) =>
    List.mapi(ps, ~f=(slot, entry) =>
      (
        Pat.rep_id(bare),
        Pat.rep_id(TupleEntry.value(entry)),
        evidence(slot),
      )
    );
  let of_leaf = (ps, leaf: Exp.t) =>
    switch (Exp.term_of(leaf), Map.lookup_exp(Exp.rep_id(leaf), m)) {
    | (Tuple(es), Some({ ana, _ })) when List.length(es) == List.length(ps) =>
      let written = List.map(es, ~f=Slicer.exp_entry);
      let inside =
        Slicer.slots(ctx, ana, written)
        |> List.concat_mapi(~f=(slot, at) =>
             placed_entries(
               ctx,
               TupleEntry.value(List.nth_exn(ps, slot)),
               TupleEntry.value(List.nth_exn(es, at)),
               m,
             )
           );
      at_slots(
        ps,
        evidence(
          ps, ana, ~claim=TupleEntry.term_claim, written, ~entry_label=(_, k) =>
          Slicer.keep(Slicer.label_marks(List.nth_exn(es, k)), [])
        ),
      )
      @ inside;
    | (_, Some({ ana, syn_ty, _ })) =>
      let own = Slicer.shaped(ctx, syn_ty);
      let written = TypGap.entries(own);
      List.length(written) == List.length(ps)
        ? at_slots(
            ps,
            evidence(
              ps, ana, ~claim=Typ.label_claim, written, ~entry_label=(eng, k) =>
              Slicer.ask(
                eng,
                Exp.rep_id(leaf),
                Syn,
                TypGap.rebuild_entries(own, (j, entry) =>
                  j == k ? TypGap.without_value(entry) : TypGap.gap_entry
                ),
              )
            ),
          )
        : [];
    | _ => []
    };
  switch (Pat.term_of(bare)) {
  | Tuple(ps) =>
    LabeledTupleStaticsHelpers.value_leaves(e)
    |> List.concat_map(~f=of_leaf(ps))
  | _ => []
  };
};

let slice_placed_entries = (ctx: Ctx.t, p: Pat.t, e: Exp.t, m: Map.t): Map.t =>
  List.fold(
    placed_entries(ctx, p, e, m), ~init=m, ~f=(m, (tuple, entry, evidence)) =>
    switch (Id.Map.find(m, tuple)) {
    | Some(Info.InfoPat({ slicer, _ } as info)) =>
      add_info(
        [tuple],
        Info.InfoPat({
          ...info,
          slicer: Slicer.keeping_for(entry, evidence, slicer),
        }),
        m,
      )
    | _ => m
    }
  );

let slice_let =
    (
      ~expects_first_typing: bool=false,
      ctx: Ctx.t,
      me: Id.t,
      p: Pat.t,
      p_info: Info.pat,
      def: Info.exp,
      body: Id.t,
    )
    : Slicer.t => {
  let pid = Pat.rep_id(p_info.user_term);
  let did = Exp.rep_id(def.user_term);
  {
    syn: (eng, q) => Slicer.mine(me, [Slicer.ask(eng, body, Syn, q)]),
    ana_of: [
      (body, Slicer.up(me, q => q)),
      (
        pid,
        (eng, q) =>
          Slicer.mine(
            me,
            [
              signed_by(ctx, def.user_term, def.ana, q)
                ? Slicer.keep([did], [Slicer.ask(eng, did, Ana, q)])
                : Slicer.ask(
                    eng,
                    did,
                    Syn,
                    Slicer.matched_width(
                      p,
                      ~named=eng.named(def.elab_syn_ty, q),
                      q,
                    ),
                  ),
            ],
          ),
      ),
      (
        did,
        (eng, q) =>
          Slicer.mine(
            me,
            [
              Slicer.ask(
                eng,
                pid,
                Syn,
                Slicer.given_by(ctx, p_info.syn_ty, q),
              ),
              expects_first_typing
                ? Slicer.ask(
                    eng,
                    did,
                    Syn,
                    Slicer.within(
                      ctx,
                      def.ana,
                      Slicer.beyond(ctx, p_info.syn_ty, q),
                    ),
                  )
                : Slicer.gap,
            ],
          ),
      ),
    ],
  };
};

let slice_fix =
    (ctx: Ctx.t, me: Id.t, ~ana: Typ.t, p: Pat.t, ~own_ty: Typ.t, body: Id.t)
    : Slicer.t => {
  let pid = Pat.rep_id(p);
  let quantified_outside = Slicer.both_quantify(own_ty, ana);
  let binder = (eng, q) =>
    Slicer.mine(
      me,
      expected_supplies(ctx, p, own_ty, ana)
        ? [Slicer.ask(eng, me, Ana, q)]
        : quantified_outside
            ? [
              Slicer.ask(eng, me, Ana, Slicer.within(ctx, ana, q)),
              Slicer.ask(eng, pid, Syn, Slicer.beyond(ctx, ana, q)),
            ]
            : [
              Slicer.ask(eng, pid, Syn, Slicer.within(ctx, own_ty, q)),
              Slicer.ask(eng, me, Ana, Slicer.beyond(ctx, own_ty, q)),
            ],
    );
  {
    syn: binder,
    ana_of: [(pid, Slicer.up(me, q => q)), (body, binder)],
  };
};

let slice_match =
    (
      me: Id.t,
      ~whole: Typ.t,
      ~scrut: Info.exp,
      arms: list((Id.t, Typ.t)),
      ps: list(Pat.t),
    )
    : Slicer.t => {
  let branches = slice_join(me, ~whole, arms);
  {
    ...branches,
    ana_of:
      branches.ana_of
      @ List.map(ps, ~f=p =>
          (
            Pat.rep_id(p),
            (eng: Slicer.engine, q) =>
              Slicer.mine(
                me,
                [
                  Slicer.ask(
                    eng,
                    Exp.rep_id(scrut.user_term),
                    Syn,
                    Slicer.matched_width(
                      p,
                      ~named=eng.named(scrut.elab_syn_ty, q),
                      q,
                    ),
                  ),
                ],
              ),
          )
        ),
  };
};

let rec any_to_info_map =
        (
          ~only_type: bool,
          ~ctx: Ctx.t,
          ~ancestors,
          ~probe_ids: Id.Map.t(unit)=Id.Map.empty,
          any: Any.t,
          m: Map.t,
        )
        : (CoCtx.t, Any.t, Map.t) =>
  switch (any) {
  /* Whatever the sort: a type does not depend on it (see above). */
  | _ when only_type => (CoCtx.empty, any, m)
  | Exp(e) =>
    let ({ co_ctx, _ }: Info.exp, elab, m) =
      uexp_to_info_map(~ctx, ~ancestors, ~probe_ids, e, m);
    (co_ctx, Exp(elab), m);
  | Pat(p) =>
    let (_, elab, m) =
      upat_to_info_map(
        /* A pattern in a hole has no body in which to use its names. */
        ~warn_unused=false,
        ~only_type,
        ~is_synswitch=false,
        ~co_ctx=CoCtx.empty,
        ~ancestors,
        ~ctx,
        ~probe_ids,
        p,
        m,
      );
    (CoCtx.empty, Pat(elab), m);
  | TPat(tp) =>
    let m = utpat_to_info_map(~only_type, ~ctx, ~ancestors, tp, m) |> snd;
    (CoCtx.empty, TPat(tp), m);
  | Typ(ty) =>
    let m = utyp_to_info_map(~only_type, ~ctx, ~ancestors, ty, m) |> snd;
    (CoCtx.empty, Typ(ty), m);
  | Drv(drv) =>
    let (co_ctx, m) = drv_to_info_map(drv, m, ~ctx, ~ancestors, ~sort=Jdmt);
    (co_ctx, Drv(drv), m);
  | Rul(r) => rul_to_info_map(~only_type, ~ctx, ~ancestors, ~probe_ids, r, m)
  | Mod(m_term) =>
    mod_to_info_map(~only_type, ~ctx, ~ancestors, ~probe_ids, m_term, m)
  | Sig(s_term) =>
    sig_to_info_map(~only_type, ~ctx, ~ancestors, ~probe_ids, s_term, m)
  | MPat(mp_term) =>
    mpat_to_info_map(~only_type, ~ctx, ~ancestors, ~probe_ids, mp_term, m)
  | Label(l) =>
    let (co_ctx, l, m) =
      label_to_info_map(~only_type, ~ctx, ~ancestors, ~probe_ids, l, m);
    (co_ctx, Label(l), m);
  | Hyp(h) =>
    let (co_ctx, h, m) =
      hyp_to_info_map(~only_type, ~ctx, ~ancestors, ~probe_ids, h, m);
    (co_ctx, Hyp(h), m);
  | Any () => (CoCtx.empty, Any(), m)
  }
and multi =
    (
      ~only_type,
      ~ctx,
      ~ancestors,
      ~probe_ids: Id.Map.t(unit)=Id.Map.empty,
      m,
      tms,
    )
    : (list(CoCtx.t), list(Any.t), Map.t) => {
  let (m, results) =
    List.fold_map(
      tms,
      ~init=m,
      ~f=(m, any) => {
        let (co_ctx, any_elab, m) =
          any_to_info_map(~only_type, ~ctx, ~ancestors, ~probe_ids, any, m);
        (m, (co_ctx, any_elab));
      },
    );
  let (co_ctxs, tms_elab) = List.unzip(results);
  (co_ctxs, tms_elab, m);
}
/* With the variables that the derivation quotes, which are uses of them. */
and drv_to_info_map =
    (drv: Drv.Any.t, m: Map.t, ~ctx, ~ancestors, ~sort: DrvSort.t)
    : (CoCtx.t, Map.t) => {
  let quoted = ref([]);
  let rec go = (drv: Drv.Any.t, m, ~sort: DrvSort.t) => {
    let add = info => add_info(Drv.Any.ids(drv), InfoDrv(info));
    let info = DrvInfo.derived(drv, ~ctx, ~ancestors, ~sort);
    let add_quote = (x, m) => {
      quoted :=
        [
          CoCtx.singleton(
            x,
            Drv.Any.rep_id(drv),
            DrvQuoteTy(sort) |> Typ.temp,
          ),
          ...quoted^,
        ];
      /* Its type can be named by an alias. */
      let typ =
        Ctx.lookup_var(ctx, x)
        |> Option.map(~f=({ typ, _ }: Ctx.var_entry) =>
             Typ.weak_head_normalize(ctx, typ)
           );
      switch (typ) {
      | Some({ term: DrvQuoteTy(s), _ }) when DrvSort.equal(sort, s) =>
        m |> add(info)
      | Some({ term: Unknown(_), _ }) => m |> add(info)
      | Some(typ) =>
        m
        |> add({
             ...info,
             status: InHole(VarNoJoin(sort, typ)),
           })
      | None =>
        m
        |> add({
             ...info,
             status: InHole(FreeVar),
           })
      };
    };
    let add = add(info);
    switch (drv) {
    | Exp(exp) =>
      switch (exp.term) {
      | Hole(hole) => m |> go_hole(hole, ~sort) |> add
      | Var(_) => m |> add
      | Quote(x) => m |> add_quote(x)
      | Parens(e) => m |> go(Exp(e), ~sort) |> add
      | Val(e) => m |> go_exp(e) |> add
      | Eval(e1, e2) => m |> go_exp(e1) |> go_exp(e2) |> add
      | Entail(ctx, p) => m |> go_ctx(ctx) |> go_prop(p) |> add
      | Consistent(t1, t2) => m |> go_typ(t1) |> go_typ(t2) |> add
      | MatchedArrow(t1, t2)
      | MatchedProd(t1, t2)
      | MatchedSum(t1, t2) => m |> go_typ(t1) |> go_typ(t2) |> add
      | Ctx(es) =>
        List.fold_left(~f=(m, e) => m |> go_prop(e), ~init=m, es) |> add
      | Cons(e1, e2) => m |> go_prop(e1) |> go_ctx(e2) |> add
      | Concat(e1, e2) => m |> go_ctx(e1) |> go_ctx(e2) |> add
      | And(p1, p2)
      | Or(p1, p2)
      | Impl(p1, p2) => m |> go_prop(p1) |> go_prop(p2) |> add
      | Truth
      | Falsity => m |> add
      | Type(t) => m |> go_typ(t) |> add
      | HasType(e, t)
      | Syn(e, t)
      | Ana(e, t) => m |> go_exp(e) |> go_typ(t) |> add
      | NumLit(_) => m |> add
      | Neg(e) => m |> go_exp(e) |> add
      | BinOp(_, e1, e2) => m |> go_exp(e1) |> go_exp(e2) |> add
      | True
      | False => m |> add
      | If(e1, e2, e3) =>
        m |> go_exp(e1) |> go_exp(e2) |> go_exp(e3) |> add
      | Let(p, e1, e2) => m |> go_pat(p) |> go_exp(e1) |> go_exp(e2) |> add
      | Fix(p, e)
      | Fun(p, e) => m |> go_pat(p) |> go_exp(e) |> add
      | Ap(e1, e2) => m |> go_exp(e1) |> go_exp(e2) |> add
      | Tuple(es) =>
        List.fold_left(~f=(m, e) => m |> go_exp(e), ~init=m, es) |> add
      | Pair(e1, e2) => m |> go_exp(e1) |> go_exp(e2) |> add
      | Triv => m |> add
      | PrjL(e)
      | PrjR(e) => m |> go_exp(e) |> add
      | InjL(e)
      | InjR(e) => m |> go_exp(e) |> add
      | Roll(e) => m |> go_exp(e) |> add
      | Unroll(e) => m |> go_exp(e) |> add
      | ExpHole => m |> add
      | Case(e, x, e1, y, e2) =>
        m
        |> go_exp(e)
        |> go_pat(x)
        |> go_exp(e1)
        |> go_pat(y)
        |> go_exp(e2)
        |> add
      }
    | Pat(pat) =>
      switch (pat.term) {
      | Hole(hole) => m |> go_hole(hole, ~sort) |> add
      | Quote(x) => m |> add_quote(x)
      | Var(_) => m |> add
      | Parens(p) => m |> go_pat(p) |> add
      | Cast(p, t) => m |> go_pat(p) |> go_typ(t) |> add
      | Pair(p1, p2) => m |> go_pat(p1) |> go_pat(p2) |> add
      | InjL(p)
      | InjR(p) => m |> go_pat(p) |> add
      }
    | Typ(ty) =>
      switch (ty.term) {
      | Hole(hole) => m |> go_hole(hole, ~sort) |> add
      | Quote(x) => m |> add_quote(x)
      | Var(_) => m |> add
      | Parens(t) => m |> go_typ(t) |> add
      | Num => m |> add
      | Bool => m |> add
      | Arrow(t1, t2) => m |> go_typ(t1) |> go_typ(t2) |> add
      | Prod(t1, t2) => m |> go_typ(t1) |> go_typ(t2) |> add
      | Unit => m |> add
      | Sum(t1, t2) => m |> go_typ(t1) |> go_typ(t2) |> add
      | Rec(p, t) => m |> go_tpat(p) |> go_typ(t) |> add
      | TypHole => m |> add
      }
    | TPat(tp) =>
      switch (tp.term) {
      | Hole(hole) => m |> go_hole(hole, ~sort) |> add
      | Quote(x) => m |> add_quote(x)
      | Var(_) => m |> add
      }
    };
  }
  /* What is quoted in the parts of a malformed term is read too. An expression
     among them is taken to be of the sort of the place, SORT, where that is one
     that expressions have: a judgement, a context or a proposition too. */
  and go_hole = (hole: DrvTermBase.type_hole, m, ~sort: DrvSort.t) =>
    switch (hole) {
    | MultiHole(parts) =>
      let sort_of = (part: Drv.Any.t) =>
        switch (part) {
        | Exp(_) =>
          switch (sort) {
          | Jdmt
          | Ctx
          | Prop
          | Exp => sort
          | Pat
          | Typ
          | TPat => Exp
          }
        | Pat(_)
        | Typ(_)
        | TPat(_) => Drv.Any.sort(part)
        };
      List.fold_left(
        ~f=(m, part) => m |> go(part, ~sort=sort_of(part)),
        ~init=m,
        parts,
      );
    | AbbrNotVar
    | AbbrNotFound
    | AbbrNotDrvTerm
    | Invalid(_)
    | EmptyHole => m
    }
  and go_ctx = ctx => go(Exp(ctx), ~sort=Ctx)
  and go_prop = prop => go(Exp(prop), ~sort=Prop)
  and go_exp = exp => go(Exp(exp), ~sort=Exp)
  and go_pat = pat => go(Pat(pat), ~sort=Pat)
  and go_typ = typ => go(Typ(typ), ~sort=Typ)
  and go_tpat = tpat => go(TPat(tpat), ~sort=TPat);
  let m = go(drv, m, ~sort);
  (CoCtx.union(List.rev(quoted^)), m);
}
and uexp_to_info_map =
    (
      ~ctx: Ctx.t,
      ~ana=syn,
      ~is_in_filter=false,
      /* Whether this is what is applied: a constructor there needs no cast
         to its own type (ascribe_constructor). */
      ~is_ap_head=false,
      /* Whether the caller reads nothing but the type this gives UEXP. The
         co_ctx, elaboration and infos may then lack those of the parts that
         are left out (see parts_type_ignores), or come from an earlier pass
         over a definition than the final one (see Let). Leaving this out is
         always right, and only costs time. */
      ~only_type=false,
      /* Whether the caller reads the types UEXP's binders have in the info
         map, also under only_type (see parts_type_ignores). */
      ~reads_binders=false,
      ~ancestors,
      ~probe_ids: Id.Map.t(unit)=Id.Map.empty,
      /* What the let that [uexp] is the definition of quantifies it over, and
         what the annotation around it lets it name
         (ImplicitQuantification.wrap_exp) */
      ~own_tvars=[],
      ~scope=ImplicitQuantification.empty_scope,
      ~chain=ImplicitQuantification.empty_chain,
      uexp: Exp.t,
      m: Map.t,
    )
    : (Info.exp, Exp.t, Map.t) => {
  let scope = ImplicitQuantification.enter(scope, uexp);
  let go =
    uexp_to_info_map_core(
      ~is_in_filter,
      ~only_type,
      ~reads_binders,
      ~ancestors,
      ~probe_ids,
      ~scope,
    );
  switch (
    ImplicitQuantification.wrap_exp(
      ~ctx,
      ~ana,
      ~own=own_tvars,
      ~scope,
      ~chain,
      uexp,
    )
  ) {
  | None => go(~ctx, ~ana, ~is_ap_head, uexp, m)
  | Some((wrapped, chain)) =>
    /* The user sees the body of an implicit typfun. Lifting it into a
       singleton returns the tuple's types to the caller, but records the
       entry's types, marks and inferred labels on the wrapper. */
    let (info, elab, m) = go(~ctx, ~ana, ~chain, wrapped, m);
    let entry =
      Map.lookup_exp(Exp.rep_id(wrapped), m) |> Option.value(~default=info);
    let m = set_marks_exp(m, wrapped, []);
    switch (Map.lookup_exp(Exp.rep_id(uexp), m)) {
    | Some(inner) =>
      let marks = inner.marks @ entry.marks;
      let visible = (source: Info.exp): Info.exp => {
        ...inner,
        typ_ctx: source.typ_ctx,
        ana: source.ana,
        syn_ty: source.syn_ty,
        elab_syn_ty: source.elab_syn_ty,
        /* The labels can be put around the typfun or in it. */
        label_inference:
          Option.first_some(source.label_inference, inner.label_inference),
        marks,
        message: source.message,
        slicer:
          slice_implicit_typfun(
            ctx,
            Exp.rep_id(uexp),
            ~ana,
            ~wrapper=Exp.rep_id(wrapped),
            ~binders=
              switch (wrapped.term) {
              | TypFun(tp, _, _) =>
                List.map(TPat.binders_of(tp), ~f=TPat.rep_id)
              | _ => []
              },
            ~is_expected=List.is_empty(own_tvars),
            ~mention=
              List.is_empty(own_tvars)
              && ImplicitQuantification.is_wrapped_for_a_mention(
                   ~ctx,
                   ~ana,
                   uexp,
                 )
                ? first_mention(wrapped, uexp, m) : None,
            ~conflict=
              Typ.is_consistent(inner.ctx, inner.ana, inner.syn_ty)
                ? TypGap.gap
                : Slicer.conflict_evidence(inner.ctx, inner.syn_ty, inner.ana),
            ~outer=source.slicer,
            ~inner=inner.slicer,
          ),
      };
      /* If the body itself was lifted, the cursor is on its innermost
         entry, inside the implicit function. A lift around the function
         instead leaves the function as the entry at the cursor. */
      let written =
        switch (inner.label_inference) {
        | Some(SingletonLabelInference(_)) => inner
        | Some(MultiLabelInference(_))
        | None => entry
        };
      let wrapper = Exp.rep_id(wrapped);
      let me = Exp.rep_id(uexp);
      let nested =
        List.take_while(inner.ancestors, ~f=a => !Id.equal(a, wrapper))
        |> List.filter_map(~f=id =>
             Id.is_implicit(id)
               ? Map.lookup_exp(id, m) |> Option.map(~f=info => (id, info))
               : None
           );
      let passing = (~child=?, info: Info.exp): Info.exp => {
        ...info,
        slicer: slice_passing_ana(~around=wrapper, ~child?, me, info.slicer),
      };
      let m =
        List.fold(
          nested,
          ~init=add_info(Exp.info_ids(uexp), InfoExp(visible(written)), m),
          ~f=(m, (id, info)) =>
          Map.replace_exp(id, passing(info), m)
        )
        |> Map.replace_exp(
             wrapper,
             {
               ...
                 passing(
                   ~child=?Option.map(List.last(nested), ~f=fst),
                   entry,
                 ),
               marks: [],
             },
           );
      /* The enclosing expression uses the elaboration of the whole wrapper. */
      let value = visible(info);
      (
        {
          ...value,
          elab_term: elab,
          co_ctx: info.co_ctx,
          probe_targets: info.probe_targets,
        },
        elab,
        m,
      );
    | None => (info, elab, m)
    };
  };
}
and uexp_to_info_map_core =
    (
      ~ctx: Ctx.t,
      ~ana,
      ~is_in_filter,
      ~is_ap_head=false,
      ~only_type: bool,
      ~reads_binders=false,
      ~ancestors,
      ~probe_ids: Id.Map.t(unit),
      ~scope,
      ~chain=ImplicitQuantification.empty_chain,
      uexp: Exp.t,
      m: Map.t,
    )
    : (Info.exp, Exp.t, Map.t) => {
  let ana = TypSource.stamp_below(ancestors, ana);
  let ids = Exp.info_ids(uexp);
  let (term, rewrap) = Exp.unwrap(uexp);
  let add =
      (
        ~user_term=uexp,
        ~elab_term as program_term: Exp.t,
        /* The casts that the rule puts around that, outermost first */
        ~casts: Exp.t => list(Exp.t)=_ => [],
        ~elab_syn_ty: Typ.t,
        ~syn_ty=elab_syn_ty,
        ~marks: list(Mark.t)=[],
        ~warnings: list(Warning.list_item)=[],
        ~ctx=ctx,
        ~ana=ana,
        ~ancestors=ancestors,
        ~co_ctx: CoCtx.t,
        ~probe_targets: SubexpProbeTargets.t=SubexpProbeTargets.empty,
        ~message: option(Message.t)=?,
        ~label_inference: option(Info.label_inference(Info.exp))=None, // TODO[Matt]: combine with message
        ~inferred_label: option(string)=None,
        /* Whether a mismatch with ana is marked on this node. False where
           the rule's own marks already say why it does not fit; it settles
           on ana either way. */
        ~mark_mismatch=true,
        /* Whether the node settles on what ana says beyond [elab_syn_ty], as a
           constructor does. */
        ~refined_by_ana=false,
        /* How many entries a tuple is written with, for that mark. */
        ~written_size: option(int)=?,
        ~slicer: option(Slicer.t)=?,
        m: Map.t,
      )
      : (Info.exp, Exp.t, Map.t) => {
    let (elab_syn_ty, syn_ty) =
      TypSource.stamp_both(Exp.rep_id(user_term), elab_syn_ty, syn_ty);
    let met = Typ.meet(ctx, ana, elab_syn_ty);
    let mismatch =
      expectation_mismatch_mark(~written_size?, ~met, ana, elab_syn_ty);
    let marks =
      switch (mismatch) {
      | None => marks
      | Some(_) when !mark_mismatch => marks
      /* Beside any other marks: the node settles on ana either way, so a
         mismatch left out here would be reported nowhere. */
      | Some(m) => marks @ [m]
      };
    let message =
      Option.value_or_thunk(message, ~default=() =>
        Typ.is_syn_switch(ana)
          ? Message.Exp(Default)
          : {
            let met =
              phys_equal(syn_ty, elab_syn_ty)
                ? met : Typ.meet(ctx, ana, syn_ty);
            Message.Exp(Common(syn_ana_ok_common(~met, ana, syn_ty)));
          }
      );
    let cls = Cls.Exp(Exp.cls_of_term(uexp.term));
    /* INVARIANT: the type recorded is the one the elaboration has. A rule gives
       both, and builds the type from those of the parts, as they are. Here only
       can the node settle on another, and then the elaboration is cast to it.
       A rule that says more than it built has a value go on under a type it
       knows nothing of. test/statics/Test_Statics_ElabTypes.re checks this.

       The type is the rule's, unless it fails ana (marked here): then ana, so
       the failure goes no further up. A synthetic ana, such as a function
       position's, leaves the rule's type as it is. */
    let settled =
      switch (mismatch, met) {
      | (Some(_), _) when !Typ.is_syn_plus(ana) => Some(ana)
      | (None, Some(met)) when refined_by_ana => Some(met)
      | (Some(_), _)
      | (None, _) => None
      };
    let casts = casts(program_term);
    let self_id = Exp.rep_id(user_term);
    let slicer = {
      let s = Option.value(slicer, ~default=Slicer.default(self_id));
      switch (settled, mismatch) {
      | (None, _) => s
      | (Some(_), Some(_)) =>
        switch (user_term.term) {
        | Module(_) when !mark_mismatch => slice_signed_members(self_id, s)
        | _ => slice_mismatch(ctx, self_id, ~ana, elab_syn_ty, s)
        }
      | (Some(_), None) => slice_within(ctx, self_id, elab_syn_ty, s)
      };
    };
    let (elab_syn_ty, casts) =
      switch (settled) {
      | Some(ty) => (
          ty,
          add_cast(
            ascribe(ctx, settled, _, elab_syn_ty),
            program_term,
            casts,
          ),
        )
      | None => (elab_syn_ty, casts)
      };
    let elab_term = with_casts(program_term, casts);
    let probe_targets =
      SubexpProbeTargets.add_self(
        ~is_probed=Id.Map.mem(probe_ids, self_id),
        ~captures=() => List.map(VarMap.to_list(co_ctx), ~f=fst),
        self_id,
        probe_targets,
      );
    let info: Info.exp = {
      cls,
      elab_syn_ty,
      syn_ty,
      marks,
      ana,
      message,
      warnings,
      ctx,
      typ_ctx: ctx,
      co_ctx,
      probe_targets,
      ancestors,
      user_term,
      elab_term,
      program: {
        program_term,
        inserted: casts,
        co_ctx,
        probe_targets,
      },
      label_inference,
      inferred_label,
      slicer,
      ana_slicer: Slicer.Made,
      sibling_ty: None,
    };
    (info, elab_term, add_info(Exp.info_ids(user_term), InfoExp(info), m));
  };
  let me = Exp.rep_id(uexp);
  let ancestors_inclusive = [me] @ ancestors;
  let ignored =
    only_type ? parts_type_ignores(~reads_binders, ctx, uexp) : [];
  let go =
      (
        ~ctx=ctx,
        ~ana=syn,
        ~is_in_filter=is_in_filter,
        ~is_ap_head=false,
        ~only_type=only_type,
        ~reads_binders=false,
        ~ancestors=ancestors_inclusive,
        ~own_tvars=[],
        ~scope=scope,
        ~chain=ImplicitQuantification.empty_chain,
        uexp: Exp.t,
        m: Map.t,
      )
      : (Info.exp, Exp.t, Map.t) =>
    List.exists(ignored, ~f=phys_equal(uexp))
      ? (ignored_info(~ctx, ~ana, ~ancestors, uexp), uexp, m)
      : uexp_to_info_map(
          ~ctx,
          ~ana,
          ~is_in_filter,
          ~is_ap_head,
          ~only_type,
          ~reads_binders,
          ~ancestors,
          ~probe_ids,
          ~own_tvars,
          ~scope,
          ~chain,
          uexp,
          m,
        );
  let map_m_go = (m, anas, es) => {
    let (pairs, m) =
      map_m2(
        (ana, e, m) =>
          go(~ana, e, m) |> (((e, elab, m)) => ((e, elab), m)),
        anas,
        es,
        m,
      );
    (List.unzip(pairs), m);
  };
  let go_pat =
    upat_to_info_map(
      ~only_type,
      ~ctx,
      ~ancestors=ancestors_inclusive,
      ~probe_ids,
    );
  /* What the pattern of a binder binds, for the rule to check the scope with
     before it has the co_ctx that the pattern's infos need. */
  let binder_info = (~is_synswitch=false, ~ana=?, p): Info.pat => {
    let (info, _, _) =
      upat_to_info_map(
        ~only_type=true,
        ~ctx,
        ~ancestors=ancestors_inclusive,
        ~probe_ids,
        ~is_synswitch,
        ~co_ctx=CoCtx.empty,
        ~ana?,
        p,
        Map.empty,
      );
    info;
  };
  /* A value where a tuple of one label is expected is lifted into it:

       e <= ty  ~>  d
       ---------------------
       e <= (l=ty)  ~>  (l=d)

     The premise is the only analysis of [e] at [ty], and all that is known of
     the lifted value comes from it. To analyze [e] a second time inside the
     tuple would double the work at each level of a nested value.
     [inner_labels] are those of further such tuples within it, outermost
     first. */
  let lift_into_singleton = (~inner_labels=[], l, entry_ty, m) => {
    /* The label belongs to the inserted tuple. The written value keeps
       its ids, so its probes and test reports stay at the source site. */
    let (entry, entry_elab, m) = go(~ana=entry_ty, ~ancestors, uexp, m);
    /* As for casts, each inserted tuple needs a stable id and a
       program entry so that an edit can reuse the whole result. */
    let labels = [l, ...inner_labels];
    let tuple =
      List.fold_right(labels, ~init=entry_elab, ~f=(l, value) =>
        IdTagged.derived(
          ~salt="singleton-label",
          Exp.rep_id(value),
          Tuple([TupleEntry.labeled(l, value)]): Exp.term,
        )
      );
    let singleton_type = value_ty =>
      List.fold_right(labels, ~init=value_ty, ~f=(l, ty) =>
        Prod([Typ.labeled_entry(l, ty)]) |> Typ.temp
      );
    let (info, elab, _) =
      add(
        ~elab_term=tuple,
        ~elab_syn_ty=singleton_type(entry.elab_syn_ty),
        ~syn_ty=singleton_type(entry.syn_ty),
        ~message=entry.message,
        ~co_ctx=entry.co_ctx,
        ~probe_targets=entry.probe_targets,
        ~label_inference=
          Info.singleton_label_inferences(
            labels, ~within=entry.label_inference, ~entry=label_inference =>
            {
              ...entry,
              label_inference,
            }
          ),
        m,
      );
    /* The cursor is on the original value. Keep its program entry,
       marks and type, adding only what the inspector needs for the lift. */
    let m =
      Map.update_exp(
        ~default=entry,
        Exp.rep_id(uexp),
        written =>
          {
            ...written,
            label_inference: info.label_inference,
            slicer:
              slice_lifted(
                ctx,
                me,
                ~parent=List.hd(ancestors),
                ~labels,
                ~inner_labels=singleton_labels(written.label_inference),
                ~leaves=
                  List.filter_map(
                    LabeledTupleStaticsHelpers.value_leaves(uexp), ~f=leaf =>
                    Map.lookup_exp(Exp.rep_id(leaf), m)
                    |> Option.map(~f=(leaf: Info.exp) =>
                         (Exp.rep_id(leaf.user_term), leaf.elab_syn_ty)
                       )
                  ),
                written.elab_syn_ty,
                written.slicer,
              ),
          },
        m,
      );
    (info, elab, record_program(Exp.value_path(elab), m));
  };

  /* A tuple literal with labels of its own where one other label, `l`, is
     expected. That is the error, on each label that is not `l`, or on the tuple
     if there is none, as in (a=1, 2) for (a=(a=Int, Int)). The rest is checked,
     and runs, as if the missing labels were around it. */
  let refused_literal = (entries, inner_ty, l, ~inner_labels, m) => {
    let (info, elab, m) = lift_into_singleton(~inner_labels, l, inner_ty, m);
    let unexpected =
      List.filter_map(entries, ~f=entry =>
        switch (entry) {
        | Grammar.Labeled(_, { term: Label(name), _ } as label, _)
            when !LabeledTuple.equal_label(name, l) =>
          Some((name, label))
        | Labeled(
            _,
            {
              term:
                Label(_) | ExplicitNonlabel | EmptyHole | Invalid(_) |
                MultiHole(_),
              _,
            },
            _,
          )
        | Unlabeled(_) => None
        }
      );
    let m =
      switch (unexpected) {
      | [] =>
        let tuple = Exp.strip_wrappers(uexp);
        let syn =
          switch (Map.lookup_exp(Exp.rep_id(tuple), m)) {
          | Some({ syn_ty, _ }) => syn_ty
          | None => Unknown(Internal) |> Typ.temp
          };
        append_mark_exp(
          m,
          tuple,
          [
            ExpectationMismatch({
              ana,
              syn,
              written_size: Some(List.length(entries)),
            }),
          ],
        );
      | [_, ..._] =>
        List.fold(unexpected, ~init=m, ~f=(m, (name, label)) =>
          set_marks_label(m, label, [InvalidLabel(name, [l])])
        )
      };
    (info, elab, m);
  };

  // HACK: we use the co-context to check for unused variables in surrounding
  // pattern bindings, but we don't want unused variable warnings to appear
  // when there are holes present in the binding scopes. so if we detect a
  // a hole in this expression, we add a "$hole" entry to the co-context
  // that gets bubbled up to the relevant bindings and is checked for in the
  // warning logic.
  let hole_co_ctx =
    CoCtx.singleton(
      "$hole",
      Exp.rep_id(uexp),
      Unknown(Internal) |> Typ.temp,
    );

  // This is the case where we aren't a singleton labeled tuple
  let default_case = () => {
    switch (term) {
    | Closure(env, e) =>
      // TODO: implement closure type checking properly - see how dynamic type assignment does it
      let (e, e_elab, m) = go(~ana, e, m);
      add(
        ~elab_term=Closure(env, e_elab) |> rewrap,
        ~elab_syn_ty=e.elab_syn_ty,
        ~syn_ty=e.syn_ty,
        ~marks=[],
        ~co_ctx=e.co_ctx,
        ~probe_targets=e.probe_targets,
        m,
      );
    | MultiHole(tms) =>
      /* Elaborate MultiHole as right-associative Seq through all Exp children;
       * non-Exp children still get info-mapped but are dropped from elaboration. */
      let (m, results) =
        List.fold_map(tms, ~init=m, ~f=(m, any: Any.t) =>
          switch (any) {
          | Exp(e) =>
            let (e_info, e_elab, m) = go(~ana=syn, e, m);
            (m, (e_info.co_ctx, Some((e_info.probe_targets, e_elab))));
          | Pat(_)
          | Typ(_)
          | TPat(_)
          | Rul(_)
          | Drv(_)
          | Mod(_)
          | Sig(_)
          | Hyp(_)
          | MPat(_)
          | Label(_)
          | Any(_) =>
            let (co_ctx, _any_elab, m) =
              any_to_info_map(
                ~only_type,
                ~ctx,
                ~ancestors=ancestors_inclusive,
                ~probe_ids,
                any,
                m,
              );
            (m, (co_ctx, None));
          }
        );
      let exp_co_ctxs = List.map(results, ~f=fst);
      let (exp_probe_targets, exp_elabs) =
        List.unzip(List.filter_map(results, ~f=snd));
      /* Only the outermost sequence has the hole's id. The value and the
         samples kept for an id are those of one expression. */
      let rec nest_seqs = (~wrap=rewrap, exps: list(Exp.t)): Exp.t =>
        switch (exps) {
        | [] => EmptyHole |> wrap
        | [e] => e
        | [e, ...rest] =>
          let own_id =
            IdTagged.derived(~salt="multihole-seq", Exp.rep_id(e));
          Seq(e, nest_seqs(~wrap=own_id, rest)) |> wrap;
        };
      /* An unknown-infix multihole (operator token recorded as the
         lexeme, two exp kids) is a stuck application, not transient
         juxtaposition: elaborate it to a MultiHole, which the dynamics
         treats as Indet, instead of evaluating to the last kid. */
      let elab_term =
        switch (uexp.annotation.lexeme, exp_elabs) {
        | (Some(_), [e1, e2]) => MultiHole([Exp(e1), Exp(e2)]) |> rewrap
        | _ => nest_seqs(exp_elabs)
        };
      add(
        ~elab_term,
        ~elab_syn_ty=Unknown(Internal) |> Typ.temp,
        ~marks=[IsMulti],
        ~co_ctx=CoCtx.union(exp_co_ctxs),
        ~probe_targets=SubexpProbeTargets.union_all(exp_probe_targets),
        m,
      );
    | Asc(e, t2) =>
      let (t, t_ty, m) =
        utyp_to_ty_and_info_map(
          ~only_type,
          ~ctx,
          ~ancestors=ancestors_inclusive,
          t2,
          m,
        );
      let scope = ImplicitQuantification.annotate(ctx, t2, e);
      let (e, e_elab, m) = go(~ana=t_ty, ~ctx=t.ctx, ~scope, e, m);
      /* The annotation carries the expectation, so an ascription the body's
         rule added to settle on it would only repeat it. */
      let (e_elab, m) = in_program(without_inserted_ascription, e_elab, m);
      let typ_refs =
        ModuleHelpers.collect_module_refs_in_typ(ctx, Typ.rep_id(t2), t2);
      /* If the ascribed type does not fit what is expected, the mark goes
         on the part of the written type that does not fit. Whether it fits
         is decided on the desugared type, which meets at least as much as
         the written one, so a misfit always has a written part. */
      let misfit = !Typ.is_consistent(ctx, ana, t_ty);
      let (marked_in_type, m) =
        misfit
          ? MisfitAscription.mark(ctx, ~ann=t.user_term, ~ana, m)
          : (false, m);
      add(
        ~elab_term=Asc(e_elab, embedded_typ(ctx, t_ty)) |> rewrap,
        ~elab_syn_ty=t_ty,
        ~marks=[],
        ~mark_mismatch=!marked_in_type,
        ~slicer=slice_ascription(me, Exp.rep_id(e.user_term), t2),
        ~co_ctx=CoCtx.union([e.co_ctx, typ_refs]),
        ~probe_targets=e.probe_targets,
        m,
      );
    | Invalid(token) =>
      add(
        ~elab_term=Invalid(token) |> rewrap,
        ~elab_syn_ty=Unknown(Internal) |> Typ.temp,
        ~marks=[BadToken(token)],
        ~co_ctx=hole_co_ctx,
        m,
      )
    | EmptyHole =>
      add(
        ~elab_term=EmptyHole |> rewrap,
        ~elab_syn_ty=Unknown(Internal) |> Typ.temp,
        ~marks=[],
        ~co_ctx=hole_co_ctx,
        m,
      )
    | Deferral(position) =>
      let (elab_term, marks: list(Mark.t), message: option(Message.t)) =
        switch (position) {
        | InAp
        | InApNth(_) => (
            Deferral(position) |> rewrap,
            [],
            Some(Exp(AnaDeferralConsistent(ana))),
          )
        /* A deferral anywhere else would survive elaboration and could be
           moved around by later rewrites, so it elaborates to a hole. */
        | OutsideAp => (EmptyHole |> rewrap, [IsDeferral(position)], None)
        };
      add(
        ~elab_term,
        ~elab_syn_ty=Unknown(Internal) |> Typ.temp,
        ~marks,
        ~message?,
        ~co_ctx=CoCtx.empty,
        m,
      );
    | Undefined =>
      add(
        ~elab_term=Undefined |> rewrap,
        ~elab_syn_ty=Unknown(Hole(EmptyHole)) |> Typ.temp,
        ~marks=[],
        ~co_ctx=CoCtx.empty,
        m,
      )
    | DrvQuote(term, sort) =>
      let (co_ctx, m) =
        drv_to_info_map(term, m, ~ctx, ~ancestors=ancestors_inclusive, ~sort);
      add(
        ~elab_term=DrvQuote(term, sort) |> rewrap,
        ~elab_syn_ty=DrvQuoteTy(sort) |> Typ.temp,
        ~marks=[],
        ~co_ctx,
        m,
      );
    | Atom(c) =>
      // Replace literal if necessary due to `use` or ana
      let c =
        Operators.replace_literal(
          c,
          MatchedTyp.atom(ctx, ana),
          ctx.use_mode,
        );
      switch (c) {
      | Ok(c) =>
        let ty = Atom(Atom.cls_of_t(c)) |> Typ.temp;
        add(
          ~elab_term=Atom(c) |> rewrap,
          ~elab_syn_ty=ty,
          ~marks=[],
          ~co_ctx=CoCtx.empty,
          m,
        );
      | Error(BadInt(str)) =>
        add(
          ~elab_term=Invalid(str) |> rewrap,
          ~elab_syn_ty=Unknown(Internal) |> Typ.temp,
          ~marks=[BadToken(str)],
          ~co_ctx=CoCtx.empty,
          m,
        )
      };

    | LivelitName(name) =>
      let (syn_lit, marks_lit) =
        switch (Ctx.lookup_livelit(ctx, name)) {
        | None => (SynTy.unknown_internal(), [Mark.Free(name)])
        | Some(livelit) => (livelit.expansion_t, [])
        };
      add(
        ~elab_term=LivelitName(name) |> rewrap,
        ~elab_syn_ty=syn_lit,
        ~marks=marks_lit,
        /* Livelits have names of their own: this reads no variable. */
        ~co_ctx=CoCtx.empty,
        m,
      );
    | ListLit((es, elem_ty)) =>
      let elems = es;
      let ids = List.map(~f=Exp.rep_id, es);
      let inner_ana_ty = MatchedTyp.list_tolerant(ctx, ana);
      let anas = List.init(List.length(es), ~f=_ => inner_ana_ty);
      let ((es, es_elabs), m) = map_m_go(m, anas, es);
      let m =
        Typ.is_syn_switch(ana)
          ? set_sibling_tys(
              ctx,
              m,
              List.map2_exn(elems, es, ~f=(term, e: Info.exp) =>
                (term, e.syn_ty, ty => ty)
              ),
            )
          : m;
      let syn_tys = List.map(~f=(e: Info.exp) => e.elab_syn_ty, es);
      /* As for Cons and ListConcat, keep the element type already on
         an evaluated list. Dropping one element's cast to ? must not let
         it decide the type of all the others, as in [(), []].x. */
      let meet_ty =
        switch (carried_elem_typ(ctx, elem_ty, syn_tys)) {
        | Some(_) as carried => carried
        | None =>
          Typ.meet_all(~empty=Unknown(Internal) |> Typ.temp, ctx, syn_tys)
        };
      let list_slicer = {
        let whole =
          Option.value(meet_ty, ~default=Unknown(Internal) |> Typ.temp);
        slice_within(
          ctx,
          me,
          List(whole) |> Typ.temp,
          slice_join(
            me,
            ~whole,
            ~inner=q => Slicer.element(ctx, q),
            ~outer=Slicer.list_of,
            List.zip_exn(ids, syn_tys),
          ),
        );
      };
      /* Checked against `[t]`, a literal is a list of `t` where it is
         written: its elements are cast to `t` and it carries `t`. Elements
         inconsistent with `t` keep their own meet, so the marks stay on
         them. */
      let meet_ty =
        switch (meet_ty) {
        | Some(ty) when !Typ.is_unknown(inner_ana_ty) =>
          Some(Typ.meet(ctx, ty, inner_ana_ty) |> Option.value(~default=ty))
        | Some(_)
        | None => meet_ty
        };
      let (m, ds) =
        switch (meet_ty) {
        | Some(ty) =>
          let cast = ascribe_element(ctx, ty);
          List.fold_map(
            List.zip_exn(es_elabs, syn_tys),
            ~init=m,
            ~f=(m, (d, t)) => {
              let (d, m) = cast_in_program(cast, d, t, m);
              (m, d);
            },
          );
        | None => (m, es_elabs)
        };
      let list_syn_ty =
        List(
          meet_syn_types(
            ctx,
            ~settled=
              Option.value(meet_ty, ~default=Unknown(Internal) |> Typ.temp),
            List.map(~f=(e: Info.exp) => e.syn_ty, es),
          ),
        )
        |> Typ.temp;
      switch (meet_ty) {
      | None =>
        let unknown = Unknown(Internal) |> Typ.temp;
        let syn_no_meet = SynTy.meet_of(List, unknown);
        /* As in ascribe_branch: of one type, `?`, with the disagreement at the
           mark. */
        let ds =
          List.map2_exn(
            es_elabs,
            syn_tys,
            ~f=cast_unless_equal(ctx, unknown),
          );
        add(
          ~elab_term=ListLit((ds, unknown)) |> rewrap,
          ~slicer=list_slicer,
          ~elab_syn_ty=syn_no_meet,
          ~syn_ty=list_syn_ty,
          ~marks=
            should_emit_nomeet_mark(ctx, ana, syn_no_meet)
              ? [NoMeet(List, Typ.add_source(ids, syn_tys))] : [],
          ~co_ctx=CoCtx.union(List.map(~f=Info.exp_co_ctx, es)),
          ~probe_targets=
            SubexpProbeTargets.union_all(
              List.map(~f=Info.exp_probe_targets, es),
            ),
          m,
        );
      | Some(ty) =>
        add(
          ~elab_term=
            ListLit((ds, embedded_typ(ctx, ty) |> Typ.all_ids_temp))
            |> rewrap,
          ~elab_syn_ty=List(ty) |> Typ.temp,
          ~slicer=list_slicer,
          ~syn_ty=list_syn_ty,
          ~marks=[],
          ~co_ctx=CoCtx.union(List.map(~f=Info.exp_co_ctx, es)),
          ~probe_targets=
            SubexpProbeTargets.union_all(
              List.map(~f=Info.exp_probe_targets, es),
            ),
          m,
        )
      };
    | Cons(hd, tl, elem_ty) =>
      let head_ana_ty = MatchedTyp.list_tolerant(ctx, ana);
      let (hd, hd_elab, m) = go(~ana=head_ana_ty, hd, m);
      /* The head's elab syn type is the element type: it is already settled
         against the element-level ana. Beside the term it is read in ctx, and
         keeps its names; the term holds it expanded (embedded_typ), one object
         for all the cells of a list. A term elaborated before has its element
         type already, as a list literal does. */
      let inner_elab_syn_ty =
        switch (carried_elem_typ(ctx, elem_ty, [hd.elab_syn_ty])) {
        | Some(ty) => ty
        | None => hd.elab_syn_ty
        };
      let tail_ana_ty =
        Typ.match_synswitch(ana, List(inner_elab_syn_ty) |> Typ.temp);
      let (tl, tl_elab, m) = go(~ana=tail_ana_ty, tl, m);
      let m =
        Typ.is_syn_switch(ana)
          ? set_sibling_tys(
              ctx,
              m,
              [
                (hd.user_term, hd.syn_ty, ty => ty),
                (
                  tl.user_term,
                  MatchedTyp.list_tolerant(ctx, tl.syn_ty),
                  ty => List(ty) |> Typ.temp,
                ),
              ],
            )
          : m;
      let elab_term =
        Cons(
          ascribe(ctx, Some(inner_elab_syn_ty), hd_elab, hd.elab_syn_ty),
          ascribe(
            ctx,
            Some(List(inner_elab_syn_ty) |> Typ.temp),
            tl_elab,
            tl.elab_syn_ty,
          ),
          embedded_typ(ctx, inner_elab_syn_ty) |> Typ.all_ids_temp,
        )
        |> rewrap;
      let hd_id = Exp.rep_id(hd.user_term);
      add(
        ~elab_term,
        ~slicer={
          syn: (eng, q) =>
            Slicer.mine(
              me,
              [Slicer.ask(eng, hd_id, Syn, Slicer.element(ctx, q))],
            ),
          ana_of: [
            (hd_id, Slicer.up(me, Slicer.list_of)),
            (
              Exp.rep_id(tl.user_term),
              (eng, q) =>
                Slicer.mine(
                  me,
                  [
                    Slicer.ask(
                      eng,
                      hd_id,
                      Syn,
                      Slicer.part(
                        Slicer.inferred_part(
                          ana,
                          List(inner_elab_syn_ty) |> Typ.temp,
                          TypGap.unparen(q),
                        ),
                        0,
                      ),
                    ),
                    Slicer.ask(eng, me, Ana, q),
                  ],
                ),
            ),
          ],
        },
        ~elab_syn_ty=List(inner_elab_syn_ty) |> Typ.temp,
        ~syn_ty=
          List(
            meet_syn_types(
              ctx,
              ~settled=inner_elab_syn_ty,
              [hd.syn_ty, MatchedTyp.list_tolerant(ctx, tl.syn_ty)],
            ),
          )
          |> Typ.temp,
        ~marks=[],
        ~co_ctx=CoCtx.union([hd.co_ctx, tl.co_ctx]),
        ~probe_targets=
          SubexpProbeTargets.union_all([hd.probe_targets, tl.probe_targets]),
        m,
      );
    | ListConcat(e1, e2, elem_ty) =>
      let inner_ana_ty =
        List(MatchedTyp.list_tolerant(ctx, ana)) |> Typ.temp;
      let ids = List.map(~f=Exp.rep_id, [e1, e2]);
      let (e1, e1_elab, m) = go(~ana=inner_ana_ty, e1, m);
      let (e2, e2_elab, m) = go(~ana=inner_ana_ty, e2, m);
      /* Project each argument's synthesized type to its list element type.
         `list_tolerant` returns `?` when the arg's syn isn't a list, which
         is the correct behaviour for e.g. `A @ A` (where each `A` syns to
         a non-list constructor type but the result should still be `[?]`). */
      let elem_ty1 = MatchedTyp.list_tolerant(ctx, e1.elab_syn_ty);
      let elem_ty2 = MatchedTyp.list_tolerant(ctx, e2.elab_syn_ty);
      let elem_meet =
        Typ.meet_all(
          ~empty=Unknown(Internal) |> Typ.temp,
          ctx,
          [elem_ty1, elem_ty2],
        );
      /* As for Cons. */
      let elem_meet =
        Option.first_some(
          carried_elem_typ(ctx, elem_ty, [elem_ty1, elem_ty2]),
          elem_meet,
        );
      let syn_ty =
        List(
          meet_syn_types(
            ctx,
            ~settled=
              Option.value(
                elem_meet,
                ~default=Unknown(Internal) |> Typ.temp,
              ),
            [
              MatchedTyp.list_tolerant(ctx, e1.syn_ty),
              MatchedTyp.list_tolerant(ctx, e2.syn_ty),
            ],
          ),
        )
        |> Typ.temp;
      let concat_slicer = {
        let element = q => Slicer.list_of(Slicer.element(ctx, q));
        slice_join(
          me,
          ~whole=
            Option.value(elem_meet, ~default=Unknown(Internal) |> Typ.temp),
          ~inner=element,
          ~outer=element,
          List.zip_exn(
            ids,
            List.map([elem_ty1, elem_ty2], ~f=Slicer.list_of),
          ),
        );
      };
      /* The elements of both go on under one type. */
      let concat = elem_ty => {
        let cast = cast_unless_equal(ctx, List(elem_ty) |> Typ.temp);
        let part = (e: Info.exp, elab) => cast(elab, e.elab_syn_ty);
        ListConcat(
          part(e1, e1_elab),
          part(e2, e2_elab),
          embedded_typ(ctx, elem_ty) |> Typ.all_ids_temp,
        )
        |> rewrap;
      };
      switch (elem_meet) {
      | None =>
        let syn_no_meet = SynTy.meet_of(List, Unknown(Internal) |> Typ.temp);
        add(
          ~elab_term=concat(Unknown(Internal) |> Typ.temp),
          ~elab_syn_ty=syn_no_meet,
          ~slicer=concat_slicer,
          ~syn_ty,
          ~marks=
            should_emit_nomeet_mark(ctx, ana, syn_no_meet)
              ? [
                NoMeet(
                  List,
                  Typ.add_source(ids, [e1.elab_syn_ty, e2.elab_syn_ty]),
                ),
              ]
              : [],
          ~co_ctx=CoCtx.union([e1.co_ctx, e2.co_ctx]),
          ~probe_targets=
            SubexpProbeTargets.union_all([
              e1.probe_targets,
              e2.probe_targets,
            ]),
          m,
        );
      | Some(elem_ty) =>
        add(
          ~elab_term=concat(elem_ty),
          ~elab_syn_ty=List(elem_ty) |> Typ.temp,
          ~slicer=concat_slicer,
          ~syn_ty,
          ~marks=[],
          ~co_ctx=CoCtx.union([e1.co_ctx, e2.co_ctx]),
          ~probe_targets=
            SubexpProbeTargets.union_all([
              e1.probe_targets,
              e2.probe_targets,
            ]),
          m,
        )
      };
    | Var(("$e" | "$v") as name) when is_in_filter =>
      /* Inside a filter, the meta-variables `$e` and `$v` stand for any
         expression/value, so we synthesize to `?` without consulting the ctx. */
      add(
        ~elab_term=Var(name) |> rewrap,
        ~elab_syn_ty=Unknown(Internal) |> Typ.temp,
        ~marks=[],
        ~co_ctx=CoCtx.empty,
        m,
      )
    | Var(name) =>
      let co_ctx = CoCtx.singleton(name, Exp.rep_id(uexp), ana);

      let (syn_v, marks_v) =
        /* A newer constructor of this name does not hide the variable: a module
           reads its members by such names, also a module M beside
           type T = + M + B. */
        switch (Ctx.lookup_var(ctx, name)) {
        | Some({ typ, _ }) => (typ, [])
        | None => (SynTy.unknown_internal(), [Mark.Free(name)])
        };
      add(
        ~elab_term=Var(name) |> rewrap,
        ~elab_syn_ty=syn_v,
        ~slicer=?
          Ctx.lookup_var(ctx, name)
          |> Option.filter(~f=(v: Ctx.var_entry) =>
               !Id.equal(v.id, Id.invalid)
             )
          |> Option.map(~f=(v: Ctx.var_entry) => slice_var(me, v.id)),
        ~marks=marks_v,
        ~co_ctx,
        m,
      );
    | DynamicErrorHole(e, err) =>
      let (e, e_elab, m) = go(~ana, e, m);
      add(
        ~elab_term=DynamicErrorHole(e_elab, err) |> rewrap,
        ~slicer=Slicer.pass(me, Exp.rep_id(e.user_term)),
        ~elab_syn_ty=e.elab_syn_ty,
        ~syn_ty=e.syn_ty,
        ~marks=e.marks,
        ~co_ctx=e.co_ctx,
        ~probe_targets=e.probe_targets,
        m,
      );
    | Parens(e) =>
      let (e, e_elab, m) = go(~ana, ~is_ap_head, e, m);
      add(
        ~elab_term=Parens(e_elab) |> rewrap,
        ~elab_syn_ty=e.elab_syn_ty,
        ~slicer=Slicer.pass(me, Exp.rep_id(e.user_term)),
        ~syn_ty=e.syn_ty,
        /* What is inside is marked. */
        ~mark_mismatch=false,
        ~marks=[],
        ~co_ctx=e.co_ctx,
        ~probe_targets=e.probe_targets,
        m,
      );
    | Projector(data, e) =>
      let (e, e_elab, m) = go(~ana, ~is_ap_head, e, m);
      add(
        ~elab_term=Projector(data, e_elab) |> rewrap,
        ~elab_syn_ty=e.elab_syn_ty,
        ~slicer=Slicer.pass(me, Exp.rep_id(e.user_term)),
        ~syn_ty=e.syn_ty,
        /* What is inside is marked. */
        ~mark_mismatch=false,
        ~marks=[],
        ~co_ctx=e.co_ctx,
        ~probe_targets=e.probe_targets,
        m,
      );
    | UnOp(raw_op, e) =>
      let op = Operators.replace_un_op(raw_op, ctx.use_mode); // Replace op if necessary due to `use`
      /* A numeric negation takes its kind from ana, else from its operand, so
         `-1.5` is float negation. Only an unelaborated `-` (parsed as Int)
         under an ambient mode: use_mode None or a non-Int op means the term
         is already elaborated, and its kind decided. */
      let (op, peek) =
        switch (ctx.use_mode, raw_op) {
        | (None, Int(_) | Nat(_) | Float(_) | SInt(_) | Bool(_))
        | (Some(_), Bool(_) | Nat(_) | Float(_) | SInt(_)) => (op, None)
        | (Some(_), Int(_)) =>
          switch (MatchedTyp.atom(ctx, ana)) {
          | Some(Int | Nat | Float | SInt) as ana_cls => (
              Operators.replace_un_op_cls(op, ana_cls, None),
              None,
            )
          | Some(Bool | String)
          | None =>
            let (e_info, e_elab, _) =
              go(~ana=syn, ~only_type=true, e, Map.empty);
            (
              Operators.replace_un_op_cls(
                op,
                None,
                MatchedTyp.atom(ctx, e_info.elab_syn_ty),
              ),
              Some((e_info, e_elab, m)),
            );
          }
        };
      /* The peek tells the kind and no more: the operand is then checked
         against that kind, as one part of it can decide the kind of another
         (`- (if b then 1.5 else (fix x -> 5))`). Where only the type is asked for, the
         kind is all there is to know. Without this, a negation within the
         operand would be checked twice as often at each level. */
      let check_operand = (~ana) =>
        switch (peek) {
        | Some(peek) when only_type => peek
        | Some(_)
        | None => go(~ana, e, m)
        };
      let op_semantics = Operators.semantics_of_un_op(op);
      switch (op_semantics) {
      | Undefined(msg) =>
        let (e, e_elab, m) = check_operand(~ana=syn);
        add(
          ~elab_term=UnOp(op, e_elab) |> rewrap,
          ~elab_syn_ty=Unknown(Internal) |> Typ.temp,
          ~marks=[BadOperator(msg)],
          ~co_ctx=e.co_ctx,
          ~probe_targets=e.probe_targets,
          m,
        );
      | Defined(ty_in, ty_out, _) =>
        let ty_in = Atom(Atom.cls_of_kind(ty_in)) |> Typ.temp;
        let ty_out = Atom(Atom.cls_of_kind(ty_out)) |> Typ.temp;
        let (e, e_elab, m) = check_operand(~ana=ty_in);
        add(
          ~elab_term=UnOp(op, e_elab) |> rewrap,
          ~elab_syn_ty=ty_out,
          ~marks=[],
          ~co_ctx=e.co_ctx,
          ~probe_targets=e.probe_targets,
          m,
        );
      };
    | BinOp(op, e1, e2) =>
      let op = Operators.replace_bin_op(op, ctx.use_mode); // Replace op if necessary due to `use`
      let op_semantics = Operators.semantics_of_bin_op(op);
      switch (op_semantics) {
      | Undefined(msg) =>
        let (e1, e1_elab, m) = go(~ana=syn, e1, m);
        let (e2, e2_elab, m) = go(~ana=syn, e2, m);
        add(
          ~elab_term=BinOp(op, e1_elab, e2_elab) |> rewrap,
          ~elab_syn_ty=Unknown(Internal) |> Typ.temp,
          ~marks=[BadOperator(msg)],
          ~co_ctx=CoCtx.union([e1.co_ctx, e2.co_ctx]),
          ~probe_targets=
            SubexpProbeTargets.union_all([
              e1.probe_targets,
              e2.probe_targets,
            ]),
          m,
        );
      | DefinedPoly(_) =>
        let ids = List.map(~f=Exp.rep_id, [e1, e2]);
        let ((es, es_elabs), m) =
          map_m_go(
            m,
            [Unknown(Internal) |> Typ.temp, Unknown(Internal) |> Typ.temp],
            [e1, e2],
          );
        let tys = List.map(~f=(e: Info.exp) => e.elab_syn_ty, es);
        let elab_poly =
          BinOp(op, List.nth_exn(es_elabs, 0), List.nth_exn(es_elabs, 1))
          |> rewrap;
        let co_poly = CoCtx.union(List.map(~f=Info.exp_co_ctx, es));
        let probe_targets_poly =
          SubexpProbeTargets.union_all(
            List.map(~f=Info.exp_probe_targets, es),
          );
        switch (Typ.meet_all(~empty=Unknown(Internal) |> Typ.temp, ctx, tys)) {
        | None =>
          add(
            ~elab_term=elab_poly,
            ~elab_syn_ty=Atom(Bool) |> Typ.temp,
            ~marks=[NoMeet(PolyEq, Typ.add_source(ids, tys))],
            ~co_ctx=co_poly,
            ~probe_targets=probe_targets_poly,
            m,
          )
        | Some(ty) when Typ.has_fun_up_to_aliases(ctx, ty) =>
          add(
            ~elab_term=elab_poly,
            ~elab_syn_ty=Atom(Bool) |> Typ.temp,
            ~marks=[CompareFun(ty)],
            ~co_ctx=co_poly,
            ~probe_targets=probe_targets_poly,
            m,
          )
        | Some(_) =>
          add(
            ~elab_term=elab_poly,
            ~elab_syn_ty=Atom(Bool) |> Typ.temp,
            ~marks=[],
            ~co_ctx=co_poly,
            ~probe_targets=probe_targets_poly,
            m,
          )
        };
      | Defined(ty1, ty2, ty_out, _) =>
        let ty1 = Atom(Atom.cls_of_kind(ty1)) |> Typ.temp;
        let ty2 = Atom(Atom.cls_of_kind(ty2)) |> Typ.temp;
        let ty_out = Atom(Atom.cls_of_kind(ty_out)) |> Typ.temp;
        let (e1, e1_elab, m) = go(~ana=ty1, e1, m);
        let (e2, e2_elab, m) = go(~ana=ty2, e2, m);
        add(
          ~elab_term=BinOp(op, e1_elab, e2_elab) |> rewrap,
          ~elab_syn_ty=ty_out,
          ~marks=[],
          ~co_ctx=CoCtx.union([e1.co_ctx, e2.co_ctx]),
          ~probe_targets=
            SubexpProbeTargets.union_all([
              e1.probe_targets,
              e2.probe_targets,
            ]),
          m,
        );
      };
    | TupleExtension(e1, e2) =>
      let (t1, e1_elab, m) = go(e1, m);
      let m =
        switch (Typ.tuple_type(MatchedTyp.head(ctx, t1.elab_syn_ty))) {
        | Entries(_)
        | MayBeTuple => m
        | NoTuple => append_mark_exp(m, e1, [TupleExtensionRequiresTuples])
        };
      let (t2, e2_elab, m) = go(e2, m);
      let m =
        switch (Typ.tuple_type(MatchedTyp.head(ctx, t2.elab_syn_ty))) {
        | Entries(_)
        | MayBeTuple => m
        | NoTuple => append_mark_exp(m, e2, [TupleExtensionRequiresTuples])
        };

      let co_ctx = CoCtx.union([t1.co_ctx, t2.co_ctx]);
      let probe_targets =
        SubexpProbeTargets.union_all([t1.probe_targets, t2.probe_targets]);
      let elab_term = TupleExtension(e1_elab, e2_elab) |> rewrap;

      switch (
        Typ.tuple_type(MatchedTyp.head(ctx, t1.elab_syn_ty)),
        Typ.tuple_type(MatchedTyp.head(ctx, t2.elab_syn_ty)),
      ) {
      | (Entries(ts1), Entries(ts2)) =>
        let ty =
          Typ.product_extension(ts1, ts2)
          |> Option.value(~default=Unknown(Internal) |> Typ.temp);
        add(
          ~elab_term,
          ~elab_syn_ty=ty,
          ~slicer={
            syn: (eng, q) =>
              switch (
                Slicer.extension(ctx, t1.elab_syn_ty, t2.elab_syn_ty, q)
              ) {
              | Some((q1, q2)) =>
                Slicer.mine(
                  me,
                  [
                    Slicer.ask(eng, Exp.rep_id(t1.user_term), Syn, q1),
                    Slicer.ask(eng, Exp.rep_id(t2.user_term), Syn, q2),
                  ],
                )
              | None => Slicer.made(me, eng, q)
              },
            ana_of: [],
          },
          ~marks=[],
          ~co_ctx,
          ~probe_targets,
          m,
        );
      | (MayBeTuple | NoTuple, _)
      | (Entries(_), MayBeTuple | NoTuple) =>
        add(
          ~elab_term,
          ~elab_syn_ty=IdTagged.FreshGrammar.Typ.unknown(Internal),
          ~marks=[],
          ~co_ctx,
          ~probe_targets,
          m,
        )
      };

    | Tuple(es) =>
      /* TupleEntry.take_repeated_labels has the rule. */
      let taken = TupleEntry.take_repeated_labels(es);
      let expected_labels =
        LabeledTupleStaticsHelpers.expected_labels_of_ana(ctx, ana, taken);
      let expected_as_written =
        LabeledTupleStaticsHelpers.expected_labels_of_ana(ctx, ana, es);
      let original_labels = List.map(~f=TupleEntry.known_label_name, taken);
      /* A label hole could still be filled with a label inferred for another
         entry, which then has it only in its type. */
      let labels_known = !List.exists(es, ~f=TupleEntry.label_unknown);
      let (inferred_es, ana_tys, fits_without_unexpected) =
        LabeledTupleStaticsHelpers.match_entries(
          ctx,
          ~expected_labels,
          ana,
          taken,
        );
      let new_labels =
        List.map(inferred_es, ~f=((inferred, e)) =>
          Option.first_some(TupleEntry.known_label_name(e), inferred)
        );
      /* Each entry's type in the tuple's elab syn type and in its syn type:
         the same label on its value's elab syn type and syn type. */
      let (entry_infos, es_elab, m) =
        List.fold2_exn(
          ana_tys,
          inferred_es,
          ~init=([], [], m),
          ~f=((infos, elabs, m), ana, (inferred_label, entry)) => {
            let (taken_label, value) = TupleEntry.value(entry);
            let (value_info, value_elab, m) =
              go(~ana=TupleEntry.value(ana), value, m);
            let (value_info, m) =
              LabeledTupleStaticsHelpers.apply_inferred_label_exp(
                ~inferred_label,
                value_info,
                m,
              );
            let with_label =
                (label: option(Label.t))
                : (TupleEntry.t(Typ.t), TupleEntry.t(Typ.t)) =>
              switch (label) {
              | Some(l) => (
                  Labeled(IdTagged.IdTag.temp(), l, value_info.elab_syn_ty),
                  Labeled(IdTagged.IdTag.temp(), l, value_info.syn_ty),
                )
              | None =>
                let type_of_unlabeled =
                  LabeledTupleStaticsHelpers.type_of_unlabeled(ctx, value);
                (
                  type_of_unlabeled(value_info.elab_syn_ty),
                  type_of_unlabeled(value_info.syn_ty),
                );
              };
            let entry_label_to_info_map =
              entry_label_to_info_map(
                ~only_type,
                ~ctx,
                ~ancestors=ancestors_inclusive,
                ~probe_ids,
              );
            /* A label that was taken away still has its error. */
            let (taken_co_ctx, m) =
              switch (taken_label) {
              | Some((_, l)) =>
                let (co_ctx, _, m) =
                  entry_label_to_info_map(
                    ~expected_labels=expected_as_written,
                    ~is_repeated=true,
                    l,
                    m,
                  );
                (co_ctx, m);
              | None => (CoCtx.empty, m)
              };
            let (entry_tys, elab, label_co_ctx, m) =
              switch (entry) {
              | Unlabeled(_) =>
                switch (inferred_label) {
                | Some(name) => (
                    with_label(Some(Label.temp(Label(name)))),
                    labels_known
                      ? TupleEntry.labeled(name, value_elab)
                      : Unlabeled(value_elab),
                    taken_co_ctx,
                    m,
                  )
                | None => (
                    with_label(None),
                    Unlabeled(value_elab),
                    taken_co_ctx,
                    m,
                  )
                }
              | Labeled(eq, l, _) =>
                let (label_co_ctx, l_elab, m) =
                  entry_label_to_info_map(
                    ~expected_labels,
                    ~is_repeated=false,
                    l,
                    m,
                  );
                let elab: TupleEntry.t(Exp.t) =
                  Labeled(eq, l_elab, value_elab);
                (
                  with_label(Some(Label.for_type(l))),
                  elab,
                  label_co_ctx,
                  m,
                );
              };
            (
              [(value_info, entry_tys, label_co_ctx), ...infos],
              [elab, ...elabs],
              m,
            );
          },
        );
      let (entry_infos, es_elab) = (
        List.rev(entry_infos),
        List.rev(es_elab),
      );
      let value_infos =
        List.map(~f=((value_info, _, _)) => value_info, entry_infos);
      let elab_tys =
        List.map(~f=((_, (elab_ty, _), _)) => elab_ty, entry_infos);
      let syn_tys =
        List.map(~f=((_, (_, syn_ty), _)) => syn_ty, entry_infos);
      let elab_syn_ty = Prod(elab_tys) |> Typ.temp;
      let elab_term = Tuple(es_elab) |> rewrap;
      /* The labels that are only in its type are for a cast to give, or to wait
         for what the holes are filled with. */
      let casts = elab_term =>
        labels_known
          ? []
          : {
            let values =
              List.map(value_infos, ~f=(e: Info.exp) => e.elab_syn_ty);
            let own_ty =
              Prod(TupleEntry.with_values(es_elab, values)) |> Typ.temp;
            add_cast(
              ascribe(ctx, Some(elab_syn_ty), _, own_ty),
              elab_term,
              [],
            );
          };
      add(
        ~elab_term,
        ~casts,
        ~elab_syn_ty,
        ~slicer=
          slice_tuple(
            ctx,
            me,
            ana,
            ~written=
              List.map(
                taken,
                ~f=TupleEntry.map(((_, value)) => Exp.rep_id(value)),
              ),
            List.map(inferred_es, ~f=((inferred, entry)) =>
              (
                TupleEntry.map(((_, value)) => Exp.rep_id(value), entry),
                inferred,
              )
            ),
            ~shell=id =>
            List.map(taken, ~f=entry => snd(TupleEntry.value(entry)))
            |> List.filter(~f=value => Id.equal(Exp.rep_id(value), id))
            |> List.concat_map(~f=value =>
                 [id, Exp.rep_id(Exp.strip_wrappers(value))]
               )
          ),
        ~syn_ty=Prod(syn_tys) |> Typ.temp,
        /* The errors on its labels may already say why it does not fit. */
        ~mark_mismatch=
          !fits_without_unexpected
          && !
               LabeledTupleStaticsHelpers.repeats_explain_misfit(
                 ctx,
                 ~ana,
                 ~written=List.length(es),
                 ~distinct=LabeledTupleStaticsHelpers.count_distinct(es),
               ),
        ~written_size=List.length(es),
        ~co_ctx=
          CoCtx.union(
            List.map(entry_infos, ~f=((value_info, _, label_co_ctx)) =>
              CoCtx.union([value_info.co_ctx, label_co_ctx])
            ),
          ),
        ~probe_targets=
          SubexpProbeTargets.union_all(
            List.map(~f=Info.exp_probe_targets, value_infos),
          ),
        ~label_inference=
          Some(
            LabeledTupleHelpers.derive_label_inference_info(
              original_labels,
              new_labels,
            ),
          ),
        m,
      );
    | LabelLit(name) =>
      add(
        ~elab_term=LabelLit(name) |> rewrap,
        ~elab_syn_ty=Unknown(Internal) |> Typ.temp,
        ~marks=[UnexpectedLabelSort(name)],
        ~co_ctx=CoCtx.empty,
        m,
      )
    | BuiltinFun(string) =>
      /* Only the names in Builtins.forms_init have an OCaml implementation
         that Transition can apply. Builtins.ctx_init also types the builtins
         written in Hazel and the constants, which are no BuiltinFun. */
      let fn_entry =
        VarMap.contains(Builtins.forms_init, string)
          ? Ctx.lookup_var(Builtins.ctx_init(None), string) : None;
      switch (fn_entry) {
      | Some(var) =>
        add(
          ~elab_term=BuiltinFun(string) |> rewrap,
          ~elab_syn_ty=var.typ,
          ~marks=[],
          ~co_ctx=CoCtx.empty,
          m,
        )
      | None =>
        /* Transition raises InvalidBuiltin on any other name. Invalid is
           Indet there and synthesizes the same Unknown(Internal). Not Var,
           which would resolve against an enclosing binding of that name. */
        add(
          ~elab_term=Invalid(string) |> rewrap,
          ~elab_syn_ty=SynTy.unknown_internal(),
          ~marks=[Mark.Free(string)],
          ~co_ctx=CoCtx.empty,
          m,
        )
      };

    | Dot(e1, l) =>
      let (info_e1, e1_elab, m) = go(~ana=syn, e1, m);
      /* Dot looks through one List level (column projection over a list
         of labeled tuples), so the element head must be resolved too. */
      let whnf_dot = ty => {
        let ty = MatchedTyp.head(ctx, ty);
        switch (Typ.term_of(ty)) {
        | List(inner) =>
          let inner' = MatchedTyp.head(ctx, inner);
          phys_equal(inner', inner)
            ? ty
            : {
              ...ty,
              term: List(inner'),
            };
        | _ => ty
        };
      };
      let labels_of = ts =>
        List.filter_map(~f=Typ.match_tup_label, ts) |> List.map(~f=fst);
      let ty = whnf_dot(info_e1.elab_syn_ty);
      let dot_labels =
        switch (ty.term) {
        | Prod(ts)
        | List({ term: Prod(ts), _ }) => labels_of(ts)
        | _ => []
        };
      let holder: Mark.label_holder =
        ModuleHelpers.names_module(e1) ? Module : Tuple;
      /* The field's type, or why the label names no field */
      let field = (ts): (option(Typ.t), list(Mark.t)) =>
        switch (l.term) {
        | Label(name) =>
          switch (Typ.project_type(ts, name)) {
          | Some(typ) => (Some(typ), [])
          | None => (None, [LabelNotFound(holder, name, labels_of(ts))])
          }
        | Invalid(_)
        | EmptyHole
        | MultiHole(_)
        | ExplicitNonlabel => (None, [])
        };
      let unknown = Unknown(Internal) |> Typ.temp;
      let (elab_syn_ty, dot_marks, label_marks) =
        switch (ty.term) {
        | Prod(ts) =>
          let (typ, label_marks) = field(ts);
          (Option.value(typ, ~default=unknown), [], label_marks);
        | List(elem) =>
          switch (elem.term) {
          | Prod(ts) =>
            let (typ, label_marks) = field(ts);
            (
              typ
              |> Option.map(~f=typ => List(typ) |> Typ.temp)
              |> Option.value(~default=unknown),
              [],
              label_marks,
            );
          | Unknown(_) => (List(unknown) |> Typ.temp, [], [])
          | Parens(_)
          | Projector(_)
          | Atom(_)
          | DrvQuoteTy(_)
          | Var(_)
          | List(_)
          | Arrow(_)
          | Sum(_)
          | TypAbs(_)
          | TypParamAp(_)
          | TypTuple(_)
          | Deferral
          | Label(_)
          | Rec(_)
          | Poly(_)
          | ProdProjection(_)
          | ProdExtension(_)
          | Sig(_) => (unknown, [Mark.DotOperatorRequiresTuple], [])
          }
        /* a hole may be filled with a tuple */
        | Unknown(_) => (unknown, [], [])
        | Parens(_)
        | Projector(_)
        | Atom(_)
        | DrvQuoteTy(_)
        | Var(_)
        | Arrow(_)
        | Sum(_)
        | TypAbs(_)
        | TypParamAp(_)
        | TypTuple(_)
        | Deferral
        | Label(_)
        | Rec(_)
        | Poly(_)
        | ProdProjection(_)
        | ProdExtension(_)
        | Sig(_) => (unknown, [Mark.DotOperatorRequiresTuple], [])
        };
      let label_marks =
        switch (l.term) {
        | ExplicitNonlabel => [Mark.BadLabel(Label(l)), ...label_marks]
        | Label(_)
        | Invalid(_)
        | EmptyHole
        | MultiHole(_) => label_marks
        };
      let (label_co_ctx, l_elab, m) =
        label_to_info_map(
          ~only_type,
          ~ctx,
          ~ancestors=ancestors_inclusive,
          ~probe_ids,
          ~marks=label_marks,
          ~dot_labels,
          l,
          m,
        );
      add(
        ~elab_term=Dot(e1_elab, l_elab) |> rewrap,
        ~elab_syn_ty,
        ~slicer={
          syn: (eng, q) => {
            let field = q =>
              switch (l.term, ty.term) {
              | (Label(name), Prod(ts)) => Slicer.projection(name, ts, q)
              | (Label(name), List({ term: Prod(ts), _ })) =>
                Slicer.list_of(
                  Slicer.projection(name, ts, Slicer.part(q, 0)),
                )
              | _ => TypGap.gap
              };
            Slicer.is_gap(q)
              ? Slicer.gap
              : Slicer.keep(
                  [me, Label.rep_id(l)],
                  [
                    Slicer.ask(
                      eng,
                      Exp.rep_id(info_e1.user_term),
                      Syn,
                      field(q),
                    ),
                  ],
                );
          },
          ana_of: [],
        },
        ~marks=dot_marks,
        ~co_ctx=CoCtx.union([info_e1.co_ctx, label_co_ctx]),
        ~probe_targets=info_e1.probe_targets,
        m,
      );
    | Test(e) =>
      let (e, e_elab, m) = go(~ana=Atom(Bool) |> Typ.temp, e, m);
      add(
        ~elab_term=Test(e_elab) |> rewrap,
        ~elab_syn_ty=Prod([]) |> Typ.temp,
        ~marks=[],
        ~co_ctx=e.co_ctx,
        ~probe_targets=e.probe_targets,
        m,
      );
    | HintedTest(e, hint) =>
      let (e, e_elab, m) = go(~ana=Atom(Bool) |> Typ.temp, e, m);
      /* No expected type: a hint of another type is told the same as any
         other that is not a literal, not first that its type is wrong. A
         hole cannot be wrong, and still says what to write. */
      let is_hole = Poly.equal(Exp.strip_wrappers(hint).term, EmptyHole);
      let hint_ana = is_hole ? Atom(String) |> Typ.temp : syn;
      let (hint, hint_elab, m) = go(~ana=hint_ana, hint, m);
      /* The hint is never evaluated, so it has to be written out. One that
         is not elaborates to a hole: evaluation gets a string or nothing. */
      let core = Exp.strip_wrappers(hint.user_term);
      let (hint_elab, m) =
        switch (Unboxing.unbox(Atom(String), core)) {
        | Matches(_) => (hint_elab, m)
        | DoesNotMatch
        | IndetMatch =>
          /* One error is enough, and a hole is not one. */
          let needs_mark =
            !is_hole
            && Map.lookup_exp(Exp.rep_id(core), m)
            |> Option.for_all(~f=(info: Info.exp) =>
                 List.is_empty(info.marks)
               );
          let (hint_elab, m) =
            /* Discard any inserted casts along with the rejected hint.
               Its own id is the one with the program entry. */
            in_program(
              e =>
                {
                  ...e,
                  term: EmptyHole,
                },
              hint.user_term,
              m,
            );
          (
            hint_elab,
            needs_mark
              ? append_mark_exp(m, hint.user_term, [ExpectedStringLiteral])
              : m,
          );
        };
      add(
        ~elab_term=HintedTest(e_elab, hint_elab) |> rewrap,
        ~elab_syn_ty=Prod([]) |> Typ.temp,
        ~marks=[],
        ~co_ctx=CoCtx.union([e.co_ctx, hint.co_ctx]),
        ~probe_targets=
          SubexpProbeTargets.union_all([e.probe_targets, hint.probe_targets]),
        m,
      );
    | Filter(Filter({ pat: cond, act }), body) =>
      let (cond, cond_elab, m) = go(~ana=syn, cond, m, ~is_in_filter=true);
      let (body, body_elab, m) = go(~ana, body, m);
      add(
        ~elab_term=
          Filter(
            Filter({
              act,
              pat: cond_elab,
            }),
            body_elab,
          )
          |> rewrap,
        ~slicer=Slicer.pass(me, Exp.rep_id(body.user_term)),
        ~elab_syn_ty=body.elab_syn_ty,
        ~syn_ty=body.syn_ty,
        ~marks=[],
        ~co_ctx=CoCtx.union([cond.co_ctx, body.co_ctx]),
        ~probe_targets=
          SubexpProbeTargets.union_all([
            cond.probe_targets,
            body.probe_targets,
          ]),
        m,
      );
    | Filter(Residue(i, act), body) =>
      let (body, body_elab, m) = go(~ana, body, m);
      add(
        ~elab_term=Filter(Residue(i, act), body_elab) |> rewrap,
        ~slicer=Slicer.pass(me, Exp.rep_id(body.user_term)),
        ~elab_syn_ty=body.elab_syn_ty,
        ~syn_ty=body.syn_ty,
        ~marks=[],
        ~co_ctx=CoCtx.union([body.co_ctx]),
        ~probe_targets=body.probe_targets,
        m,
      );
    | Seq(e1, e2) =>
      let (e1, e1_elab, m) = go(~ana=syn, e1, m);
      let (e2, e2_elab, m) = go(~ana, e2, m);
      add(
        ~elab_term=Seq(e1_elab, e2_elab) |> rewrap,
        ~slicer=Slicer.pass(me, Exp.rep_id(e2.user_term)),
        ~elab_syn_ty=e2.elab_syn_ty,
        ~syn_ty=e2.syn_ty,
        ~marks=[],
        ~co_ctx=CoCtx.union([e1.co_ctx, e2.co_ctx]),
        ~probe_targets=
          SubexpProbeTargets.union_all([e1.probe_targets, e2.probe_targets]),
        m,
      );
    | Constructor(ctr, ty) =>
      let ({ annotation, type_args, typ: syn_ty, marks, _ }: ConstructorStaticsHelpers.resolved) as resolved =
        ConstructorStaticsHelpers.resolve(ctx, ctr, ana, ty);
      /* Where elaboration has recorded a type, the constructor is known. */
      let stands_for =
        switch (ty) {
        | Some(Some(_)) => None
        | Some(None)
        | None => Ctx.lookup_value(ctx, ctr)
        };
      switch (marks, stands_for) {
      /* A module, whose name is written as a constructor's is */
      | (_, Some(Variable({ name, typ, id: binder, _ }))) =>
        let co_ctx = CoCtx.singleton(name, Exp.rep_id(uexp), ana);
        let (info, elab_term, m) =
          add(
            ~elab_term=Var(name) |> rewrap,
            ~elab_syn_ty=typ,
            ~slicer=slice_var(me, binder),
            ~marks=[],
            ~co_ctx,
            m,
          );
        let m =
          add_info(
            ids,
            Info.InfoExp({
              ...info,
              cls: Exp(Var),
            }),
            m,
          );
        (info, elab_term, m);
      | ([FreeConstructor(_)], Some(Constructor(_)) | None) =>
        let elab_term = Constructor(ctr, Some(None)) |> rewrap;
        add(~elab_term, ~elab_syn_ty=syn_ty, ~marks, ~co_ctx=CoCtx.empty, m);
      | _ =>
        /* Embed the selected schema once, even when this use supplies
           its arguments implicitly. */
        let annotation = embedded_typ(ctx, annotation) |> Typ.all_ids_temp;
        let elab_term =
          switch (type_args) {
          | [] => Constructor(ctr, Some(Some(annotation))) |> rewrap
          | [_, ..._] =>
            let elab_type_args =
              List.map(type_args, ~f=arg =>
                Kinding.erase_kind_errors(ctx, arg)
                |> embedded_typ(ctx)
                |> Typ.all_ids_temp
              );
            ConstructorStaticsHelpers.wrap_typ_param_aps(
              ~rewrap,
              IdTagged.mk_internal(
                [Id.derive_implicit(~salt="elab-ctor", Exp.rep_id(uexp))],
                Constructor(ctr, Some(Some(annotation))): Exp.term,
              ),
              elab_type_args,
            );
          };
        /* The type the annotation gives it, at the type arguments. add refines it
           by ana, which keeps names written there, `List(Int)`, for messages and
           for the surrounding `Ap` to pass on to nested constructors. */
        add(
          ~elab_term,
          ~casts=d => is_ap_head ? [] : add_cast(ascribe_constructor, d, []),
          ~elab_syn_ty=syn_ty,
          ~slicer=slice_ctr(ctx, me, ctr, ~ana, ~resolved=lazy(resolved)),
          ~refined_by_ana=true,
          ~marks,
          ~co_ctx=CoCtx.empty,
          m,
        );
      };
    | Ap(dir, fn, arg) =>
      switch (fn.term) {
      | LivelitName(s) =>
        let livelit = Ctx.lookup_livelit(ctx, s);
        let (expansion_t, model_t) =
          switch (livelit) {
          | Some({ expansion_t, model_t, _ }) => (expansion_t, model_t)
          | None => (SynTy.unknown_internal(), SynTy.unknown_internal())
          };
        let (fn, fn_elab, m) = go(~ana=expansion_t, fn, m);
        let (arg, arg_elab, m) = go(~ana=model_t, arg, m);
        let application: Exp.term = Ap(dir, fn_elab, arg_elab);
        let (term, marks) =
          switch (livelit) {
          | None => (application, [])
          | Some({ expand, _ }) =>
            switch (expand(arg.user_term)) {
            | Some(expanded) => (expanded.term, [])
            | None => (application, [Mark.BadLivelitModel(expansion_t)])
            }
          };
        /* The expansion takes the application's id. Only the model
           reads variables, whether or not expansion succeeded. */
        add(
          ~elab_term=rewrap(term),
          ~elab_syn_ty=expansion_t,
          ~marks,
          ~co_ctx=arg.co_ctx,
          ~probe_targets=
            SubexpProbeTargets.union_all([
              fn.probe_targets,
              arg.probe_targets,
            ]),
          m,
        );
      | _ =>
        /* If this is a builtin with custom statics */
        let custom_statics = custom_statics_of_head(ctx, fn);

        /* This logic lets us treat constructors differently to functions in
           terms of error localization */
        let fn_ana =
          switch (Exp.ctr_name(fn)) {
          | Some(name) =>
            switch (ConstructorStaticsHelpers.ctr_ana_typ(ctx, ana, name)) {
            | Some(ty_ana) =>
              switch (MatchedTyp.arrow(ctx, ty_ana)) {
              | Some((ty1, ty2)) => Typ.descendant(ty_ana, Arrow(ty1, ty2))
              | None => Arrow(syn, syn) |> Typ.temp
              }
            | None => Arrow(syn, syn) |> Typ.temp
            }
          | None => Arrow(syn, syn) |> Typ.temp
          };
        let (fn, fn_elab, m) = go(~ana=fn_ana, ~is_ap_head=true, fn, m);
        let slice_fn = (fn: Info.exp) =>
          slice_fn_position(
            ctx,
            me,
            Exp.rep_id(fn.user_term),
            ~result_by_ctr=true,
            ~ctr_ana=
              Option.bind(Exp.ctr_name(fn.user_term), ~f=name =>
                ConstructorStaticsHelpers.ctr_ana_typ(ctx, ana, name)
                |> Option.bind(~f=MatchedTyp.arrow(ctx))
                |> Option.map(~f=_ => (name, ana))
              ),
          );
        switch (custom_statics) {
        | Some(kind) =>
          CustomStatics.custom_statics_ap(
            ~annotation=uexp.annotation,
            ~ctx,
            ~fn_info=fn,
            kind,
            (module
             {
               let uexp_to_info_map =
                   (~ctx, ~ana=?, ~is_in_filter=?, ~ancestors=?, exp, m) =>
                 go(~ctx, ~ana?, ~is_in_filter?, ~ancestors?, exp, m);
               let add = add;
             }),
            m,
            arg,
          )
        | None =>
          let (ty_in, ty_out) =
            MatchedTyp.arrow_tolerant(ctx, fn.elab_syn_ty);
          let (arg, arg_elab, m) = go(~ana=ty_in, arg, m);
          let (arg_elab, m) =
            cast_in_program(
              ascribe_argument_of(ctx, ~fn=fn_elab, ty_in),
              arg_elab,
              arg.elab_syn_ty,
              m,
            );
          let elab_term = Ap(dir, fn_elab, arg_elab) |> rewrap;
          let slicer =
            slice_ap(
              ctx,
              me,
              ~fn=Exp.rep_id(fn.user_term),
              ~fn_ty=fn.elab_syn_ty,
              ~arg=Exp.rep_id(arg.user_term),
              ~fn_position=slice_fn(fn),
            );
          let co_ap = CoCtx.union([fn.co_ctx, arg.co_ctx]);
          let probe_targets_ap =
            SubexpProbeTargets.union_all([
              fn.probe_targets,
              arg.probe_targets,
            ]);
          Id.is_nullary_ap_flag(IdTagged.ids(arg.user_term))
          && !Typ.is_consistent(ctx, ty_in, Prod([]) |> Typ.temp)
            ? add(
                ~elab_term,
                ~elab_syn_ty=ty_out,
                ~slicer,
                ~marks=[BadTrivAp(ty_in)],
                ~co_ctx=co_ap,
                ~probe_targets=probe_targets_ap,
                m,
              )
            : add(
                ~elab_term,
                ~elab_syn_ty=ty_out,
                ~slicer,
                ~marks=[],
                ~co_ctx=co_ap,
                ~probe_targets=probe_targets_ap,
                m,
              );
        };
      }
    | TypAp(fn, utyp) =>
      let typfn_ana = Poly(EmptyHole |> TPat.fresh, syn) |> Typ.temp;
      let (fn, fn_elab, m) = go(~ana=typfn_ana, ~is_ap_head=true, fn, m);
      let (_, arg_ty, m) =
        utyp_to_ty_and_info_map(
          ~only_type,
          ~ctx,
          ~ancestors=ancestors_inclusive,
          utyp,
          m,
        );
      let elab_term = TypAp(fn_elab, embedded_typ(ctx, arg_ty)) |> rewrap;
      let own_cast = add_cast(ascribe_constructor, _, []);
      let casts = d => is_ap_head ? [] : own_cast(d);
      let unknown = Unknown(Internal) |> Typ.temp;
      let (option_name, ty_body) =
        MatchedTyp.poly_pair_tolerant(ctx, fn.elab_syn_ty);
      /* `e@<T1, T2>` (a `TypTuple`) instantiates every binder of a
         multi-binder `poly a, b -> …` at once. On an arity mismatch the
         result is unknown, so the body's binders don't leak out. */
      let (casts, elab_syn_ty, marks) =
        switch (option_name) {
        | None => (casts, ty_body, []) /* invalid name matches with no free type variables. */
        /* It takes any arguments, and names none in its body. */
        | Some(name) when TPat.binds_any_number(name) => (
            casts,
            ty_body,
            [],
          )
        | Some(name) =>
          let binders = TPat.binders_of(name);
          let args = TypDeferral.slots(arg_ty);
          let (expected, actual) = (
            List.length(binders),
            List.length(args),
          );
          if (expected == actual) {
            (casts, Typ.subst_many(args, binders, ty_body), []);
          } else {
            /* Evaluation goes on with `?` for each binder (DHExp.type_args), and
               the type that gives is cast to `?`, so that the mark is the only
               one. */
            let ty =
              Typ.subst_many(
                List.map(binders, ~f=_ => unknown),
                binders,
                ty_body,
              );
            (
              (
                d =>
                  add_cast(
                    cast_unless_equal(ctx, unknown, _, ty),
                    d,
                    own_cast(d),
                  )
              ),
              unknown,
              [
                Mark.TypFunApplyArityMismatch({
                  expected,
                  actual,
                }),
              ],
            );
          };
        };
      add(
        ~elab_term,
        ~casts,
        ~elab_syn_ty,
        ~slicer=
          slice_typ_ap(
            ctx,
            me,
            ~fn=Exp.rep_id(fn.user_term),
            ~literal=
              switch (Exp.term_of(Exp.strip_wrappers(fn.user_term))) {
              | TypFun(_, written_body, _) =>
                Some((
                  [
                    Exp.rep_id(fn.user_term),
                    Exp.rep_id(Exp.strip_wrappers(fn.user_term)),
                  ],
                  Exp.rep_id(written_body),
                ))
              | _ => None
              },
            ~binder=option_name,
            ~body=ty_body,
            ~written=utyp,
          ),
        ~marks,
        ~co_ctx=fn.co_ctx,
        ~probe_targets=fn.probe_targets,
        m,
      );
    | DeferredAp(fn, args) =>
      /* If this is a builtin with custom statics */
      let custom_statics = custom_statics_of_head(ctx, fn);

      /* This logic lets us treat constructors differently to functions in
         terms of error localization */
      let fn_ana =
        switch (Exp.ctr_name(fn)) {
        | Some(name) =>
          switch (ConstructorStaticsHelpers.ctr_ana_typ(ctx, ana, name)) {
          | Some(ty_ana) =>
            switch (MatchedTyp.arrow(ctx, ty_ana)) {
            | Some((ty1, ty2)) => Arrow(ty1, ty2) |> Typ.temp
            | None => Arrow(syn, syn) |> Typ.temp
            }
          | None => Arrow(syn, syn) |> Typ.temp
          }
        | None => Arrow(syn, syn) |> Typ.temp
        };
      let (fn, fn_elab, m) = go(~ana=fn_ana, fn, m);
      let fn_id = Exp.rep_id(fn.user_term);
      let fn_position =
        slice_fn_position(
          ctx,
          me,
          fn_id,
          ~result_by_ctr=true,
          ~ctr_ana=
            Option.bind(Exp.ctr_name(fn.user_term), ~f=name =>
              ConstructorStaticsHelpers.ctr_ana_typ(ctx, ana, name)
              |> Option.bind(~f=MatchedTyp.arrow(ctx))
              |> Option.map(~f=_ => (name, ana))
            ),
        );
      let arg_values = List.map(~f=TupleEntry.value, args);
      let (ty_in, ty_out) = MatchedTyp.arrow_tolerant(ctx, fn.elab_syn_ty);
      /* As for a tuple */
      let taken = TupleEntry.take_repeated_labels(args);
      let expected_labels =
        LabeledTupleStaticsHelpers.expected_labels_of_ana(ctx, ty_in, taken);
      let expected_as_written =
        LabeledTupleStaticsHelpers.expected_labels_of_ana(ctx, ty_in, args);
      let entry_label_to_info_map =
        entry_label_to_info_map(
          ~only_type,
          ~ctx,
          ~ancestors=ancestors_inclusive,
          ~probe_ids,
        );
      let as_written = args;
      /* The arguments with their labels elaborated */
      let ((label_co_ctxs, m), args) =
        List.fold_map(taken, ~init=([], m), ~f=((co_ctxs, m), arg) =>
          switch (arg) {
          | Grammar.Labeled(eq, l, (_, value)) =>
            let (co_ctx, l_elab, m) =
              entry_label_to_info_map(
                ~expected_labels,
                ~is_repeated=false,
                l,
                m,
              );
            (
              ([co_ctx, ...co_ctxs], m),
              Grammar.Labeled(eq, l_elab, value),
            );
          | Unlabeled((Some((_, l)), value)) =>
            let (co_ctx, _, m) =
              entry_label_to_info_map(
                ~expected_labels=expected_as_written,
                ~is_repeated=true,
                l,
                m,
              );
            (([co_ctx, ...co_ctxs], m), Unlabeled(value));
          | Unlabeled((None, value)) => ((co_ctxs, m), Unlabeled(value))
          }
        );
      /* The variables the function and the argument labels use */
      let fn_co_ctx = CoCtx.union([fn.co_ctx, ...label_co_ctxs]);

      let (info, elab, m) =
        switch (custom_statics) {
        | Some(kind) =>
          CustomStatics.custom_statics_deferred_ap(
            ~annotation=uexp.annotation,
            ~ctx,
            ~ana,
            ~fn_info={
              ...fn,
              co_ctx: fn_co_ctx,
            },
            kind,
            (module
             {
               let uexp_to_info_map =
                   (~ctx, ~ana=?, ~is_in_filter=?, ~ancestors=?, exp, m) =>
                 go(~ctx, ~ana?, ~is_in_filter?, ~ancestors?, exp, m);
               let add = add;
             }),
            m,
            ~as_written,
            args,
          )
        | None =>
          let num_args = List.length(args);
          switch (MatchedTyp.args(ctx, ty_in, num_args)) {
          | Ok(fields) =>
            let partial =
              LabeledTupleStaticsHelpers.partial_application(
                ctx,
                ~ana,
                fields,
                args,
              );
            let written = args;
            let (fields, args) = List.unzip(partial.placed);
            let arg_values = List.map(args, ~f=TupleEntry.value);
            let ty_ins = List.map(fields, ~f=TupleEntry.value);
            let ((args_infos, args_elabs), m) =
              map_m_go(m, ty_ins, arg_values);
            let (args_elabs, m) =
              cast_arguments(ctx, ty_ins, args_infos, args_elabs, m);
            let arg_co_ctx =
              CoCtx.union(List.map(~f=Info.exp_co_ctx, args_infos));
            let arg_probe_targets =
              SubexpProbeTargets.union_all(
                List.map(~f=Info.exp_probe_targets, args_infos),
              );
            /* An argument whose label cannot be its field's, such as an
               explicit _ at a labeled field, misfits the input type as it
               would in a tuple. A label already marked unexpected is not
               reported again. */
            let marked_unexpected = arg =>
              switch (TupleEntry.known_label_name(arg), expected_labels) {
              | (Some(name), Some(expected)) =>
                !Set.mem(expected.set, name)
              | (Some(_), None)
              | (None, _) => false
              };
            let misplaced =
              List.exists2_exn(fields, args, ~f=(field, arg) =>
                switch (
                  TupleEntry.line_up(
                    Typ.label_claim(field),
                    TupleEntry.term_claim(arg),
                  )
                ) {
                | Differ => !marked_unexpected(arg)
                | Agree(_)
                | NotKnownYet(_) => false
                }
              );
            /* A single argument is a tuple if it is labeled, if only with `_`,
               or has got its field's name, and otherwise a value by itself.
               It misfits as the argument of a full application would. */
            let misfit_alone =
              switch (fields, args) {
              | ([field], [arg]) =>
                switch (arg, Typ.tuple_type(MatchedTyp.head(ctx, ty_in))) {
                | (Labeled(eq, l, _), NoTuple) when !marked_unexpected(arg) =>
                  Some(
                    Prod([Labeled(eq, l, TupleEntry.value(field))])
                    |> Typ.temp,
                  )
                | (Unlabeled(_), Entries(_)) =>
                  Some(TupleEntry.value(field))
                | (Labeled(_), NoTuple | Entries(_) | MayBeTuple)
                | (Unlabeled(_), NoTuple | MayBeTuple) => None
                }
              | ([] | [_, _, ..._], _)
              | ([_], [] | [_, _, ..._]) => None
              };
            let marks =
              switch (misfit_alone) {
              | Some(syn) => [
                  Mark.ExpectationMismatch({
                    ana: ty_in,
                    syn,
                    written_size: None,
                  }),
                ]
              | None =>
                misplaced
                  ? [
                    Mark.ExpectationMismatch({
                      ana: ty_in,
                      syn:
                        Prod(
                          TupleEntry.with_values(
                            args,
                            List.map(args_infos, ~f=(info: Info.exp) =>
                              info.syn_ty
                            ),
                          ),
                        )
                        |> Typ.temp,
                      written_size: None,
                    }),
                  ]
                  : []
              };
            add(
              ~elab_term=
                DeferredAp(fn_elab, TupleEntry.with_values(args, args_elabs))
                |> rewrap,
              ~casts=
                LabeledTupleStaticsHelpers.ascribe_partial_application(
                  ctx,
                  ~ty_out,
                  partial,
                ),
              ~elab_syn_ty=Arrow(partial.left, ty_out) |> Typ.temp,
              ~slicer=
                slice_deferred_ap(
                  ctx,
                  me,
                  ~fn=fn_id,
                  ~fn_ty=fn.elab_syn_ty,
                  ~ty_in,
                  ~fn_position,
                  ~written,
                  partial,
                ),
              ~marks,
              ~co_ctx=CoCtx.union([fn_co_ctx, arg_co_ctx]),
              ~probe_targets=
                SubexpProbeTargets.union_all([
                  fn.probe_targets,
                  arg_probe_targets,
                ]),
              m,
            );
          | Error(expected) =>
            let ty_ins =
              List.init(num_args, ~f=_ => Unknown(Internal) |> Typ.temp);
            let ((arg_infos, args_elabs), m) =
              map_m_go(m, ty_ins, arg_values);
            let arg_co_ctx =
              CoCtx.union(List.map(~f=Info.exp_co_ctx, arg_infos));
            let arg_probe_targets =
              SubexpProbeTargets.union_all(
                List.map(~f=Info.exp_probe_targets, arg_infos),
              );
            add(
              ~elab_term=
                DeferredAp(fn_elab, TupleEntry.with_values(args, args_elabs))
                |> rewrap,
              ~elab_syn_ty=Unknown(Internal) |> Typ.temp,
              ~slicer={
                ...Slicer.default(me),
                ana_of: [(fn_id, fn_position)],
              },
              ~marks=[
                IsBadPartialAp(
                  ArityMismatch({
                    expected,
                    actual: num_args,
                  }),
                ),
              ],
              ~co_ctx=CoCtx.union([fn_co_ctx, arg_co_ctx]),
              ~probe_targets=
                SubexpProbeTargets.union_all([
                  fn.probe_targets,
                  arg_probe_targets,
                ]),
              m,
            );
          };
        };
      (info, elab, m);
    | Fun(p, e, typ, n) =>
      let pat_typ_refs = ModuleHelpers.collect_pat_type_refs(ctx, p);
      let (mode_pat, mode_body) = MatchedTyp.arrow_tolerant(ctx, ana);
      /* The type elaboration recorded, whose names are read where the function
         now stands: a step can put it under a binder of the same name. */
      let mode_pat =
        Option.value_map(typ, ~default=mode_pat, ~f=Typ.resolve_vars(ctx));
      let p' = binder_info(~ana=mode_pat, p);
      let (e, e_elab, m) = go(~ctx=p'.ctx, ~ana=mode_body, e, m);
      /* Second pass: re-analyze the pattern to attach the body's co_ctx, at
         what the first pass knew of the argument, as a `let`, a `case` and a
         `fix` do: what the pattern itself says more, its variables cast to. */
      let (p, p_elab, m) =
        go_pat(~is_synswitch=false, ~co_ctx=e.co_ctx, ~ana=mode_pat, p, m);
      let elab_syn_ty_fun = Arrow(p.ty, e.elab_syn_ty) |> Typ.temp;
      /* Once, for the coverage check and the elaboration: it can be large. */
      let param_ty = embedded_typ(ctx, p.ty);
      /* Irrefutable patterns exhaust any type: skip the coverage check. */
      let p_constraint = Info.pat_constraint(p);
      let marks_fun =
        if (Coverage.Constraint.is_irrefutable(p_constraint)) {
          [];
        } else {
          let Coverage.CheckMatrix.{ exhaustiveness, _ } =
            check_coverage(~ctx, param_ty, [p]);
          switch (exhaustiveness) {
          | Exhaustive => []
          | Inexhaustive(unseen_pattern) => [
              Mark.InexhaustiveMatch(elab_syn_ty_fun, [], unseen_pattern),
            ]
          };
        };
      let elab_term =
        Fun(cast_param(ctx, p_elab, p.ty), e_elab, Some(param_ty), n)
        |> rewrap;
      add(
        ~elab_term,
        ~elab_syn_ty=elab_syn_ty_fun,
        ~slicer=
          slice_fun(
            ctx,
            me,
            ~ana,
            ~mode_pat,
            ~recorded=Option.is_some(typ),
            p,
            Exp.rep_id(e.user_term),
          ),
        ~syn_ty=Arrow(p.ty, e.syn_ty) |> Typ.temp,
        ~marks=marks_fun,
        ~co_ctx=CoCtx.union([CoCtx.mk(ctx, p.ctx, e.co_ctx), pat_typ_refs]),
        ~probe_targets=
          SubexpProbeTargets.union_all([p.probe_targets, e.probe_targets]),
        m,
      );
    | Forall(p, e) =>
      let p' = binder_info(p);
      let (e, e_elab, m) =
        go(~ctx=p'.ctx, ~ana=Atom(Bool) |> Typ.temp, e, m);
      /* Re-analyze the binder with the body's co_ctx so its unused warning
         sees uses in the body. */
      let (p, p_elab, m) =
        go_pat(~is_synswitch=false, ~co_ctx=e.co_ctx, p, m);
      add(
        ~elab_term=Forall(p_elab, e_elab) |> rewrap,
        ~elab_syn_ty=Atom(Bool) |> Typ.temp,
        ~marks=[],
        ~co_ctx=CoCtx.mk(ctx, p.ctx, e.co_ctx),
        ~probe_targets=
          SubexpProbeTargets.union_all([p.probe_targets, e.probe_targets]),
        m,
      );
    | TypFun(utpat, body, tfname) =>
      /* `utpat` may be a single binder or a `TPat.Tuple([…])`
         representing a multi-binder `typfun a, b -> e`. Extend the
         context with each binder, and rename the expected Poly's
         binders to the user-written names, all at once: renaming one
         at a time would capture when the names are permuted
         (`typfun b, a -> …` against `poly a, b -> …`). */
      let (name_expected_opt, item) =
        MatchedTyp.poly_pair_tolerant(ctx, ana);
      let m =
        utpat_to_info_map(
          ~only_type,
          ~ctx,
          ~ancestors=ancestors_inclusive,
          utpat,
          m,
        )
        |> snd;
      let ctx_called =
        Option.value_map(name_expected_opt, ~default=ctx, ~f=expected =>
          ImplicitQuantification.call_otherwise(ctx, scope, ~expected, utpat)
        );
      let bind_in = ctx =>
        Typ.bind_tpat_abstract(~site=true, ~skip_base=true, ctx, utpat);
      /* A name of the annotation that has no other here is `?`, also in the
         type of the `typfun`, which is read where nothing binds it. */
      let leave =
        phys_equal(ctx_called, ctx)
          ? Fn.id : Typ.unbound_to_unknown(fst(bind_in(ctx)));
      let (ctx_body, utpat) = bind_in(ctx_called);
      let user_binders = TPat.binders_of(utpat);
      let mode_body =
        switch (name_expected_opt) {
        | Some(expected_tpat) =>
          /* Each expected binder by the name the user has for it, and `?` where
             there is none: a hole, a name of a base type (an error), or another
             number of binders, which the abstraction reports if it does not fit.
             The expected name is not in scope in the body, where it could mean
             another binder or an outer type. */
          let expected_binders = TPat.binders_of(expected_tpat);
          let name_of = (user_b): Typ.t =>
            switch (TPat.tyvar_of_utpat(user_b)) {
            | Some(name) when !Ctx.is_base_typ(name) =>
              TypSourceId.sourced(TPat.rep_id(user_b), Var(name): Typ.term)
            | Some(_)
            | None => Unknown(Internal) |> Typ.temp
            };
          let args =
            List.length(expected_binders) == List.length(user_binders)
              ? List.map(user_binders, ~f=name_of)
              : List.map(expected_binders, ~f=_ =>
                  Unknown(Internal) |> Typ.temp
                );
          Typ.subst_many(args, expected_binders, item);
        | None => item
        };
      let quantified = (ty: Typ.t): Typ.t => {
        let poly: Typ.t = Poly(utpat, leave(ty)) |> Typ.temp;
        ImplicitQuantification.has_implicit_id(ids)
        && Option.is_some(name_expected_opt)
          ? Typ.with_sources_of(MatchedTyp.head(ctx, ana), poly) : poly;
      };
      /* Only an inserted TypFun passes its chain through to the same
         source expression. A written TypFun starts with an empty chain. */
      let (body, body_elab, m) =
        go(~ctx=ctx_body, ~ana=mode_body, ~chain, body, m);
      add(
        ~elab_term=TypFun(utpat, body_elab, tfname) |> rewrap,
        ~slicer=
          slice_typ_fun(
            ctx,
            me,
            ~ana,
            ~expected=name_expected_opt,
            ~mode_body,
            utpat,
            Exp.rep_id(body.user_term),
          ),
        ~elab_syn_ty=quantified(body.elab_syn_ty),
        ~syn_ty=quantified(body.syn_ty),
        ~marks=[],
        ~co_ctx=body.co_ctx,
        ~probe_targets=body.probe_targets,
        m,
      );
    | Let(p, def, body) when Option.is_some(FunctionSugar.detect(p)) =>
      /* Syntactic sugar: `let f(x: Int, y): Ret = def` desugars to
         `let f = fun (x: Int, y) -> (def : Ret)`. Build the rewrite and
         delegate to the regular Let machinery by recursing; patch up
         the info map for pattern ids that vanish in the rewrite
         (the Ap wrapper and optional outer Asc). Same structural
         pattern as `ModuleExp` expansion above and `Typ.desugar_sig`. */
      let (f_name, fun_exp) = FunctionSugar.desugar(p, def);
      let rewritten = Let(f_name, fun_exp, body) |> rewrap;
      /* add_binder_infos gives the binder the definition's type, which a module
         that holds the let exports. */
      let (rewritten_info, rewritten_elab, m) =
        go(~ana, ~reads_binders=true, rewritten, m);
      let m =
        slice_sugared(p, ~f_name, ~def, m)
        |> FunctionSugar.add_binder_infos(_, ~user_pat=p, ~f_name)
        |> FunctionSugar.enclose(~user_pat=p);
      add(
        ~elab_term=rewritten_elab,
        ~slicer=rewritten_info.slicer,
        ~elab_syn_ty=rewritten_info.elab_syn_ty,
        ~syn_ty=rewritten_info.syn_ty,
        ~marks=rewritten_info.marks,
        ~co_ctx=rewritten_info.co_ctx,
        ~probe_targets=rewritten_info.probe_targets,
        m,
      );
    | Let(p, def, body) =>
      /* `let x : a -> a = …` quantifies the annotation over `a`, and
         `let f = fun (x : a) -> …` the definition. */
      let (p, own_tvars) =
        ImplicitQuantification.quantify_pat(~ctx, ~def, p);
      let go_def =
        go(
          ~own_tvars,
          ~scope=
            ImplicitQuantification.(annotate(ctx, written_type(p), def)),
        );
      let def_written = def;
      let p_syn = binder_info(~is_synswitch=true, ~ana=syn, p);
      /* Some(n) when the definition is function-shaped: n functions for
         the n variables the pattern binds. Only then can it be recursive. */
      let fn_vars =
        switch (Pat.get_num_of_vars(p), Exp.get_num_of_functions(def)) {
        | (Some(num_vars), Some(num_fns))
            when num_vars != 0 && num_vars == num_fns =>
          Some(num_vars)
        | _ => None
        };
      let fn_shaped = Option.is_some(fn_vars);
      let is_recursive = (ctx, syn: Typ.t) =>
        switch (fn_vars) {
        | None => false
        | Some(num_vars) =>
          let norm = MatchedTyp.head(ctx, syn);
          let arrow_like = t => Typ.is_arrow_like(MatchedTyp.head(ctx, t));
          switch (norm |> Typ.term_of) {
          | Prod(syns) when List.length(syns) == num_vars =>
            syns
            |> List.for_all(~f=entry => arrow_like(TupleEntry.value(entry)))
          /* As a tuple of as many: `(f, g) : ?` is `(f, g) : (?, ?)`. */
          | Unknown(_) => true
          | _ when arrow_like(norm) => num_vars == 1
          /* Only functions are recursive, whatever other types there are. */
          | _ => false
          };
        };
      /* Passes MULTIPLY with let nesting, since each re-analyzes the whole
         definition. A definition that is not function-shaped cannot be
         recursive, nor can one that the pattern's annotation or its own
         ascription gives a type that is not a function's: it gets one pass,
         in ctx. Any other may need three:

         1. the probe, with its binders at the pattern's type (? when
            unannotated), whose type is the one the binders get;
         2. one with the binders at that type;
         3. the final one, whose infos and elaboration are kept. It has the
            inputs of 2, unless 2 gave an unannotated binder another type than
            the probe did: then that binder's part of the definition is
            analyzed against the probe's type.

         Two facts keep the passes from multiplying, and both are exact:

         - Of 1 and 2, only the type is read. The type of a let depends on its
           definition only through the probe: that is the type the binders have
           in the body, and no rule takes a type from a co_ctx, an elaboration
           or an info inside the definition. So under ~only_type a recursive
           let needs no more than its probe, and passes 1 and 2 take one pass
           over each definition nested in this one.
         - The probe IS the final pass when what the ctx says about the binders
           is the same in both, as when they are annotated, or when the
           definition does not mention them. It only recorded another ctx,
           which reuse_probe repairs. This is exact whatever the binders
           shadow (but for the id of a tuple definition's expected type, which
           the final pass would build afresh). The co_ctx does not record
           every mention (it leaves out uses in the labels of patterns
           and types), so names_binders,
           which looks at the definition itself, must find none either.

         So the probe must run in full when it may be the final pass, and for
         its type alone when it may not. may_be_final guesses which. A wrong
         guess costs time only: reuse_probe is what decides. But a full probe
         that is then thrown away doubles the passes at every level of nesting,
         so whatever makes reuse_probe refuse must make may_be_final false.

         The probe starts from an empty info map, so that its map holds
         exactly the infos it added. */
      let names_binders =
        lazy({
          let bound = Pat.bound_vars(p);
          let is_bound = x => List.mem(bound, x, ~equal=String.equal);
          /* Most definitions do not have the names at all, which this one walk
             settles. It also finds what free_vars does not count, a module's
             name, which is written as a constructor. Any derivation counts,
             whatever names it quotes. */
          let has_name = ref(false);
          let has_other_use = ref(false);
          let f_exp = (continue, e: Exp.t) => {
            switch (e.term) {
            | Var(x) when is_bound(x) => has_name := true
            | Constructor(x, _) when is_bound(x) => has_other_use := true
            | DrvQuote(_) => has_other_use := true
            /* Every other form has a name in an expression inside, whatever
               forms there are. */
            | _ => ()
            };
            has_other_use^ ? e : continue(e);
          };
          let f_any = (continue, any: Any.t) => {
            switch (any) {
            | Drv(_) => has_other_use := true
            | Exp(_)
            | Pat(_)
            | TPat(_)
            | Typ(_)
            | Rul(_)
            | Mod(_)
            | Sig(_)
            | Hyp(_)
            | MPat(_)
            | Label(_)
            | Any(_) => ()
            };
            continue(any);
          };
          ignore(Exp.map_term(~f_exp, ~f_any, def));
          has_other_use^
          || has_name^
          && List.exists(Exp.free_vars(def), ~f=is_bound);
        });
      let may_be_final =
        lazy(
          !Typ.has_unknown(p_syn.ty)
          && is_recursive(ctx, p_syn.ty)
          || !Lazy.force(names_binders)
        );
      let probe =
        lazy(
          go_def(
            ~ctx=p_syn.ctx,
            ~ana=p_syn.ty,
            ~only_type=only_type || !Lazy.force(may_be_final),
            def,
            Map.empty,
          )
        );
      let is_rec =
        fn_shaped
        && {
          let rec_check_ty =
            if (Typ.is_syn_switch(Typ.weak_head_normalize(ctx, p_syn.ty))) {
              switch (Exp.strip_wrappers(def).term) {
              /* The type the probe would find, as the Asc rule gives it. */
              | Asc(_, ty) =>
                let (_, ty, _) =
                  utyp_to_ty_and_info_map(
                    ~only_type=true,
                    ~ctx=p_syn.ctx,
                    ~ancestors=ancestors_inclusive,
                    ty,
                    Map.empty,
                  );
                ty;
              /* The probe is right for every form, and only costs time. */
              | _ =>
                let (def_probe, _, _) = Lazy.force(probe);
                def_probe.elab_syn_ty;
              };
            } else {
              p_syn.ty;
            };
          is_recursive(ctx, rec_check_ty);
        };
      /* The probe's analysis as if run in ONTO, the ctx of the final pass:
         every ctx it recorded has its tail p_syn.ctx swapped for ONTO,
         in time proportional to the definition's size. None if the
         final pass could differ, or an info cannot be repaired that way. */
      let reuse_probe = (onto: Ctx.t): option((Info.exp, Exp.t, Map.t)) => {
        open OptUtil.Syntax;
        let* (def_info, def_elab, m_def) =
          fn_shaped && Lazy.force(may_be_final)
            ? Some(Lazy.force(probe)) : None;
        /* Both ctxs are entries consed onto ctx's, so this stops there. */
        let rec same = (es: list(Ctx.entry), es': list(Ctx.entry)) =>
          phys_equal(es, es')
          || (
            switch (es, es') {
            | ([e, ...es], [e', ...es']) =>
              Poly.equal(e, e') && same(es, es')
            | ([], _)
            | (_, []) => false
            }
          );
        let same_binders = lazy(same(onto.entries, p_syn.ctx.entries));
        let mentions_binders =
          CoCtx.has_any(def_info.co_ctx, Pat.bound_vars(p))
          || Lazy.force(names_binders);
        let* () =
          !mentions_binders || Lazy.force(same_binders) ? Some() : None;
        let retail = Ctx.retail(~from=p_syn.ctx, ~onto);
        let* m =
          Id.Map.fold(
            m_def,
            ~init=Some(m),
            ~f=(~key as id, ~data as info, m) => {
              let* m = m;
              let+ info = Info.map_ctx(retail, info);
              Id.Map.set(m, ~key=id, ~data=info);
            },
          );
        let+ def_info = Info.map_exp_ctx(retail, def_info);
        (def_info, def_elab, m);
      };
      let (def, def_elab, p_ana_ctx, m, ty_p_ana, expects_first_typing) =
        if (!is_rec) {
          /* The probe only if is_rec has run it: where an annotation, or an
             ascription of the definition, says that the let is not recursive,
             one pass in ctx is all it takes. */
          let probed = Lazy.is_val(probe) ? reuse_probe(ctx) : None;
          let (def, def_elab, m) =
            switch (probed) {
            | Some(reused) => reused
            | None => go_def(~ana=p_syn.ty, def, m)
            };
          let ty_p_ana = def.elab_syn_ty;
          let p_ana' = binder_info(~ana=ty_p_ana, p);
          (def, def_elab, p_ana'.ctx, m, ty_p_ana, false);
        } else {
          let (def_base, def_base_elab, _) = Lazy.force(probe);
          let ty_p_ana = def_base.elab_syn_ty;
          /* Analyze pattern to incorporate def type into ctx */
          let p_ana' = binder_info(~ana=ty_p_ana, p);
          let def_ctx = p_ana'.ctx;
          switch (
            only_type
              ? Some((def_base, def_base_elab, m)) : reuse_probe(def_ctx)
          ) {
          | Some((def, def_elab, m)) =>
            /* Where the probe is reused, pass 2 would give its type, so
               ana_ty_fn would pick p_syn.ty, and pass 3 would repeat it. */
            (def, def_elab, def_ctx, m, ty_p_ana, false)
          | None =>
            let (def_base2, _, _) =
              go_def(~ctx=def_ctx, ~ana=p_syn.ty, ~only_type=true, def, m);
            let ana_ty_fn = ((ty_fn1, ty_fn2), ty_p) => {
              Typ.is_syn_switch(ty_p)
              && !Typ.equal_up_to_aliases(ctx, ty_fn1, ty_fn2)
                ? ty_fn1 : ty_p;
            };
            let ana =
              switch (
                (
                  def_base.elab_syn_ty |> Typ.term_of,
                  def_base2.elab_syn_ty |> Typ.term_of,
                ),
                p_syn.ty |> Typ.term_of,
              ) {
              /* Entry by entry, where each has as many */
              | ((Prod(ty_fns1), Prod(ty_fns2)), Prod(ty_ps))
                  when
                    List.length(ty_fns1) == List.length(ty_ps)
                    && List.length(ty_fns2) == List.length(ty_ps) =>
                let tys =
                  List.map2_exn(
                    List.zip_exn(ty_fns1, ty_fns2),
                    ty_ps,
                    ~f=((fn1, fn2), ty_p) =>
                    TupleEntry.map(
                      ty_p =>
                        ana_ty_fn(
                          (TupleEntry.value(fn1), TupleEntry.value(fn2)),
                          ty_p,
                        ),
                      ty_p,
                    )
                  );
                Typ.descendant(p_syn.ty, Prod(tys));
              | ((_, _), _) =>
                ana_ty_fn(
                  (def_base.elab_syn_ty, def_base2.elab_syn_ty),
                  p_syn.ty,
                )
              };
            let (def, def_elab, m) = go_def(~ctx=def_ctx, ~ana, def, m);
            let expects_first_typing = !Typ.equal(ana, p_syn.ty);
            (def, def_elab, def_ctx, m, ty_p_ana, expects_first_typing);
          };
        };
      /* M.T is meaningful inside this binding only. Expand the local
         alias in both result types before returning to the outer scope. */
      let (p_ana_ctx, leaving, slice_members) =
        switch (Pat.only_binding(p)) {
        | None => (p_ana_ctx, Fn.id, Fn.id)
        | Some({ name, id }) =>
          switch (
            ModuleHelpers.definition_type_exports(
              ctx,
              ~ana=p_syn.ty,
              def_written,
            )
          ) {
          | None => (p_ana_ctx, Fn.id, Fn.id)
          | Some(exports_ty) =>
            let local = TyVar.of_written(name);
            let inner = Typ.extend_alias(p_ana_ctx, local, id, exports_ty);
            (
              inner,
              Typ.normalize(~expand=TyVar.equal(local), inner),
              slice_type_members(
                ctx,
                ~ana=p_syn.ty,
                ~local,
                ~def=def_written,
                p,
              ),
            );
          }
        };
      let (body, body_elab, m) = go(~ctx=p_ana_ctx, ~ana, body, m);
      /* add co_ctx to pattern */
      let (p_ana, p_elab, m) =
        go_pat(
          ~is_synswitch=false,
          ~is_of_value=true,
          ~co_ctx=body.co_ctx,
          ~ana=ty_p_ana,
          p,
          m,
        );
      let m = slice_members(m);
      let m = slice_placed_entries(ctx, p, def.user_term, m);
      let syn_ty_let = leaving(body.elab_syn_ty);
      let p_constraint = Info.pat_constraint(p_ana);
      let marks_let =
        if (Coverage.Constraint.is_irrefutable(p_constraint)) {
          [];
        } else {
          let Coverage.CheckMatrix.{ exhaustiveness, _ } =
            check_coverage(~ctx, Typ.normalize(ctx, p_ana.ty), [p_ana]);
          switch (exhaustiveness) {
          | Exhaustive => []
          | Inexhaustive(unseen_pattern) => [
              Mark.InexhaustiveMatch(syn_ty_let, [], unseen_pattern),
            ]
          };
        };
      let pat_typ_refs = ModuleHelpers.collect_pat_type_refs(ctx, p);
      let requires_fixf =
        is_rec
        && CoCtx.has_any(
             CoCtx.union([
               def.co_ctx,
               CoCtx.mk(ctx, p_ana.ctx, body.co_ctx),
               pat_typ_refs,
             ]),
             Pat.bound_vars(p),
           );
      let (p_elab, value, value_ty, m) =
        if (!requires_fixf) {
          let (def_elab, m) =
            in_program(Exp.add_name(Pat.is_var(p)), def_elab, m);
          /* A signature must check a value of another type, including ?.
             When the definition already has that type, casting it again
             would add a result cast at every call of an exported function. */
          let p_elab =
            switch (p_elab.term) {
            | Asc(inner, ty)
                when
                  (
                    MPat.names_module(inner)
                    || ImplicitQuantification.has_implicit_id(
                         IdTagged.ids(p_elab),
                       )
                  )
                  && !Typ.has_unknown(ty)
                  && Typ.fast_equal(ty, embedded_typ(ctx, def.elab_syn_ty)) => inner
            /* Only an outer signature ascription can be elided here. */
            | _ => p_elab
            };
          (p_elab, def_elab, def.elab_syn_ty, m);
        } else {
          let whole = binder_typ(ctx, m, ty_p_ana, p_elab);
          let fixf = {
            let def_elab =
              def_elab
              |> Exp.add_name(Option.map(~f=s => s ++ "+", Pat.is_var(p)));
            /* Give the fixpoint the function's surface id (which IS in
             * info_map, so it gets a cache entry), and give the inner Fun a
             * derived id (which isn't in info_map, but that's fine — the
             * FixF's cache entry subsumes it). This makes the function->closure
             * evaluation itself a reusable computation: on a second run with
             * an unrelated edit, reuse_check at the FixF id short-circuits
             * before the FixF unwrap, so no fresh substitution ids are
             * introduced into the cached closure value. */
            let fun_id = Exp.rep_id(def_elab);
            let def_elab =
              IdTagged.fresh_deterministic(fun_id, def_elab.term);
            let fixf =
              fixpoint(ctx, ~whole, p_elab, def_elab, def.elab_syn_ty, None);
            IdTagged.mk_internal([fun_id], fixf);
          };
          /* The fixpoint binds the names that the function uses recursively. A
             probe at this id samples where they are not bound yet. So they go
             from the names of the expression itself too. */
          let without_bound = CoCtx.mk(ctx, p_ana.ctx);
          let fun_id = Exp.rep_id(def_elab);
          let m =
            switch (Map.lookup_exp(fun_id, m)) {
            | Some({ program, _ } as info) =>
              let program = {
                ...program,
                co_ctx: without_bound(program.co_ctx),
              };
              put_exp(
                fun_id,
                {
                  ...info,
                  co_ctx: without_bound(info.co_ctx),
                  program,
                },
                m,
              );
            /* A cast that statics put around the function */
            | None => m
            };
          /* The fixpoint has the pattern in it too. */
          let m =
            record_program(
              ~probe_targets=p_ana.probe_targets,
              Exp.value_path(fixf),
              m,
            );
          (p_elab, fixf, whole, m);
        };
      let (value, m) =
        cast_for_let_labels(ctx, p_elab, p_ana.ty, value, value_ty, m);
      add(
        ~elab_term=Let(p_elab, value, body_elab) |> rewrap,
        ~slicer=
          slice_let(
            ~expects_first_typing,
            ctx,
            me,
            p,
            p_ana,
            def,
            Exp.rep_id(body.user_term),
          ),
        ~elab_syn_ty=syn_ty_let,
        ~syn_ty=leaving(body.syn_ty),
        ~marks=marks_let,
        /* A fixpoint binds the pattern in its definition too, so the names
           the definition uses recursively are not free in the let. */
        ~co_ctx=
          CoCtx.union([
            requires_fixf ? CoCtx.mk(ctx, p_ana.ctx, def.co_ctx) : def.co_ctx,
            CoCtx.mk(ctx, p_ana.ctx, body.co_ctx),
            pat_typ_refs,
          ]),
        ~probe_targets=
          SubexpProbeTargets.union_all([
            p_ana.probe_targets,
            def.probe_targets,
            body.probe_targets,
          ]),
        m,
      );
    | Theorem(name, e1, e2) =>
      let (e1', e1_elab, m) = go(~ctx, ~ana=Atom(Bool) |> Typ.temp, e1, m);
      let (name_co_ctx, name_elab, m) =
        hyp_to_info_map(
          ~only_type,
          ~probe_ids,
          ~ctx,
          ~ancestors=ancestors_inclusive,
          name,
          m,
        );
      let body_ctx =
        switch (Hyp.name(name)) {
        | Some(x) =>
          Ctx.extend_theorem(
            ctx,
            {
              name: x,
              id: Hyp.rep_id(name),
              prop: e1_elab,
            },
          )
        | None => ctx
        };
      let (e2, e2_elab, m) = go(~ctx=body_ctx, ~ana, e2, m);
      add(
        ~elab_term=Theorem(name_elab, e1_elab, e2_elab) |> rewrap,
        ~slicer=Slicer.pass(me, Exp.rep_id(e2.user_term)),
        ~elab_syn_ty=e2.elab_syn_ty,
        ~marks=[],
        ~co_ctx=CoCtx.union([name_co_ctx, e1'.co_ctx, e2.co_ctx]),
        ~probe_targets=
          SubexpProbeTargets.union_all([e1'.probe_targets, e2.probe_targets]),
        m,
      );
    | FixF(p, e, env) =>
      let (p', p_elab, m_pat) =
        go_pat(~is_synswitch=false, ~co_ctx=CoCtx.empty, ~ana, p, m);
      /* The body is checked against ana refined by the outermost types written
         on the binder: a label marked on the binder does not change it. Where a
         written type conflicts with ana, it is marked there, and the body
         need not be marked again for it. */
      let body_ana = refined_by_binder(ctx, m_pat, ana, p_elab);
      let (e', e_elab, m) = go(~ctx=p'.ctx, ~ana=body_ana, e, m);
      let (p'', p_elab, m) =
        go_pat(~is_synswitch=false, ~co_ctx=e'.co_ctx, ~ana, p, m);
      let pat_typ_refs = ModuleHelpers.collect_pat_type_refs(ctx, p);
      let fixf =
        fixpoint(ctx, ~whole=body_ana, p_elab, e_elab, e'.elab_syn_ty, env);
      add(
        ~elab_term=fixf |> rewrap,
        ~slicer=
          slice_fix(ctx, me, ~ana, p, ~own_ty=p'.syn_ty, Exp.rep_id(e)),
        ~elab_syn_ty=body_ana,
        ~syn_ty=p'.syn_ty,
        ~mark_mismatch=false,
        ~marks=[],
        ~co_ctx=
          CoCtx.union([CoCtx.mk(ctx, p''.ctx, e'.co_ctx), pat_typ_refs]),
        ~probe_targets=
          SubexpProbeTargets.union_all([p''.probe_targets, e'.probe_targets]),
        m,
      );
    | If(e0, e1, e2) =>
      let branch_ids = List.map(~f=Exp.rep_id, [e1, e2]);
      let (cond, cond_elab, m) = go(~ana=Atom(Bool) |> Typ.temp, e0, m);
      let (cons, cons_elab, m) = go(~ana, e1, m);
      let (alt, alt_elab, m) = go(~ana, e2, m);
      let m =
        Typ.is_syn_switch(ana)
          ? set_sibling_tys(
              ctx,
              m,
              List.map2_exn([e1, e2], [cons, alt], ~f=(term, e: Info.exp) =>
                (term, e.syn_ty, ty => ty)
              ),
            )
          : m;
      let (syn_if, cms_if) =
        ConstructorStaticsHelpers.syn_marks_match(
          ctx,
          [cons.elab_syn_ty, alt.elab_syn_ty],
          branch_ids,
        );
      let ascribe_branch = ascribe_branch(ctx, ~marks=cms_if, ~met=syn_if);
      add(
        ~elab_term=
          If(
            cond_elab,
            ascribe_branch(cons_elab, cons.elab_syn_ty),
            ascribe_branch(alt_elab, alt.elab_syn_ty),
          )
          |> rewrap,
        ~elab_syn_ty=syn_if,
        ~slicer=
          slice_join(
            me,
            ~whole=syn_if,
            List.zip_exn(branch_ids, [cons.elab_syn_ty, alt.elab_syn_ty]),
          ),
        ~syn_ty=
          meet_syn_types(ctx, ~settled=syn_if, [cons.syn_ty, alt.syn_ty]),
        ~marks=cms_if,
        ~co_ctx=CoCtx.union([cond.co_ctx, cons.co_ctx, alt.co_ctx]),
        ~probe_targets=
          SubexpProbeTargets.union_all([
            cond.probe_targets,
            cons.probe_targets,
            alt.probe_targets,
          ]),
        m,
      );
    | Match(scrut, rules) =>
      let (scrut, scrut_elab, m) = go(~ana=syn, scrut, m);
      let (ps, es) = List.unzip(rules);
      let branch_ids = List.map(~f=Exp.rep_id, es);
      let ps' = List.map(~f=binder_info(~ana=scrut.elab_syn_ty), ps);

      let p_ctxs = List.map(~f=Info.pat_ctx, ps');
      let (m, es_and_elabs) =
        List.fold_map(
          List.zip_exn(es, p_ctxs),
          ~init=m,
          ~f=(m, (e, ctx)) => {
            let (e, elab, m) = go(~ctx, ~ana, e, m);
            (m, (e, elab));
          },
        );
      let (es, es_elabs) = List.unzip(es_and_elabs);
      let m =
        Typ.is_syn_switch(ana)
          ? set_sibling_tys(
              ctx,
              m,
              List.map(es, ~f=(e: Info.exp) =>
                (e.user_term, e.syn_ty, ty => ty)
              ),
            )
          : m;

      let e_syn_tys = List.map(~f=(e: Info.exp) => e.elab_syn_ty, es);
      let e_co_ctxs = List.map(~f=Info.exp_co_ctx, es);
      let (syn_ty_match, marks_match) =
        ConstructorStaticsHelpers.syn_marks_match(ctx, e_syn_tys, branch_ids);
      let (m, infos_and_elabs) =
        List.fold_map(
          List.zip_exn(ps, e_co_ctxs),
          ~init=m,
          ~f=(m, (p, co_ctx)) => {
            let (info, p_elab, m) =
              go_pat(
                ~is_synswitch=false,
                ~is_of_value=true,
                ~co_ctx,
                ~ana=scrut.elab_syn_ty,
                p,
                m,
              );
            (m, (info, p_elab));
          },
        );
      let (p_infos, ps_elabs) = List.unzip(infos_and_elabs);

      let normalized_scrut_ty = Typ.normalize(ctx, scrut.elab_syn_ty);
      let Coverage.CheckMatrix.{ exhaustiveness, redundant_rows } =
        check_coverage(~ctx, normalized_scrut_ty, p_infos);

      let marks_match' =
        switch (exhaustiveness) {
        | Exhaustive => marks_match
        | Inexhaustive(unseen_pattern) => [
            Mark.InexhaustiveMatch(syn_ty_match, marks_match, unseen_pattern),
          ]
        };
      let add_pattern_redundancy =
          (ps: list(Pat.t), redundant_rows: list(int), m: Map.t): Map.t =>
        List.fold_left(
          ~f=
            (m, row) => {
              let p = List.nth_exn(ps, row);
              switch (Id.Map.find_exn(m, IdTagged.rep_id(p))) {
              | Info.InfoPat(info) =>
                let info =
                  prepend_pat_mark(info, Mark.Redundant, ~warnings=[], ());
                add_info(Pat.info_ids(p), InfoPat(info), m);
              | _ => failwith("Invalid sort for pattern.")
              };
            },
          ~init=m,
          redundant_rows,
        );
      let m = add_pattern_redundancy(ps, redundant_rows, m);
      let co_ctx =
        CoCtx.union([
          scrut.co_ctx,
          ...List.map2_exn(p_ctxs, e_co_ctxs, ~f=CoCtx.mk(ctx)),
        ]);
      let probe_targets =
        SubexpProbeTargets.union_all(
          [scrut.probe_targets]
          @ List.map(~f=Info.pat_probe_targets, ps')
          @ List.map(~f=Info.exp_probe_targets, es),
        );
      let es_elabs =
        List.map2_exn(
          es_elabs,
          e_syn_tys,
          ~f=ascribe_branch(ctx, ~marks=marks_match, ~met=syn_ty_match),
        );
      let elab_term =
        Match(scrut_elab, List.zip_exn(ps_elabs, es_elabs)) |> rewrap;
      add(
        ~elab_term,
        ~elab_syn_ty=syn_ty_match,
        ~slicer=
          slice_match(
            me,
            ~whole=syn_ty_match,
            ~scrut,
            List.zip_exn(branch_ids, e_syn_tys),
            ps,
          ),
        ~syn_ty=
          meet_syn_types(
            ctx,
            ~settled=syn_ty_match,
            List.map(~f=(e: Info.exp) => e.syn_ty, es),
          ),
        ~marks=marks_match',
        ~co_ctx,
        ~probe_targets,
        m,
      );
    | TyAlias(typat, utyp, body) =>
      switch (TypeDecl.resolve(ctx, typat, utyp)) {
      /* A base type's name is not an alias's: it is marked, and binds
         nothing. */
      | Some(decl) when !Ctx.is_base_typ(decl.written) =>
        let m =
          type_decl_to_info_map(
            ~only_type,
            ~ctx,
            ~ancestors=ancestors_inclusive,
            typat,
            decl,
            m,
          );
        let ty_def = decl.typ;
        let ctx_body =
          TypeDecl.bind_constructors(TypeDecl.bind(ctx, decl), decl);
        let (
          {
            co_ctx,
            probe_targets,
            elab_syn_ty: ty_body,
            syn_ty: syn_ty_body,
            _,
          }: Info.exp,
          body_elab,
          m,
        ) =
          go(~ctx=ctx_body, ~ana, body, m);
        /* Make sure types don't escape their scope */
        let ty_escape = Typ.subst(ty_def, decl.binder, ty_body);
        let typ_refs =
          ModuleHelpers.collect_module_refs_in_typ(
            ctx,
            Typ.rep_id(utyp),
            utyp,
          );
        add(
          ~elab_term=body_elab,
          ~slicer=
            slice_alias(
              me,
              ctx_body,
              TPat.to_written(typat),
              decl,
              Exp.rep_id(body),
            ),
          ~elab_syn_ty=ty_escape,
          ~syn_ty=Typ.subst(ty_def, decl.binder, syn_ty_body),
          ~marks=[],
          ~co_ctx=CoCtx.union([co_ctx, typ_refs]),
          ~probe_targets,
          m,
        );
      | Some(_)
      | None =>
        let m =
          utpat_to_info_map(
            ~at_alias_head=true,
            ~only_type,
            ~ctx,
            ~ancestors=ancestors_inclusive,
            typat,
            m,
          )
          |> snd;
        let (
          {
            co_ctx,
            probe_targets,
            elab_syn_ty: ty_body,
            syn_ty: syn_ty_body,
            _,
          }: Info.exp,
          body_elab,
          m,
        ) =
          go(~ctx, ~ana, body, m);
        let m =
          utyp_to_info_map(
            ~only_type,
            ~ctx,
            ~ancestors=ancestors_inclusive,
            ~expects=TypExpectation.AnyKindExpected,
            utyp,
            m,
          )
          |> snd;
        let typ_refs =
          ModuleHelpers.collect_module_refs_in_typ(
            ctx,
            Typ.rep_id(utyp),
            utyp,
          );
        add(
          ~elab_term=body_elab,
          ~elab_syn_ty=ty_body,
          ~slicer=Slicer.pass(me, Exp.rep_id(body)),
          ~syn_ty=syn_ty_body,
          ~marks=[],
          ~co_ctx=CoCtx.union([co_ctx, typ_refs]),
          ~probe_targets,
          m,
        );
      }
    | Use(typ, body) =>
      let (typ, m) =
        utyp_to_info_map(
          ~only_type,
          ~ctx,
          ~ancestors=ancestors_inclusive,
          typ,
          m,
        );
      let use_mode: option(Operators.mode) =
        switch (typ.user_term |> Typ.weak_head_normalize(ctx) |> Typ.term_of) {
        | Atom(Nat) => Some(Nat)
        | Atom(Int) => Some(Int)
        | Atom(Float) => Some(Float)
        | Atom(SInt) => Some(SInt)
        | _ => None
        };
      let ctx' =
        switch (use_mode) {
        | Some(mode) => Ctx.set_use_mode(ctx, Some(mode))
        | None => ctx
        };
      let (body, body_elab, m) = go(~ctx=ctx', ~ana, body, m);
      switch (use_mode) {
      | Some(_) =>
        add(
          ~elab_term=body_elab,
          ~slicer=Slicer.pass(me, Exp.rep_id(body.user_term)),
          ~elab_syn_ty=body.elab_syn_ty,
          ~syn_ty=body.syn_ty,
          ~marks=[],
          ~co_ctx=body.co_ctx,
          ~probe_targets=body.probe_targets,
          m,
        )
      | None
          when Typ.fast_equal(Unknown(Internal) |> Typ.temp, typ.user_term) =>
        add(
          ~elab_term=body_elab,
          ~slicer=Slicer.pass(me, Exp.rep_id(body.user_term)),
          ~elab_syn_ty=body.elab_syn_ty,
          ~syn_ty=body.syn_ty,
          ~marks=[],
          ~co_ctx=body.co_ctx,
          ~probe_targets=body.probe_targets,
          m,
        )
      | None =>
        add(
          ~elab_term=body_elab,
          ~slicer=Slicer.pass(me, Exp.rep_id(body.user_term)),
          ~elab_syn_ty=body.elab_syn_ty,
          ~syn_ty=body.syn_ty,
          ~marks=[
            InvalidUseMode({
              bad_typ: typ.user_term,
              inner_typ: body.elab_syn_ty,
            }),
          ],
          ~co_ctx=body.co_ctx,
          ~probe_targets=body.probe_targets,
          m,
        )
      };
    | Module(items) =>
      /* Expand module to nested let/type + labeled tuple, then type-check expansion.
         The expansion preserves Mod item IDs on wrapper Let/TyAlias expressions.
         Pass ~ana to expand so it can add sig type annotations to patterns.
         Process expansion in syn mode: definition errors are caught via pattern
         annotations, and the Module's own add() checks the overall type against
         ana. A member too many, or whose own pattern gives it another type, has
         its error at its name. Using ~ana here would double-count type
         inconsistencies (once on the expansion's inner tuple, once on the
         Module expression).
         A signature's members are looked for through its name. */
      let signature = MatchedTyp.head(ctx, ana);
      let lowered =
        ModuleHelpers.lower(
          ~module_id=Exp.rep_id(uexp),
          ~ctx,
          ~ana=signature,
          items,
        );
      let (expanded_info, expanded_elab, m) = go(lowered.expanded, m);
      let m =
        ModuleHelpers.reclassify_expanded_module_items(items, m)
        |> ModuleHelpers.mark_members(lowered.too_many)
        |> slice_signature_lines(ctx, me, signature, lowered.expanded);
      /* The expansion synthesizes the tuple of exported names. Each
         name has its binding's type there. The pattern that bound it
         may have taken it out of a larger value, as in
         { let (a=a) = (a=(a=1)) }. */
      let actual_ty = expanded_info.elab_syn_ty;
      let (module_elab, path) =
        ModuleHelpers.module_elab(
          ~module_exp_id=Exp.rep_id(uexp),
          expanded_elab,
        );
      let add = (~mark_mismatch) =>
        add(
          ~elab_term=module_elab,
          ~slicer=
            slice_module(
              ctx,
              me,
              ~signature,
              ~actual=actual_ty,
              ~written=
                List.map(
                  ModuleHelpers.value_exports(items),
                  ~f=(x: ModuleHelpers.value_export) =>
                  x.name
                ),
              ~placed=
                List.map(
                  lowered.value_exports, ~f=(x: ModuleHelpers.value_export) =>
                  x.name
                ),
              Exp.rep_id(lowered.expanded),
            ),
          ~elab_syn_ty=actual_ty,
          ~marks=[],
          ~mark_mismatch,
          ~co_ctx=expanded_info.co_ctx,
          ~probe_targets=expanded_info.probe_targets,
        );
      /* With every member there, the errors at its members say all. */
      let { none_missing, too_many, value_exports, _ }: ModuleHelpers.lowered = lowered;
      let (info, _, _) as checked =
        add(~mark_mismatch=!none_missing || List.is_empty(too_many), m);
      /* Marks only, so not for a caller that reads the type alone. */
      let of_other_types =
        only_type || List.is_empty(info.marks) && List.is_empty(too_many)
          ? []
          : ModuleHelpers.of_other_types(
              ctx,
              ~ana=signature,
              ~actual=actual_ty,
              value_exports,
            );
      let (info, elab, m) =
        List.is_empty(of_other_types)
          ? checked
          : add(
              ~mark_mismatch=!none_missing,
              ModuleHelpers.mark_members(of_other_types, m),
            );
      /* The module's Info is made here, after the change to what is inside it,
         so this cannot go through in_program. The tuple that closes the module
         has the module's id (module_elab): it reads the members. And a probe
         on the module samples there, with what the module reads from around
         it: both count for the items too, which the tuple is inside of. */
      /* record_program collects distinct keys. The closing tuple
         needs just the export names, with no synthetic use sites. */
      let members =
        List.rev_map(
          value_exports, ~f=({ name, _ }: ModuleHelpers.value_export) =>
          (name, [])
        );
      let m =
        m
        |> record_program(
             ~co_ctx=expanded_info.co_ctx,
             ~probe_targets=info.probe_targets,
             path,
           )
        |> record_program(~co_ctx=members, [List.last_exn(path)]);
      (info, elab, m);
    | ModuleExp(mp, def, body) =>
      /* Expand module M = def in body → let M = def in body.
         Process the MPat for cursor info, then expand to Let and type-check. */
      let (_, _, m) =
        any_to_info_map(
          ~only_type,
          ~ctx,
          ~ancestors=ancestors_inclusive,
          ~probe_ids,
          MPat(mp),
          m,
        );
      let pat = MPat.to_pat(mp);
      let expanded =
        IdTagged.fast_copy(
          Exp.rep_id(uexp),
          Exp.fresh(Let(pat, def, body)),
        );
      let (expanded_info, expanded_elab, m) =
        uexp_to_info_map_core(
          ~ctx,
          ~ana,
          ~is_in_filter,
          ~only_type,
          ~ancestors=ancestors_inclusive,
          ~probe_ids,
          ~scope,
          expanded,
          m,
        );
      /* The expanded let can already have casts. The binding's id
         belongs to the let inside them, as in the program itself. */
      let path = Exp.value_path(expanded_elab);
      add(
        ~elab_term=List.last_exn(path),
        ~casts=_ => List.drop_last_exn(path),
        ~slicer=expanded_info.slicer,
        ~elab_syn_ty=expanded_info.elab_syn_ty,
        ~syn_ty=expanded_info.syn_ty,
        ~marks=expanded_info.marks,
        ~mark_mismatch=false,
        ~co_ctx=expanded_info.co_ctx,
        ~probe_targets=expanded_info.probe_targets,
        m,
      );
    };
  };

  /* An expression whose type is not known, cast to ana, which then is the type
     its elaboration synthesizes. The `_` of a partial application stays bare:
     it takes a value that has been cast. Elsewhere a stray `_` has already
     become a hole in [elab] and needs the same cast as `?`.
     The caller skips this check when ana is unknown and asks for no labels.
     Otherwise check the result first because only an unknown result needs
     a cast and [only_if] may walk all of ana. */
  let cast_unknown = (~only_if=() => true, (info: Info.exp, elab, m)) =>
    if (Typ.is_unknown(MatchedTyp.head(ctx, info.elab_syn_ty))
        && !Exp.is_deferral(elab)
        && only_if()) {
      let ty = Typ.synswitch_to_internal(ana);
      let (elab, m) =
        in_program(ascribe(ctx, Some(ty), _, info.elab_syn_ty), elab, m);
      let info = {
        ...info,
        elab_syn_ty: ty,
        elab_term: elab,
        slicer:
          slice_cast_unknown(
            ctx,
            Exp.rep_id(uexp),
            ~ana,
            info.elab_syn_ty,
            info.slicer,
          ),
      };
      (info, elab, Map.replace_exp(Exp.rep_id(uexp), info, m));
    } else {
      (info, elab, m);
    };

  // This is for lifting single values into a singleton labeled tuple when the label is not present

  switch (LabeledTupleStaticsHelpers.sole_labeled_field(ctx, ana)) {
  /* A literal with labels of its own is not lifted, nor a module that is
     written out: ana goes down to it, and any other branch is lifted by
     itself. */
  | Some(_) when LabeledTupleStaticsHelpers.gives_labeled_literal(uexp) =>
    let missing =
      LabeledTupleStaticsHelpers.(
        labeled_literal(uexp)
        |> Option.bind(~f=entries =>
             labels_missing_around(ctx, ana, entries)
             |> Option.map(~f=missing => (entries, missing))
           )
      );
    switch (missing) {
    | Some((entries, ([l, ...inner_labels], inner_ty))) =>
      refused_literal(entries, inner_ty, l, ~inner_labels, m)
    | Some((_, ([], _)))
    | None => default_case()
    };
  | Some((_, l1, ana_ty))
      when LabeledTupleStaticsHelpers.is_constructed_exp(ctx, uexp) =>
    lift_into_singleton(l1, ana_ty, m)
  | Some((ana_entry, l1, ana_ty)) =>
    // We can flatten this by pulling it up on the case match but since OCaml is strict it'll be evaluated.

    /* Only the types of this pass are read: the expression's, and those of its
       branches. */
    let (e, _, m_types) = go(~ana=syn, ~only_type=true, uexp, Map.empty);

    switch (Typ.tuple_type(MatchedTyp.head(ctx, e.elab_syn_ty))) {
    | Entries([entry])
        when
          Typ.may_line_up(ana_entry, entry)
          || LabeledTupleStaticsHelpers.mislabels_sole_field(
               ctx,
               ~field=ana_ty,
               entry,
             ) =>
      default_case()
    /* Only the value tells whether it is the one-entry tuple or that entry's
       value, so a cast decides as the program runs
       (Ascriptions.is_value_of_field). */
    | MayBeTuple => cast_unknown(default_case())
    /* A branch whose type is not known may be the tuple, though another is
       known to be the entry's value: each is lifted by itself. */
    | Entries(_)
    | NoTuple when has_branch_of_unknown_type(ctx, m_types, uexp) =>
      default_case()
    | Entries(_)
    | NoTuple => lift_into_singleton(l1, ana_ty, m)
    };
  /* Avoid opening the type of a module's exports at every enclosing let. */
  | None when Typ.is_unknown(ana) => default_case()
  | None =>
    /* The value does not get the labels of ana as the program runs. If it does
       not have them, or has one where ana says that there is none, the cast
       shows what was asked for. */
    cast_unknown(
      ~only_if=() => LabeledTupleStaticsHelpers.asks_for_labels(ctx, ana),
      default_case(),
    )
  };
}
and upat_to_info_map =
    (
      ~only_type,
      ~is_synswitch,
      ~ctx,
      // the co-ctx of the pattern's scope
      ~co_ctx,
      ~ancestors: Info.ancestors,
      /* The variables the whole pattern binds more than once. Not given for a
         whole pattern, only for a part of one. */
      ~duplicate_bindings: option(list(Var.t))=?,
      ~ana: Typ.t=Unknown(Internal) |> Typ.temp,
      ~under_ascription: bool=false,
      /* Whether ana is only what the value matched is of, which the value took
         from the pattern itself where it could. */
      ~is_of_value: bool=false,
      /* Whether this pattern is the head of a constructor application
         pattern, i.e. the `C` of `C(p)`, possibly in parens. */
      ~is_ap_head: bool=false,
      /* Whether ana says more than is known of the value, by what is written
         beside this pattern. Only a variable takes the value for what ana says,
         so it casts it, whatever stands around it. */
      ~cast_variables: bool=false,
      /* Whether this pattern stands for the name of a signature's `let` and is
         none. No value is matched with it, so its annotation says nothing of
         it, and an application in it needs no constructor. Its parts are
         checked as those of any pattern. */
      ~not_a_name: bool=false,
      ~probe_ids: Id.Map.t(unit)=Id.Map.empty,
      ~warn_unused: bool=true,
      /* Whether a list's elements are analyzed again at what they all say of
         their type. False for an elaborated pattern (constraint_of_elab), which
         has the labels that gave: at each depth it would double the work. */
      ~refine_lists: bool=true,
      upat: Pat.t,
      m: Map.t,
    )
    : (Info.pat, Pat.t, Map.t) => {
  let ana = TypSource.stamp_below(ancestors, ana);
  let (term, rewrap) = Pat.unwrap(upat);
  let me = Pat.rep_id(upat);
  let ancestors_inclusive = [me] @ ancestors;
  let duplicate_bindings =
    switch (duplicate_bindings) {
    | Some(names) => names
    | None => Pat.get_duplicate_bindings(upat)
    };
  let add =
      (
        ~user_term: Pat.t=upat,
        ~elab_term: Pat.t=user_term,
        ~ctx=ctx,
        ~co_ctx=co_ctx,
        ~ana=ana,
        ~ancestors=ancestors_inclusive,
        /* The type this pattern's rule gives it, built from its
           children's settled types (their ty). */
        ~rule_ty: Typ.t,
        ~syn_ty=rule_ty,
        ~marks: list(Mark.t)=[],
        ~warnings: list(Warning.list_item)=[],
        ~probe_targets: SubexpProbeTargets.t=SubexpProbeTargets.empty,
        ~message: option(Message.t)=?,
        ~constraint_: Coverage.Constraint.t,
        ~label_inference: option(Info.label_inference(Info.pat))=None,
        ~inferred_label: option(LabeledTuple.label)=None,
        /* Whether a mismatch with ana is marked on this pattern, as for
           expressions. False where the rule's own marks already say why it
           does not fit; ty settles on ana either way. */
        ~mark_mismatch=true,
        /* How many entries a tuple is written with, for that mark. */
        ~written_size: option(int)=?,
        ~slicer: Slicer.t=Slicer.default(Pat.rep_id(user_term)),
        m: Id.Map.t(Info.t),
      )
      : (Info.pat, Pat.t, Map.t) => {
    /* A mismatch is marked here, beside any other marks, and goes no
       further up: ty settles on ana, and parents build from ty. */
    let (rule_ty, syn_ty) =
      TypSource.stamp_both(Pat.rep_id(user_term), rule_ty, syn_ty);
    let met = Typ.meet(ctx, ana, rule_ty);
    let mismatch =
      expectation_mismatch_mark(~written_size?, ~met, ana, rule_ty);
    let marks =
      switch (mismatch) {
      | None => marks
      | Some(_) when !mark_mismatch => marks
      | Some(m) => marks @ [m]
      };
    let message =
      Option.value_or_thunk(message, ~default=() =>
        !List.is_empty(marks)
          ? Message.Pat(Message.Default)
          : {
            let met =
              phys_equal(syn_ty, rule_ty) ? met : Typ.meet(ctx, ana, syn_ty);
            Message.Pat(
              Typ.is_syn_switch(ana)
                ? Message.Default
                : Message.Common(syn_ana_ok_common(~met, ana, syn_ty)),
            );
          }
      );
    let cls = Cls.Pat(Pat.cls_of_term(user_term.term));
    let ty = settled_typ(~met, ana, rule_ty);
    let warning_acc =
      warnings
      @ (
        switch (user_term.term) {
        | Var(name) when warn_unused => Warning.var_is_unused(co_ctx, name)
        | _ => []
        }
      );
    /* A pattern that does not fit what is expected matches as a hole,
       whether the mismatch is marked on it or what explains it is. */
    let ill_fitting = !List.is_empty(marks) || Option.is_some(mismatch);
    let constraint_': Coverage.Constraint.t =
      switch (constraint_, ill_fitting) {
      | (Coverage.Constraint.Hole(_), _) => constraint_
      | (_, true) => Hole(Some(constraint_))
      | (_, false) => constraint_
      };
    let self_id = Pat.rep_id(user_term);
    let probe_targets =
      SubexpProbeTargets.add_self(
        ~is_probed=Id.Map.mem(probe_ids, self_id),
        /* its own variables, which its elaboration shows */
        ~captures=() => [],
        self_id,
        probe_targets,
      );
    let info: Info.pat = {
      cls,
      syn_ty,
      marks,
      ana,
      ty,
      message,
      warnings: warning_acc,
      ctx,
      co_ctx,
      probe_targets,
      ancestors,
      user_term,
      elab_term,
      constraint_: constraint_',
      label_inference,
      inferred_label,
      slicer: slice_pattern_within(ctx, user_term, ~ana, syn_ty, slicer),
      ana_slicer: Slicer.Made,
    };
    (info, elab_term, add_info(Pat.info_ids(user_term), InfoPat(info), m));
  };
  let ancestors = (); // Deliberately shadowed so there's no risk of using it by mistake
  let _ = ancestors;
  let go =
      (
        ~only_type=only_type,
        ~is_synswitch=is_synswitch,
        ~ctx=ctx,
        ~co_ctx=co_ctx,
        ~duplicate_bindings=duplicate_bindings,
        ~ana=ana,
        ~under_ascription=false,
        ~is_of_value=is_of_value,
        ~is_ap_head=false,
        ~cast_variables=cast_variables,
        ~not_a_name=false,
        ~refine_lists=refine_lists,
        upat: Pat.t,
        m: Map.t,
      ) => {
    upat_to_info_map(
      ~only_type,
      ~is_synswitch,
      ~ctx,
      ~co_ctx,
      ~ancestors=ancestors_inclusive,
      ~duplicate_bindings,
      ~ana,
      ~under_ascription,
      ~is_of_value,
      ~is_ap_head,
      ~cast_variables,
      ~not_a_name,
      ~probe_ids,
      ~warn_unused,
      ~refine_lists,
      upat,
      m: Map.t,
    );
  };
  let unknown = Unknown(is_synswitch ? SynSwitch : Internal) |> Typ.temp;

  /* The constraint of a list's element or tail, given its pattern's info and
     elaboration at the type refined by its siblings. The elaboration has the
     labels of that type, but coverage is about the type that is `known`: a label
     that only a sibling says need not be the value's. */
  let constraint_of_elab =
      (~refined, ~known, ~ctx, info: Info.pat, elab): Coverage.Constraint.t =>
    switch (info.constraint_) {
    | Hole(_) => info.constraint_
    | _ when Typ.fast_equal(refined, known) => info.constraint_
    /* fits, and may ask for labels */
    | _ =>
      let (info, _, _) =
        go(
          ~only_type=true,
          ~ctx,
          ~ana=known,
          ~refine_lists=false,
          elab,
          Map.empty,
        );
      info.constraint_;
    };

  /* A pattern where a tuple of one label is expected is lifted into it, by
     the rule for a value ([lift_into_singleton] in [uexp_to_info_map]). The
     [inner_labels] go between [l] and the pattern, outermost first. The info of
     the entry comes with it. */
  let lift_into_singleton = (~inner_labels=[], l, entry_ty, m) => {
    let original =
      IdTagged.derived(~salt="singleton pattern", Pat.rep_id(upat), term);
    /* In a tuple of each inner label */
    let within = (~f, x) => List.fold_right(inner_labels, ~init=x, ~f);
    let singleton = p =>
      Tuple([
        TupleEntry.labeled(
          l,
          within(p, ~f=(l, p) =>
            Tuple([TupleEntry.labeled(l, p)]) |> Pat.fresh
          ),
        ),
      ])
      |> rewrap;
    let singleton_type = entry_ty => {
      let of_label = (l, ty) =>
        Prod([Typ.labeled_entry(l, ty)]) |> Typ.temp;
      of_label(l, within(entry_ty, ~f=of_label));
    };
    let (entry, entry_elab, m) =
      go(~ana=entry_ty, ~duplicate_bindings, original, m);
    /* The cursor is on the pattern as written, whose marks are those of the
       entry. They are recorded there, below, and not also on the entry. */
    let m =
      add_info(
        Pat.info_ids(original),
        InfoPat({
          ...entry,
          marks: [],
        }),
        m,
      );
    let lifted =
      add(
        ~user_term=singleton(original),
        ~elab_term=singleton(entry_elab),
        ~slicer=
          slice_lifted_pattern(
            ctx,
            me,
            ~original=Pat.rep_id(original),
            ~labels=[l, ...inner_labels],
            entry.syn_ty,
          ),
        ~ctx=entry.ctx,
        ~rule_ty=singleton_type(entry.ty),
        ~syn_ty=singleton_type(entry.syn_ty),
        ~marks=entry.marks,
        ~message=entry.message,
        ~probe_targets=entry.probe_targets,
        ~constraint_=
          Coverage.Constraint.(
            Tuple([within(entry.constraint_, ~f=(_, c) => Tuple([c]))])
          ),
        ~label_inference=
          Info.singleton_label_inferences(
            [l, ...inner_labels],
            ~within=entry.label_inference,
            ~entry=label_inference =>
            {
              ...entry,
              label_inference,
            }
          ),
        m,
      );
    (entry, lifted);
  };

  /* refused_literal for a tuple pattern with labels of its own. Such a rule may
     not match, as any other with an error. */
  let refused_pattern = (entries, inner_ty, l, ~inner_labels, m) => {
    let (entry, (info, elab, m)) =
      lift_into_singleton(~inner_labels, l, inner_ty, m);
    let expected_labels =
      LabeledTupleStaticsHelpers.expected_labels_of_ana(ctx, ana, entries);
    let (is_label_wrong, m) =
      List.fold(entries, ~init=(false, m), ~f=((is_wrong, m), entry) =>
        switch (entry) {
        | Grammar.Labeled(_, label, _) =>
          let marks =
            LabeledTupleStaticsHelpers.check_label(
              ~expected_labels,
              ~is_repeated=false,
              label,
            );
          (
            is_wrong || !List.is_empty(marks),
            set_marks_label(m, label, marks),
          );
        | Unlabeled(_) => (is_wrong, m)
        }
      );
    let info =
      is_label_wrong
        ? {
          ...info,
          constraint_: Coverage.Constraint.Hole(Some(info.constraint_)),
        }
        : prepend_pat_mark(
            info,
            ExpectationMismatch({
              ana,
              syn: entry.syn_ty,
              written_size: Some(List.length(entries)),
            }),
            (),
          );
    (info, elab, add_info(Pat.info_ids(upat), InfoPat(info), m));
  };

  let default_case = () =>
    switch (term) {
    | MultiHole(tms) =>
      let (_, _, m) =
        multi(
          ~only_type,
          ~ctx,
          ~ancestors=ancestors_inclusive,
          ~probe_ids,
          m,
          tms,
        );
      add(
        ~rule_ty=Unknown(Internal) |> Typ.temp,
        ~marks=[IsMulti],
        ~ctx,
        ~constraint_=Coverage.Constraint.Hole(None),
        m,
      );
    | Invalid(token) =>
      add(
        ~rule_ty=SynTy.unknown_internal(),
        ~marks=[BadToken(token)],
        ~ctx,
        ~constraint_=Coverage.Constraint.Hole(None),
        m,
      )
    | EmptyHole =>
      add(
        ~rule_ty=unknown,
        ~marks=[],
        ~ctx,
        ~constraint_=Coverage.Constraint.Hole(None),
        m,
      )
    | Atom(c) =>
      let c =
        Operators.replace_literal(
          c,
          MatchedTyp.atom(ctx, ana),
          ctx.use_mode,
        ); // Replace literal if necessary due to `use`
      switch (c) {
      | Ok(Nat(nat)) =>
        add(
          ~elab_term=Atom(Nat(nat)) |> rewrap,
          ~rule_ty=Atom(Nat) |> Typ.temp,
          ~marks=[],
          ~ctx,
          ~constraint_=Coverage.Constraint.BigInt(nat),
          m,
        )
      | Ok(Int(int)) =>
        add(
          ~elab_term=Atom(Int(int)) |> rewrap,
          ~rule_ty=Atom(Int) |> Typ.temp,
          ~marks=[],
          ~ctx,
          ~constraint_=Coverage.Constraint.BigInt(int),
          m,
        )
      | Ok(SInt(int)) =>
        add(
          ~elab_term=Atom(SInt(int)) |> rewrap,
          ~rule_ty=Atom(SInt) |> Typ.temp,
          ~marks=[],
          ~ctx,
          ~constraint_=Coverage.Constraint.SInt(int),
          m,
        )
      | Ok(Float(float)) =>
        add(
          ~elab_term=Atom(Float(float)) |> rewrap,
          ~rule_ty=Atom(Float) |> Typ.temp,
          ~marks=[],
          ~ctx,
          ~constraint_=Coverage.Constraint.Float(float),
          m,
        )
      | Ok(Bool(bool)) =>
        add(
          ~elab_term=Atom(Bool(bool)) |> rewrap,
          ~rule_ty=Atom(Bool) |> Typ.temp,
          ~marks=[],
          ~ctx,
          ~constraint_=
            bool ? Coverage.Constraint.true_ : Coverage.Constraint.false_,
          m,
        )
      | Ok(String(string)) =>
        add(
          ~elab_term=Atom(String(string)) |> rewrap,
          ~rule_ty=Atom(String) |> Typ.temp,
          ~marks=[],
          ~ctx,
          ~constraint_=Coverage.Constraint.String(string),
          m,
        )
      | Error(BadInt(str)) =>
        add(
          ~elab_term=Invalid(str) |> rewrap,
          ~rule_ty=Unknown(Internal) |> Typ.temp,
          ~marks=[BadToken(str)],
          ~ctx,
          ~constraint_=Coverage.Constraint.Hole(None),
          m,
        )
      };
    | ListLit(ps) =>
      let list_constraint =
          (cons: list(Coverage.Constraint.t)): Coverage.Constraint.t =>
        List.fold_right(
          ~f=(hd, tl) => Coverage.Constraint.cons(hd, tl),
          ~init=Coverage.Constraint.nil,
          cons,
        );
      let ids = List.map(~f=Pat.rep_id, ps);
      let mode = MatchedTyp.list_tolerant(ctx, ana);
      let analyze_at =
          (~only_type=only_type, ~cast_variables=cast_variables, mode) =>
        fold_patterns_with_modes(
          ~analyze=
            (~ctx, ~ana, p, m) =>
              go(~only_type, ~ctx, ~ana, ~cast_variables, p, m),
          ~ctx,
          ps,
          List.map(ps, ~f=_ => mode),
          m,
        );
      /* First pass: analyze each element with the initial mode, so sibling
         elements can contribute to the refined element type via meet. The
         constraints are its: a label that only a sibling says is not known to
         be the value's. */
      let (_, tys_first, _, _, _, _) as first =
        analyze_at(~only_type=true, mode);
      /* Second pass: re-analyze each element against the refined element
         type so that pattern-variable bindings in sibling positions (e.g.
         `x` in `[false, x]`) pick up the refined type in their context.
         See also: the `Let` case above, which performs a similar re-analysis
         after the def's type is known.
         The first pass is for the types alone, so it can stand in for this one
         only under only_type, if nothing was refined. Otherwise this one always
         runs: work up to the square of the depth of nested list patterns. */
      let refined_mode =
        refine_lists
          ? Typ.meet_all(~empty=unknown, ctx, tys_first)
            |> Option.value(~default=mode)
          : mode;
      let refines = !Typ.is_more_precise(ctx, mode, refined_mode);
      let (ctx', tys, cons, m, infos, ps_elabs) =
        if (refines) {
          analyze_at(~cast_variables=true, refined_mode);
        } else if (only_type) {
          first;
        } else {
          analyze_at(mode);
        };
      let constraints =
        !refines
          ? cons
          : List.map2_exn(infos, ps_elabs, ~f=(info, elab) =>
              constraint_of_elab(
                ~refined=refined_mode,
                ~known=mode,
                ~ctx,
                info,
                elab,
              )
            );
      let ctx = ctx';
      let probe_targets =
        SubexpProbeTargets.union_all(
          List.map(~f=Info.pat_probe_targets, infos),
        );
      let elem_meet = Typ.meet_all(~empty=unknown, ctx, tys);
      let slicer =
        slice_list_pattern(
          ctx,
          me,
          ~inner_ty=mode,
          ~whole=Option.value(elem_meet, ~default=unknown),
          List.zip_exn(
            ids,
            List.map(~f=(info: Info.pat) => info.syn_ty, infos),
          ),
        );
      let syn_ty =
        List(
          meet_syn_types(
            ctx,
            ~settled=Option.value(elem_meet, ~default=unknown),
            List.map(~f=(info: Info.pat) => info.syn_ty, infos),
          ),
        )
        |> Typ.temp;
      switch (elem_meet) {
      | None =>
        let syn_no_meet = SynTy.meet_of(List, Unknown(Internal) |> Typ.temp);
        add(
          ~elab_term=ListLit(ps_elabs) |> rewrap,
          ~slicer,
          ~rule_ty=syn_no_meet,
          ~syn_ty,
          ~marks=
            should_emit_nomeet_mark(ctx, ana, syn_no_meet)
              ? [NoMeet(List, Typ.add_source(ids, tys))] : [],
          ~ctx,
          ~probe_targets,
          ~constraint_=list_constraint(constraints),
          m,
        );
      | Some(ty) =>
        add(
          ~elab_term=ListLit(ps_elabs) |> rewrap,
          ~slicer,
          ~rule_ty=List(ty) |> Typ.temp,
          ~syn_ty,
          ~marks=[],
          ~ctx,
          ~probe_targets,
          ~constraint_=list_constraint(constraints),
          m,
        )
      };
    | Cons(hd, tl) =>
      let inner_ty = MatchedTyp.list_tolerant(ctx, ana);
      /* First pass: determine the head's synthesized type so we can refine
         the element type used to analyze both the head and tail in pass two. */
      let (hd_first, _, _) as first =
        go(~only_type=true, ~ctx, ~ana=inner_ty, hd, m);
      let refined =
        refine_lists
          ? Typ.meet(ctx, inner_ty, hd_first.ty)
            |> Option.value(~default=inner_ty)
          : inner_ty;
      let refines = !Typ.is_more_precise(ctx, inner_ty, refined);
      let refined_inner = refines ? refined : inner_ty;
      /* Second pass: re-analyze with the refined element type so that
         pattern-variable bindings (e.g. `x` in `0 :: x` giving `x : [Int]`)
         pick up the refined type in their context. Mirrors the re-analysis
         performed for `Let` patterns once the def's type is known. As in a
         list literal, the first pass can stand in for it only under only_type,
         and both head and tail take `inner_ty` itself if nothing was
         refined. */
      let cast_variables = cast_variables || refines;
      let (hd, hd_elab, m) =
        only_type && !refines
          ? first : go(~ctx, ~ana=refined_inner, ~cast_variables, hd, m);
      let refined_tail = List(refined_inner) |> Typ.temp;
      /* What is matched need not be known to be a list; its rest is one. */
      let is_list = Option.is_some(MatchedTyp.list_strict(ctx, ana));
      let (tl, tl_elab, m) =
        go(
          ~ctx=hd.ctx,
          ~ana=refined_tail,
          ~cast_variables=cast_variables || !is_list,
          tl,
          m,
        );
      let constraint_of = (info: Info.pat, elab, ~refined, ~known) =>
        refines
          ? constraint_of_elab(~refined, ~known, ~ctx, info, elab)
          : info.constraint_;
      add(
        ~elab_term=Cons(hd_elab, tl_elab) |> rewrap,
        ~slicer=
          slice_cons_pattern(
            ctx,
            me,
            ~inner_ty,
            Pat.rep_id(hd.user_term),
            Pat.rep_id(tl.user_term),
          ),
        ~rule_ty=List(hd.ty) |> Typ.temp,
        ~syn_ty=
          List(
            meet_syn_types(
              ctx,
              ~settled=hd.ty,
              [hd.syn_ty, MatchedTyp.list_tolerant(ctx, tl.syn_ty)],
            ),
          )
          |> Typ.temp,
        ~marks=[],
        ~ctx=tl.ctx,
        ~probe_targets=
          SubexpProbeTargets.union_all([hd.probe_targets, tl.probe_targets]),
        ~constraint_=
          Coverage.Constraint.cons(
            constraint_of(
              hd,
              hd_elab,
              ~refined=refined_inner,
              ~known=inner_ty,
            ),
            constraint_of(
              tl,
              tl_elab,
              ~refined=refined_tail,
              ~known=List(inner_ty) |> Typ.temp,
            ),
          ),
        m,
      );
    | Wild =>
      add(
        ~rule_ty=unknown,
        ~marks=[],
        ~ctx,
        ~constraint_=Coverage.Constraint.Truth,
        m,
      )
    | Var(name) =>
      /* NOTE: The self type assigned to pattern variables (Unknown)
         may be SynSwitch, but SynSwitch is never added to the context;
         Unknown(Internal) is used in this case */
      let ctx_typ =
        fixed_typ(ctx, ana, Unknown(Internal) |> Typ.temp)
        |> TypSource.stamp_at(Pat.rep_id(upat));
      let entry =
        Ctx.VarEntry({
          name,
          id: Pat.rep_id(upat),
          typ: ctx_typ,
          custom_statics: None,
        });

      add(
        ~elab_term=
          cast_variables && !Typ.is_unknown(ctx_typ)
            ? ascribe_pat(ctx, upat, ctx_typ) : upat,
        ~rule_ty=unknown,
        ~marks=
          List.mem(duplicate_bindings, name, ~equal=String.equal)
            ? [Mark.DuplicateVar(name, unknown)] : [],
        ~ctx=Ctx.extend(ctx, entry),
        ~constraint_=Coverage.Constraint.Truth,
        m,
      );

    | Tuple(ps) =>
      /* As for expressions */
      let taken = TupleEntry.take_repeated_labels(ps);
      let expected_labels =
        LabeledTupleStaticsHelpers.expected_labels_of_ana(ctx, ana, taken);
      let expected_as_written =
        LabeledTupleStaticsHelpers.expected_labels_of_ana(ctx, ana, ps);
      let original_labels = List.map(~f=TupleEntry.known_label_name, taken);
      /* As for expressions */
      let labels_known = !List.exists(ps, ~f=TupleEntry.label_unknown);
      let (inferred_ps, modes, fits_without_unexpected) =
        LabeledTupleStaticsHelpers.match_entries(
          ctx,
          ~expected_labels,
          ana,
          taken,
        );
      let new_labels =
        List.map(inferred_ps, ~f=((inferred, p)) =>
          Option.first_some(TupleEntry.known_label_name(p), inferred)
        );
      /* Each entry's type in the tuple's type and in its syn type */
      let (ctx, tys, cons, m, info_pats, ps_elabs) =
        List.fold2_exn(
          inferred_ps,
          modes,
          ~init=(ctx, [], [], m, [], []),
          ~f=(
               (ctx, tys, cons, m, info_all, elabs),
               (inferred_label, entry),
               ana,
             ) => {
            let (taken_label, value) = TupleEntry.value(entry);
            let (info, value_elab, m) =
              go(~ctx, ~ana=TupleEntry.value(ana), value, m);
            let (info, m) =
              LabeledTupleStaticsHelpers.apply_inferred_label_pat(
                ~inferred_label,
                info,
                m,
              );
            let entry_label_to_info_map =
              entry_label_to_info_map(
                ~only_type,
                ~ctx,
                ~ancestors=ancestors_inclusive,
                ~probe_ids,
              );
            let m =
              switch (taken_label) {
              | Some((_, l)) =>
                /* Only a type that the program asks this pattern to have
                   expects other labels. That of the value lacks this one as the
                   pattern did not give it, and a pattern beside this one asks
                   nothing of it. */
                let expected_labels =
                  is_of_value || cast_variables ? None : expected_as_written;
                let (_, _, m) =
                  entry_label_to_info_map(
                    ~expected_labels,
                    ~is_repeated=true,
                    l,
                    m,
                  );
                m;
              | None => m
              };
            let (label_ty, elab, m) =
              switch (entry) {
              | Unlabeled(_) =>
                switch (inferred_label) {
                | Some(name) => (
                    Some(Label.temp(Label(name))),
                    labels_known
                      ? TupleEntry.labeled(name, value_elab)
                      : Unlabeled(value_elab),
                    m,
                  )
                | None => (None, Unlabeled(value_elab), m)
                }
              | Labeled(eq, l, _) =>
                let (_, l_elab, m) =
                  entry_label_to_info_map(
                    ~expected_labels,
                    ~is_repeated=false,
                    l,
                    m,
                  );
                let elab: TupleEntry.t(Pat.t) =
                  Labeled(eq, l_elab, value_elab);
                (Some(Label.for_type(l)), elab, m);
              };
            let entry_tys: (TupleEntry.t(Typ.t), TupleEntry.t(Typ.t)) =
              switch (label_ty) {
              | Some(l) => (
                  Labeled(IdTagged.IdTag.temp(), l, info.ty),
                  Labeled(IdTagged.IdTag.temp(), l, info.syn_ty),
                )
              | None => (Unlabeled(info.ty), Unlabeled(info.syn_ty))
              };
            /* While it is not known whether the entry's label is the value's,
               it may not match at all, as a hole may not. */
            let may_miss =
              switch (
                TupleEntry.line_up(
                  TupleEntry.term_claim(entry),
                  Typ.value_label_claim(ana),
                )
              ) {
              | Agree(_) => false
              | Differ
              | NotKnownYet(_) => true
              };
            let constraint_ =
              may_miss
                ? Coverage.Constraint.Hole(Some(info.constraint_))
                : info.constraint_;
            (
              info.ctx,
              [entry_tys, ...tys],
              [constraint_, ...cons],
              m,
              [info, ...info_all],
              [elab, ...elabs],
            );
          },
        );
      let (tys, cons, info_pats, ps_elabs) = (
        List.rev(tys),
        List.rev(cons),
        List.rev(info_pats),
        List.rev(ps_elabs),
      );
      add(
        ~rule_ty=Prod(List.map(~f=fst, tys)) |> Typ.temp,
        ~syn_ty=Prod(List.map(~f=snd, tys)) |> Typ.temp,
        /* The errors on its labels may already say why it does not fit. */
        ~mark_mismatch=
          !fits_without_unexpected
          && !
               LabeledTupleStaticsHelpers.repeats_explain_misfit(
                 ctx,
                 ~ana,
                 ~written=List.length(ps),
                 ~distinct=LabeledTupleStaticsHelpers.count_distinct(ps),
               ),
        ~written_size=List.length(ps),
        ~ctx,
        ~constraint_=Coverage.Constraint.Tuple(cons),
        ~probe_targets=
          SubexpProbeTargets.union_all(
            List.map(~f=Info.pat_probe_targets, info_pats),
          ),
        ~label_inference=
          Some(
            LabeledTupleHelpers.derive_label_inference_info(
              original_labels,
              new_labels,
            ),
          ),
        ~elab_term=Tuple(ps_elabs) |> rewrap,
        ~slicer=
          slice_tuple(
            ctx,
            me,
            ana,
            ~written=
              List.map(
                taken,
                ~f=TupleEntry.map(((_, value)) => Pat.rep_id(value)),
              ),
            List.map(inferred_ps, ~f=((inferred, entry)) =>
              (
                TupleEntry.map(((_, value)) => Pat.rep_id(value), entry),
                inferred,
              )
            ),
          ),
        m,
      );
    | LabelLit(name) =>
      add(
        ~rule_ty=Unknown(Internal) |> Typ.temp,
        ~marks=[UnexpectedLabelSort(name)],
        ~ctx,
        ~constraint_=Coverage.Constraint.Truth,
        m,
      )
    | Parens(p) =>
      let (p, p_elab, m) = go(~ctx, ~ana, ~is_ap_head, ~not_a_name, p, m);
      add(
        ~elab_term=Parens(p_elab) |> rewrap,
        ~slicer=Slicer.pass(me, Pat.rep_id(p.user_term)),
        ~rule_ty=p.ty,
        ~mark_mismatch=false,
        ~syn_ty=p.syn_ty,
        ~marks=[],
        ~ctx=p.ctx,
        ~probe_targets=p.probe_targets,
        ~constraint_=p.constraint_,
        m,
      );
    | Projector(data, p) =>
      let (p, p_elab, m) = go(~ctx, ~ana, ~is_ap_head, ~not_a_name, p, m);
      add(
        ~elab_term=Projector(data, p_elab) |> rewrap,
        ~slicer=Slicer.pass(me, Pat.rep_id(p.user_term)),
        ~rule_ty=p.ty,
        ~mark_mismatch=false,
        ~syn_ty=p.syn_ty,
        ~marks=[],
        ~ctx=p.ctx,
        ~probe_targets=p.probe_targets,
        ~constraint_=p.constraint_,
        m,
      );
    | Constructor(ctr, ty) =>
      let (syn_ctr, cms_ctr) =
        ConstructorStaticsHelpers.pat_typ(~is_ap_head, ctx, ctr, ana, ty);
      /* The elaboration carries the type synthesized here, so checking it
         again synthesizes the same; a free constructor has none, as in an
         expression. */
      let elab_ty =
        switch (cms_ctr) {
        | [FreeConstructor(_)] => None
        /* any other mark is on a constructor that was found, so it has a
           type */
        | _ => Some(embedded_typ(ctx, syn_ctr) |> Typ.all_ids_temp)
        };
      add(
        ~elab_term=Constructor(ctr, Some(elab_ty)) |> rewrap,
        ~slicer=
          slice_ctr(
            ctx,
            me,
            ctr,
            ~ana,
            ~resolved=
              lazy(
                ConstructorStaticsHelpers.resolve(
                  ~allow_poly=false,
                  ctx,
                  ctr,
                  ana,
                  ty,
                )
              ),
          ),
        ~rule_ty=syn_ctr,
        ~marks=cms_ctr,
        /* A missing argument is what keeps the arrow type from fitting
           ana. */
        ~mark_mismatch=List.is_empty(cms_ctr),
        ~ctx,
        ~constraint_=Coverage.Constraint.Ap(ctr, None),
        m,
      );
    | Ap(fn, arg) =>
      let ctr = Pat.ctr_name(fn);
      /* As for expressions, a constructor is expected to have its own type
         in ana's sum, or else any arrow: where it does not fit, the
         application is marked, not the constructor. */
      let fn_ana =
        switch (ctr) {
        | Some(name) =>
          switch (
            ConstructorStaticsHelpers.ctr_ana_typ(ctx, ana, name)
            |> Option.bind(~f=MatchedTyp.arrow(ctx))
          ) {
          | Some((ty_in, ty_out)) => Arrow(ty_in, ty_out) |> Typ.temp
          | None => Arrow(syn, syn) |> Typ.temp
          }
        | None when not_a_name => ana
        | None => Arrow(syn, ana) |> Typ.temp
        };
      /* The head binds nothing, so a variable there repeats none. */
      let (fn', fn_elab, m) =
        go(
          ~ctx,
          ~duplicate_bindings=[],
          ~ana=fn_ana,
          ~is_ap_head=true,
          fn,
          m,
        );
      let m = {
        switch (ctr) {
        | Some(_) => m
        | None when not_a_name => m
        | None =>
          let info = prepend_pat_mark(fn', Mark.ExpectedConstructor, ());
          add_info(Pat.info_ids(fn), InfoPat(info), m);
        };
      };
      let (ty_in, ty_out) = MatchedTyp.arrow_tolerant(ctx, fn'.ty);
      let (_, syn_out) = MatchedTyp.arrow_tolerant(ctx, fn'.syn_ty);
      /* Where ana does not say what the constructor holds, the value matched
         need not hold what is said of it here. */
      let cast_variables =
        cast_variables
        || Option.bind(
             ctr,
             ~f=ConstructorStaticsHelpers.ctr_ana_typ(ctx, ana),
           )
        |> Option.is_none;
      let (arg, arg_elab, m) = go(~ctx, ~ana=ty_in, ~cast_variables, arg, m);
      /* Parentheses and projectors pass through the head's coverage hole,
         even though the mark belongs only to the constructor inside. */
      let constraint_ =
        switch (ctr, fn'.constraint_) {
        | (Some(ctr), Coverage.Constraint.Ap(_)) =>
          Coverage.Constraint.Ap(ctr, Some(arg.constraint_))
        | (Some(ctr), Hole(_)) =>
          Hole(Some(Ap(ctr, Some(arg.constraint_))))
        | (
            Some(_),
            Truth | BigInt(_) | SInt(_) | Float(_) | String(_) | Tuple(_),
          )
        | (
            None,
            Truth | Hole(_) | BigInt(_) | SInt(_) | Float(_) | String(_) |
            Ap(_) |
            Tuple(_),
          ) =>
          Hole(None)
        };
      add(
        ~elab_term=Ap(fn_elab, arg_elab) |> rewrap,
        ~slicer={
          let fid = Pat.rep_id(fn'.user_term);
          let known_ctr =
            Option.bind(ctr, ~f=name =>
              ConstructorStaticsHelpers.ctr_ana_typ(ctx, ana, name)
              |> Option.map(~f=_ => (name, ana))
            );
          slice_ap(
            ctx,
            me,
            ~fn=fid,
            ~fn_ty=fn'.syn_ty,
            ~arg=Pat.rep_id(arg.user_term),
            ~fn_position=
              Option.is_some(known_ctr)
                ? slice_fn_position(
                    ctx,
                    me,
                    fid,
                    ~result_by_ctr=false,
                    ~ctr_ana=known_ctr,
                  )
                : slice_of_result(me),
          );
        },
        ~rule_ty=ty_out,
        ~syn_ty=syn_out,
        ~marks=[],
        ~ctx=arg.ctx,
        ~probe_targets=
          SubexpProbeTargets.union_all([
            fn'.probe_targets,
            arg.probe_targets,
          ]),
        ~constraint_,
        m,
      );
    | Asc(p, ann) =>
      /* The type that a signature's line gives an item of a module
         (ModuleHelpers.modlet_pat) is no written one, to be looked at place by
         place: statics made it, and what is wrong with it is marked in the
         line. Written out, it can be larger than there is memory for. */
      let (ann, ann_ty, m) =
        if (ImplicitQuantification.has_implicit_id(IdTagged.ids(upat))) {
          (ann, ann, m);
        } else {
          let (info, ty, m) =
            utyp_to_ty_and_info_map(
              ~only_type,
              ~ctx,
              ~ancestors=ancestors_inclusive,
              ann,
              m,
            );
          (info.user_term, ty, m);
        };
      let (p, p_elab, m) =
        go(
          ~ctx,
          ~under_ascription=true,
          ~is_of_value=false,
          /* The value is cast here. */
          ~cast_variables=false,
          ~not_a_name,
          ~ana=not_a_name ? ana : ann_ty,
          p,
          m,
        );
      /* As for an ascribed expression: the mark goes on the part of the
         written type that does not fit what is expected. */
      let misfit = !Typ.is_consistent(ctx, ana, ann_ty);
      let (marked_in_type, m) =
        misfit ? MisfitAscription.mark(ctx, ~ann, ~ana, m) : (false, m);
      add(
        ~elab_term=Asc(p_elab, embedded_typ(ctx, ann_ty)) |> rewrap,
        ~slicer=slice_ascription(me, Pat.rep_id(p.user_term), ann),
        ~rule_ty=ann_ty,
        ~marks=[],
        ~mark_mismatch=!marked_in_type,
        ~ctx=p.ctx,
        ~probe_targets=p.probe_targets,
        ~constraint_=p.constraint_,
        m,
      );
    };

  /* Lifting a pattern is a source rule. It has already put the tuple
     around the pattern by the time we check a step. Repeating it can
     change what a variable binds. For example, the member a of
     { let a = (a=1) } still binds the tuple after the ids change. */
  if (under_ascription || Option.is_none(ctx.use_mode)) {
    default_case();
  } else {
    switch (LabeledTupleStaticsHelpers.sole_labeled_field(ctx, ana)) {
    | Some((ana_entry, l1, ana_ty)) =>
      switch (LabeledTupleStaticsHelpers.labeled_pattern(upat)) {
      | Some(entries) =>
        switch (
          LabeledTupleStaticsHelpers.labels_missing_around(ctx, ana, entries)
        ) {
        | Some(([l, ...inner_labels], inner_ty)) =>
          refused_pattern(entries, inner_ty, l, ~inner_labels, m)
        | Some(([], _))
        | None => default_case()
        }
      | None when LabeledTupleStaticsHelpers.is_constructed_pat(upat) =>
        lift_into_singleton(l1, ana_ty, m) |> snd
      | None =>
        // We can flatten this by pulling it up on the case match but since OCaml is strict it'll be evaluated.
        // So for performance reasons we'll just do it here.
        let (e, _, _) = go(~only_type=true, ~ana=syn, ~ctx, upat, Map.empty);

        switch (Typ.tuple_type(MatchedTyp.head(ctx, e.ty))) {
        | Entries([entry])
            when
              Typ.may_line_up(ana_entry, entry)
              || LabeledTupleStaticsHelpers.mislabels_sole_field(
                   ctx,
                   ~field=ana_ty,
                   entry,
                 ) =>
          default_case()
        | MayBeTuple =>
          /* An ordinary let can destructure by the field's name.
             A module or member of that name binds the whole value. */
          let bare = Pat.strip_wrappers(upat);
          switch (bare.term) {
          | Var(name) when String.equal(name, l1) && !MPat.binds_whole(bare) =>
            lift_into_singleton(l1, ana_ty, m) |> snd
          /* Only an ordinary variable matching the label destructures it. */
          | _ => default_case()
          };
        | Entries(_)
        | NoTuple => lift_into_singleton(l1, ana_ty, m) |> snd
        };
      }
    | None => default_case()
    };
  };
}
/* Coverage of the values of a type, normalized, by patterns that were analyzed at
   it. A case is missing if one is where each `?` in the type is what the patterns
   say of it (CoverageTyp), at which they are analyzed again for their labels. An
   arm is redundant only if it is so at the type itself: at `?` a value can be of
   another type than the patterns say, and then a later arm runs.

   Where the patterns contradict each other, the example is the first that there is
   at what one of them says. The others match nothing there, and are read as at the
   `?` that is left. */
and check_coverage =
    (~ctx, ty: Typ.t, pats: list(Info.pat)): Coverage.CheckMatrix.t => {
  let elabs = List.map(pats, ~f=(p: Info.pat) => p.elab_term);
  /* What a pattern covers when it is read at [at], given what it did [before].
     Only one with a hole is read again: the hole can be a label that [at] knows.
     Any other covers the same, and gets no hole, which would cover everything. */
  let read_again = (at, p: Info.pat, before) =>
    if (Coverage.Constraint.may_miss(before)) {
      let (p, _, _) =
        upat_to_info_map(
          ~only_type=true,
          ~is_synswitch=false,
          ~ctx,
          ~co_ctx=CoCtx.empty,
          ~ancestors=[],
          ~ana=at,
          ~is_of_value=true,
          p.user_term,
          Map.empty,
        );
      p.constraint_;
    } else {
      before;
    };
  let known = CoverageTyp.of_patterns(ctx, ty, elabs);
  let is_told = !Typ.fast_equal(known, ty);
  let constraints = List.map(pats, ~f=Info.pat_constraint);
  let at_ty = Coverage.check(constraints, ty);
  let constraints =
    is_told
      ? List.map2_exn(pats, constraints, ~f=read_again(known)) : constraints;
  let at_known = is_told ? Coverage.check(constraints, known) : at_ty;
  let example_at = ((arm_ty, fits)) => {
    let constraints =
      List.map3_exn(pats, constraints, fits, ~f=(p, before, fits) =>
        fits ? read_again(arm_ty, p, before) : before
      );
    switch (
      Coverage.check(~concrete=true, constraints, arm_ty).exhaustiveness
    ) {
    | Exhaustive => None
    | Inexhaustive(_) as missing => Some(missing)
    };
  };
  {
    exhaustiveness:
      switch (at_known.exhaustiveness) {
      | Exhaustive => Exhaustive
      | Inexhaustive(_) as missing =>
        CoverageTyp.at_each_arm(ctx, known, elabs)
        |> Sequence.find_map(~f=example_at)
        |> Option.value(~default=missing)
      },
    redundant_rows: at_ty.redundant_rows,
  };
}
/* Info for a type written where ctx is in scope. Its names are first
   resolved to the bindings they refer to (resolve_written), so the info
   and every type statics takes from it name bindings, not text. */
and utyp_to_info_map =
    (
      ~only_type,
      ~ctx,
      ~expects=TypExpectation.TypeExpected,
      ~ancestors,
      utyp: Typ.t,
      m: Map.t,
    )
    : (Info.typ, Map.t) =>
  resolved_utyp_to_info_map(
    ~only_type,
    ~ctx,
    ~expects,
    ~ancestors,
    ImplicitQuantification.resolve_written(ctx, utyp),
    m,
  )
/* utyp_to_info_map, and the type the written type stands for, as a type
   statics checks against: well kinded, its signatures desugared to labeled
   tuples, which meet and join unify with module types, without the rest of
   normalization, and each name ctx does not bind unknown, so a binding
   in scope where the type is used cannot capture it. The type that
   elaboration puts in the term is this one too (embedded_typ). */
and utyp_to_ty_and_info_map =
    (~only_type, ~ctx, ~ancestors, utyp: Typ.t, m: Map.t)
    : (Info.typ, Typ.t, Map.t) => {
  let (info, m) = utyp_to_info_map(~only_type, ~ctx, ~ancestors, utyp, m);
  let ty =
    Kinding.erase_kind_errors(~known=Map.kind_of(m), ctx, info.user_term)
    |> Typ.unbound_to_unknown(ctx);
  (info, ty, m);
}
/* Info for the head [tpat] and the definition of the type declaration that
   resolved to [decl] in ctx. The definition is read where the alias and its
   parameters are in scope, as its names were resolved, so the info names
   each binder as the declared type does. */
and type_decl_to_info_map =
    (~only_type, ~ctx, ~ancestors, tpat: TPat.t, decl: TypeDecl.t, m: Map.t)
    : Map.t => {
  let (_, m) =
    utpat_to_info_map(
      ~only_type,
      ~at_alias_head=true,
      ~alias_kind=decl.kind,
      ~alias_def=decl.def,
      ~ctx,
      ~ancestors,
      ~warnings=Warning.type_binding(ctx, decl.written, decl.meaning),
      tpat,
      m,
    );
  let (_, m) =
    resolved_utyp_to_info_map(
      ~only_type,
      ~ctx=TypeDecl.bind_in_def(ctx, decl),
      ~ancestors,
      ~expects=TypExpectation.AnyKindExpected,
      decl.def,
      m,
    );
  /* The definition is where a type that needs its own entries has its error, and
     no use of it: a use cannot tell this from a hole in the definition. */
  mark_own_entries(m, decl.def, Lazy.force(decl.needs_entries_of_itself));
}
and mark_own_entries = (m, def, operands) =>
  List.fold(
    operands,
    ~init=m,
    ~f=(m, (ty, written)) => {
      /* Expanding deferred slots can give the operand a temporary id. */
      let site =
        List.find_map([ty, written, def], ~f=t =>
          Map.lookup_typ(Typ.rep_id(t), m)
        );
      switch (site) {
      | Some({ marks: [], user_term, _ }) =>
        append_mark_typ(m, user_term, [TypWantProduct(user_term)])
        |> Option.value(~default=m)
      | Some(_)
      | None => m
      };
    },
  )
/* Info for a type resolve_vars has already resolved: ctx binds each name
   it refers to as resolve_vars resolved it, and its binders, named apart
   there, bind as they are named.

   One type object can be in many places of a type (TypWalk), as in the type of a
   sampled value, and its info is found once. [m] has one entry for it in any case,
   by its ids. What the info says of the type, its kind, its marks and message and
   its warnings, depends on the type, on what is expected, and on what ctx says of
   the names in it, and is the same at each place where those are. Two fields are
   of the first of the places instead: the ancestors, and the names in ctx that the
   type does not have. Those are for the cursor and the editor, which ask about a
   program, where each place is an object of its own. */
and resolved_utyp_to_info_map =
    (~only_type, ~ctx, ~expects, ~ancestors, utyp: Typ.t, m: Map.t) => {
  let seen = new_typ_infos(ctx);
  let (info, m) =
    record_type(~only_type, ~ctx, ~expects, ~ancestors, ~seen, utyp, m);
  (info, Written.publish(seen.pending, m));
}
and record_type =
    (
      ~only_type,
      ~ctx,
      ~expects=TypExpectation.TypeExpected,
      ~seen: typ_infos,
      ~ancestors,
      utyp: Typ.t,
      m: Map.t,
    )
    : (Info.typ, Map.t) => {
  let find =
    resolved_utyp_to_info_map_once(
      ~only_type,
      ~ctx,
      ~expects,
      ~seen,
      ~ancestors,
      utyp,
    );
  switch (expects) {
  | TypeExpected
  | AnyKindExpected when TypWalk.is_long(seen.infos) =>
    Written.start(seen.pending);
    let table = TypWalk.table_for([utyp], seen.infos);
    let place = TypExpectation.equal(expects, TypeExpected);
    let found = Option.value(ObjectTable.find(table, utyp), ~default=[]);
    switch (List.Assoc.find(found, place, ~equal=Bool.equal)) {
    | Some(info) => (info, m)
    | None =>
      let (info, m) = find(m);
      ObjectTable.set(table, utyp, [(place, info), ...found]);
      (info, m);
    };
  | TypeExpected
  | AnyKindExpected
  | ProductExpected
  | ConstructorExpected(_)
  | VariantExpected(_) => find(m)
  };
}
and resolved_utyp_to_info_map_once =
    (
      ~only_type,
      ~ctx,
      ~expects,
      ~seen: typ_infos,
      ~ancestors,
      utyp: Typ.t,
      m: Map.t,
    )
    : (Info.typ, Map.t) => {
  open TypExpectation;
  let pending = seen.pending;
  let add_info = Written.put(pending);
  let publish = Written.publish(pending);
  let known = m => Map.kind_found(Written.lookup_typ(pending, m));
  incr(TypWalk.work);
  /* When called with `AnyKindExpected`, skip the strict-Type check —
     the surrounding context (an alias body) is happy with any kind. */
  let kind_marks_for_expected_type =
      (~expects: TypExpectation.t, actual: TypKind.t): list(Mark.t) => {
    switch (expects) {
    | AnyKindExpected => []
    | TypeExpected
    | ProductExpected
    | ConstructorExpected(_)
    | VariantExpected(_) =>
      TypKind.consistent(actual, TypKind.Type)
        ? []
        : [
          Mark.TypKindMismatch({
            expected: TypKind.Type,
            actual,
          }),
        ]
    };
  };
  /* What a part of the type as written is, for a message about it. */
  let judged = (m, ty) =>
    Kinding.erase_kind_errors(~known=known(m), ~forms=seen.forms, ctx, ty);
  let shape = (m, ty) => product(seen, ctx, judged(m, ty)).head;
  /* The kind of this type, from those recorded in [m] of its parts. */
  let kind = m =>
    Kinding.kind_of_typ(~known=known(m), ~forms=seen.forms, ctx, utyp);
  let ids = Typ.info_ids(utyp);
  let term = IdTagged.term_of(utyp);
  let me = Typ.rep_id(utyp);
  let status_for_node =
      (
        ~expects=expects,
        ~typ_kind: TypKind.t,
        ~ap_kinds: option((TypKind.t, list(option(TypKind.t))))=?,
        utyp: Typ.t,
        m: Map.t,
      )
      : (list(Mark.t), option(Message.ok_typ)) => {
    let ok = (o: Message.ok_typ): (list(Mark.t), option(Message.ok_typ)) => {
      ([], Some(o));
    };
    let err = (m: Mark.t): (list(Mark.t), option(Message.ok_typ)) => {
      ([m], None);
    };
    /* Report an application by its result kind, even if the callee's
       kind is unknown. Deferring a slot can produce an arrow. */
    let by_kind = () =>
      switch (kind_marks_for_expected_type(~expects, typ_kind)) {
      | [] =>
        switch (typ_kind) {
        | Arrow(_) => ok(Message.TypeFunction(utyp, typ_kind))
        | Type
        | Unknown => ok(Message.Type(utyp))
        }
      | [mark, ..._] => err(mark)
      };
    switch (expects, utyp.term) {
    | (_, Unknown(Hole(Invalid(token)))) => err(BadToken(token))
    | (
        TypeExpected | AnyKindExpected | ProductExpected,
        ProdExtension(t1, t2),
      ) =>
      switch (Typ.tuple_type(shape(m, t1)), Typ.tuple_type(shape(m, t2))) {
      | (Entries(t1s), Entries(t2s)) =>
        switch (Typ.product_extension(t1s, t2s)) {
        | Some(whnormalized) =>
          ok(
            Message.WHNormalizedTo({
              unnormalized: utyp,
              whnormalized: Typ.with_sources_of(utyp, whnormalized),
            }),
          )
        | None =>
          ok(
            Message.TypeUnderdetermined(
              Message.ProdExtensionUnderdetermined([t1, t2]),
            ),
          )
        }
      | (Entries(_), MayBeTuple | NoTuple) =>
        ok(
          Message.TypeUnderdetermined(
            Message.ProdExtensionUnderdetermined([t2]),
          ),
        )
      | (MayBeTuple | NoTuple, Entries(_)) =>
        ok(
          Message.TypeUnderdetermined(
            Message.ProdExtensionUnderdetermined([t1]),
          ),
        )
      | (MayBeTuple | NoTuple, MayBeTuple | NoTuple) =>
        ok(
          Message.TypeUnderdetermined(
            Message.ProdExtensionUnderdetermined([t1, t2]),
          ),
        )
      }
    | (_, Unknown(Hole(EmptyHole))) => ok(Message.Type(utyp))
    | (_, Unknown(Hole(MultiHole(_tms)))) => err(TypParseFailure)
    | (VariantExpected(Unique, sum_ty), Var(name))
    | (ConstructorExpected(Unique, sum_ty), Var(name)) =>
      ok(Message.Variant(TyVar.written(name), sum_ty))
    | (VariantExpected(Duplicate, _), Var(name))
    | (ConstructorExpected(Duplicate, _), Var(name)) =>
      err(TypDuplicateConstructor(TyVar.written(name)))
    | (TypeExpected | AnyKindExpected | ProductExpected, Var(name)) =>
      let kind_marks = kind_marks_for_expected_type(~expects, typ_kind);
      switch (Ctx.is_alias(ctx, name)) {
      | false =>
        switch (Ctx.is_abstract(ctx, name)) {
        | false =>
          switch (Ctx.lookup_tvar(ctx, name)) {
          | Some(Called(called)) =>
            err(
              TypVariableCalled({
                name: TyVar.written(name),
                called,
              }),
            )
          | Some(Singleton(_) | Abstract)
          | None => err(TypFreeTypeVariable(TyVar.written(name)))
          }
        | true =>
          switch (kind_marks) {
          | [] => ok(Message.Type(Var(name) |> Typ.temp))
          | [mark, ..._] => err(mark)
          }
        }
      | true =>
        switch (kind_marks) {
        | [] =>
          ok(Message.TypeAlias(name, Typ.weak_head_normalize(ctx, utyp)))
        | [mark, ..._] => err(mark)
        }
      };
    | (ConstructorExpected(_), _)
    | (VariantExpected(_), _) => err(TypWantConstructorFoundType(utyp))
    | (TypeExpected | AnyKindExpected | ProductExpected, TypTuple(_)) =>
      /* `TypTuple` is the multi-arg bundle inside a `TypParamAp` —
         not a stand-alone type. Elements are checked at the
         enclosing `TypParamAp` site. */
      ok(Message.Default)
    | (
        TypeExpected | AnyKindExpected | ProductExpected,
        TypParamAp(fn, _arg),
      ) =>
      /* `T(a, …)` parses as `TypParamAp(T, TypTuple([a, …]))`;
         single-arg `T(a)` arrives as `TypParamAp(T, a)`. We treat
         the latter as a length-1 list against the callee's kind. A
         deferred slot (`_`, None in `slot_kinds`) counts toward the
         arity and makes the application a type function of the
         deferred slots.

         The "result has kind `Type`" check is gated on the
         expectation: in `AnyKindExpected` (alias-body) position the
         result may legitimately have a higher kind (e.g. partial
         application `T(String) :: Type -> Type`, or
         `Result(String, _) :: Type -> Type`), and the alias just
         inherits it. In `TypeExpected` position the result must be
         `Type`. */
      let (fn_kind, slot_kinds) =
        switch (ap_kinds) {
        | Some(kinds) => kinds
        | None => (TypKind.Unknown, [])
        };
      switch (fn_kind) {
      | TypKind.Unknown =>
        /* An unbound callee already has its own mark. */
        by_kind()
      | TypKind.Type => err(Mark.TypParamApplyNonArrowKind(fn_kind))
      | TypKind.Arrow(expected, _) =>
        let n_expected = List.length(expected);
        let n_actual = List.length(slot_kinds);
        if (n_expected != n_actual) {
          err(
            Mark.TypParamApplyArityMismatch({
              callee: fn,
              callee_kind: fn_kind,
              expected: n_expected,
              actual: n_actual,
            }),
          );
        } else if (/* Each supplied argument was already visited under
                      `TypeExpected` (including elements of `TypTuple`), so
                      an ill-kinded argument where `Type` is expected
                      already carries its own `TypKindMismatch`. Only flag
                      on the application itself if a parameter expects a
                      non-`Type` kind. */
                   List.exists2_exn(expected, slot_kinds, ~f=(exp_k, slot) =>
                     !TypKind.equal(exp_k, TypKind.Type)
                     && !Option.for_all(slot, ~f=TypKind.consistent(exp_k))
                   )) {
          let arg_kinds =
            List.map(slot_kinds, ~f=Option.value(~default=TypKind.Type));
          err(
            Mark.TypKindMismatch({
              expected:
                switch (expected) {
                | [k] => k
                | [] => TypKind.Arrow(expected, TypKind.Type)
                | [_, _, ..._] => TypKind.Arrow(expected, TypKind.Type)
                },
              actual:
                switch (arg_kinds) {
                | [k] => k
                | [] => TypKind.Arrow(arg_kinds, TypKind.Type)
                | [_, _, ..._] => TypKind.Arrow(arg_kinds, TypKind.Type)
                },
            }),
          );
        } else {
          by_kind();
        };
      };
    /* No further check for these forms. */
    | (TypeExpected | AnyKindExpected | ProductExpected, _) => by_kind()
    };
  };
  /* The status of a type that entries are taken from, given the one it has as
     any type. It is asked what it is, however it is written: `(b=p).b` is the
     parameter `p`, which has none. An unknown type may have them, if it is a
     hole or has its error where it is written, as `A` has in its definition
     `type A = A.b` (type_decl_to_info_map). */
  let status_with_entries =
      (status: (list(Mark.t), option(Message.ok_typ)), m)
      : (list(Mark.t), option(Message.ok_typ)) => {
    switch (status) {
    | ([_, ..._], _) => status
    | ([], message) =>
      let found = shape(m, utyp);
      switch (Typ.tuple_type(found)) {
      | NoTuple => ([TypWantProduct(found)], None)
      | Entries(_)
      | MayBeTuple =>
        switch (utyp.term) {
        /* Says which entry it is, or why it is unknown. */
        | ProdProjection(_)
        | ProdExtension(_) => ([], message)
        /* Whatever else it is, what it is shown as is the type with entries. */
        | _ => ([], Some(Message.Type(found)))
        }
      };
    };
  };
  let sliced = (s: Slicer.t): Slicer.t => {
    ...s,
    syn: (eng, q) =>
      Slicer.is_gap(q)
        ? Slicer.gap
        : s.syn(
            eng,
            switch (term, Typ.term_of(TypGap.unparen(q))) {
            | (Rec(_) | Parens(_) | Projector(_) | Var(_), _) => q
            | (_, Rec(_, body)) =>
              let whole = Typ.weak_head_normalize(ctx, utyp);
              switch (Typ.term_of(whole)) {
              | Rec(_) => q
              | _ => Slicer.is_gap(body) ? whole : body
              };
            | _ => q
            },
          ),
  };
  let add_with_status =
      (
        ~expects=expects,
        ~utyp=utyp,
        ~slicer=slice_types(slice_components(me, utyp)),
        ~typ_kind=kind(m),
        ~marks: list(Mark.t),
        ~message: option(Message.t),
        ~warnings=[],
        m,
      ) => {
    let cls: Cls.t =
      switch (expects, Typ.cls_of_term(utyp.term)) {
      | (
          TypExpectation.VariantExpected(_) |
          TypExpectation.ConstructorExpected(_),
          Var,
        ) =>
        Cls.Typ(Constructor)
      | (_, cls) => Cls.Typ(cls)
      };
    let info: Info.typ = {
      cls,
      ctx,
      ancestors,
      marks,
      message,
      expects,
      typ_kind,
      warnings,
      user_term: utyp,
      slicer: sliced(slicer),
      ana_slicer: Slicer.Made,
    };
    (info, add_info(ids, InfoTyp(info), m));
  };
  let add =
      (
        ~expects=expects,
        ~typ_kind=kind(m),
        ~status=?,
        ~ap_kinds: option((TypKind.t, list(option(TypKind.t))))=?,
        ~warnings=[],
        ~slicer=?,
        m,
      ) => {
    let (marks, ok_msg) =
      Option.value_or_thunk(status, ~default=() =>
        status_for_node(~expects, ~typ_kind, ~ap_kinds?, utyp, m)
      )
      |> (
        status =>
          TypExpectation.equal(expects, ProductExpected)
            ? status_with_entries(status, m) : status
      );
    add_with_status(
      ~expects,
      ~typ_kind,
      ~marks,
      ~message=Option.map(~f=x => Message.TypOk(x), ok_msg),
      ~warnings,
      ~slicer?,
      m,
    );
  };
  let ancestors_inclusive = [Typ.rep_id(utyp)] @ ancestors;
  let ancestors = (); // Deliberately shadowed so there's no risk of using it by mistake
  let _ = ancestors;
  let go =
      (~ctx=ctx, ~expects=TypExpectation.TypeExpected, t: Typ.t, m: Map.t) =>
    record_type(
      ~only_type,
      ~ctx,
      ~ancestors=ancestors_inclusive,
      ~expects,
      ~seen,
      t,
      m,
    );
  switch (term) {
  | ProdProjection(t, label) =>
    let m = only_type ? m : go(~expects=ProductExpected, t, m) |> snd;
    let operand = judged(m, t);
    let product = product(seen, ctx, operand);
    let (typ_kind, whnormalized, sites) =
      Kinding.projection(
        ~at=utyp.annotation,
        ~forms=seen.forms,
        ctx,
        operand,
        label,
      );
    let undetermined = reason => (
      [],
      Some(Message.TypeUnderdetermined(reason)),
    );
    let (marks, status) =
      switch (Typ.tuple_type(product.head), label.term) {
      | (Entries(ts), Label(name))
          when Option.is_none(Typ.project_type(ts, name)) => (
          [Mark.InvalidLabel(name, product.labels)],
          undetermined(
            Message.ProdProjectionMissingLabel(name, product.labels),
          ),
        )
      | (Entries(_), Label(_)) =>
        let status =
          switch (sites) {
          | [] =>
            switch (kind_marks_for_expected_type(~expects, typ_kind)) {
            | [] => (
                [],
                Some(
                  Message.WHNormalizedTo({
                    unnormalized: utyp,
                    whnormalized,
                  }),
                ),
              )
            | marks => (marks, None)
            }
          | [_, ..._] =>
            /* Report a cycle once, on the first of its own projections
               checked. At other uses explain why the entry is unknown. */
            let here = List.mem(sites, Typ.rep_id(utyp), ~equal=Id.equal);
            let seen =
              List.exists(sites, ~f=id =>
                Option.is_some(Written.lookup_typ(pending, m, id))
              );
            here && !seen
              ? ([Mark.TypEntryDependsOnItself(utyp)], None)
              : undetermined(EntryDependsOnItself(utyp));
          };
        ([], status);
      /* A projection needs both a tuple and a name. Report whichever is missing. */
      | (entries, _) =>
        let product =
          switch (entries) {
          | Entries(_) => None
          | MayBeTuple
          | NoTuple => Some(product.head)
          };
        let marks =
          switch (label.term) {
          | ExplicitNonlabel => [Mark.BadLabel(Label(label))]
          | Label(_)
          | Invalid(_)
          | EmptyHole
          | MultiHole(_) => []
          };
        let label = Option.is_none(Label.name(label)) ? Some(label) : None;
        (
          marks,
          undetermined(
            Message.ProdProjectionBadArgs({
              product,
              label,
            }),
          ),
        );
      };
    let m =
      if (only_type) {
        m;
      } else {
        let labels_to_apply =
          switch (expects) {
          | TypeExpected
          | ProductExpected => Lazy.force(product.to_apply)
          | AnyKindExpected
          | ConstructorExpected(_)
          | VariantExpected(_) => []
          };
        label_to_info_map(
          ~pending,
          ~only_type,
          ~ctx,
          ~ancestors=ancestors_inclusive,
          ~marks,
          ~dot_labels=product.labels,
          ~labels_to_apply,
          label,
          m,
        )
        |> (((_, _, m)) => m);
      };
    let slicer = slice_types(slice_typ_projection(ctx, me, utyp, t, label));
    switch (expects) {
    | TypeExpected
    | ProductExpected
    | AnyKindExpected => add(~typ_kind, ~status, ~slicer, m)
    | ConstructorExpected(_)
    | VariantExpected(_) => add(~typ_kind, ~slicer, m)
    };
  /* Whatever the form: only this node's info can be read (see
     any_to_info_map). */
  | _ when only_type => add(m)
  | Unknown(Hole(MultiHole(tms))) =>
    let (_, _, m) =
      multi(
        ~only_type,
        ~ctx,
        ~ancestors=ancestors_inclusive,
        publish(m),
        tms,
      );
    add(m);
  | Unknown(_) => add(m)
  | DrvQuoteTy(_)
  | Atom(_) => add(m)
  /* Names are resolved in this function's status rules */
  | Var(name) => add(~slicer=slice_types(slice_typ_var(ctx, me, name)), m)
  | List(t) => add(go(t, m) |> snd)
  | Parens(t)
  | Projector(_, t) =>
    switch (expects) {
    | TypeExpected
    | AnyKindExpected
    | ProductExpected =>
      let (inner_info, m) = go(~expects, t, m);
      add_with_status(
        ~slicer=
          slice_types((eng, q) =>
            Slicer.mine(me, [Slicer.ask(eng, Typ.rep_id(t), Syn, q)])
          ),
        ~marks=inner_info.marks,
        ~message=inner_info.message,
        m,
      );
    | VariantExpected(_)
    | ConstructorExpected(_) =>
      /* Parenthesized or projected forms are not valid constructor
         variants; analyze the inner type as a normal type and let
         `status_for_node` report `TypWantConstructorFoundType` on the
         wrapper. */
      let m = go(t, m) |> snd;
      add(m);
    }
  | Arrow(t1, t2) =>
    let m = go(t1, m) |> snd;
    let m = go(t2, m) |> snd;
    add(m);
  | TypParamAp(t1, t2) =>
    /* The callee `t1` isn't in `TypeExpected` position — its kind
       is constrained by the enclosing `TypParamAp`, not required
       to be `Type`. Recurse with `AnyKindExpected` so `t1` and any
       parenthesized/projected callee inside it don't get spurious
       `TypKindMismatch` marks, then show a "has kind …" summary
       on `t1` when it has no marks. */
    let (fn_info, m) = go(~expects=AnyKindExpected, t1, m);
    let fn_kind = fn_info.typ_kind;
    let m =
      List.is_empty(fn_info.marks)
        ? add_info(
            Typ.info_ids(t1),
            InfoTyp({
              ...fn_info,
              message: Some(Message.TypOk(Message.Kind(fn_kind))),
            }),
            m,
          )
        : m;
    let m = go(t2, m) |> snd;
    /* A deferred slot (`_`) is None: it has no kind of its own to
       check, and makes the application a type function. */
    let slot_kinds =
      List.map(TypDeferral.slots(t2), ~f=slot =>
        TypDeferral.is_deferral(slot)
          ? None
          : Some(Option.value(known(m, slot), ~default=TypKind.Unknown))
      );
    /* Even when ill-kinded, the application has the kind its callee and
       arity give it, or an unknown kind: it or its argument carries the
       mark, so `Result(Option, _)(Int)` is not marked again. */
    add(
      ~ap_kinds=(fn_kind, slot_kinds),
      ~slicer=slice_types(slice_typ_param_ap(ctx, me, t1, t2)),
      m,
    );
  | TypTuple(ts) =>
    /* `TypTuple` is the multi-arg bundle in a `TypParamAp`; the
       node itself is checked at its parent's site. Recurse so each
       element gets its own kind info. */
    let m = map_m(t => go(t), ts, m) |> snd;
    add(m);
  | Prod(ts) =>
    let has_repeated_label = TupleEntry.has_repeated_label(ts);
    let m =
      List.fold(
        ts,
        ~init=m,
        ~f=(m, entry: TupleEntry.t(Typ.t)) => {
          let m =
            switch (entry) {
            | Labeled(_, l, _) =>
              entry_label_to_info_map(
                ~pending,
                ~only_type,
                ~ctx,
                ~ancestors=ancestors_inclusive,
                ~expected_labels=None,
                ~is_repeated=has_repeated_label(entry),
                l,
                m,
              )
              |> (((_, _, m)) => m)
            | Unlabeled(_) => m
            };
          go(TupleEntry.value(entry), m) |> snd;
        },
      );
    add(m);
  | ProdExtension(t1, t2) =>
    let m = go(~expects=ProductExpected, t1, m) |> snd;
    let m = go(~expects=ProductExpected, t2, m) |> snd;
    add(~slicer=slice_types(slice_typ_extension(ctx, me, utyp, t1, t2)), m);
  | Deferral =>
    /* It stands for the type argument supplied later, of kind `Type`. */
    add_with_status(
      ~marks=[],
      ~message=Some(Message.TypOk(Message.Kind(TypKind.Type))),
      m,
    )
  | Label(_) => add(m)
  | Sum(variants) =>
    let (m, _) =
      List.fold_left(
        ~f=
          variant_to_info_map(
            ~only_type,
            ~ctx,
            ~ancestors=ancestors_inclusive,
            ~seen,
            ~ty_sum=utyp,
          ),
        ~init=(m, []),
        variants,
      );
    add(m);
  | Poly(utpat, tbody) =>
    /* `utpat` may be a single binder (`Var`) or `TPat.Tuple([…])`
       representing `poly a, b, … -> body`. The binder's own info shows
       it as written; the body's context binds each resolved name. */
    let m =
      utpat_to_info_map(
        ~pending,
        ~only_type,
        ~ctx,
        ~ancestors=ancestors_inclusive,
        TPat.to_written(utpat),
        m,
      )
      |> snd;
    let body_ctx = Typ.bind_binders(ctx, TPat.binders_of(utpat));
    let m =
      record_type(
        ~only_type,
        tbody,
        ~ctx=body_ctx,
        ~ancestors=ancestors_inclusive,
        ~expects=TypeExpected,
        ~seen=under_type_binder(utpat, seen),
        m,
      )
      |> snd;
    add(m);
  | TypAbs(utpat, tbody) =>
    let m =
      utpat_to_info_map(
        ~pending,
        ~only_type,
        ~ctx,
        ~ancestors=ancestors_inclusive,
        TPat.to_written(utpat),
        m,
      )
      |> snd;
    let body_ctx = Typ.bind_binders(ctx, TPat.binders_of(utpat));
    let m =
      record_type(
        ~only_type,
        tbody,
        ~ctx=body_ctx,
        ~ancestors=ancestors_inclusive,
        /* The body may itself be a `TypAbs` (curried alias) or a
           partial `TypParamAp` whose result is an arrow kind; the
           outer `TypAbs` already accounts for that extra arrow in
           its own kind, so don't re-flag it here. */
        ~expects=AnyKindExpected,
        ~seen=under_type_binder(utpat, seen),
        m,
      )
      |> snd;
    add(m);
  | Rec(utpat, tbody) =>
    /* The kind of the body, whatever is expected here: the `rec` is marked
       if it is not the kind it should have, and its body is not again. Its
       variable has it too, so it is found before the body is gone through. */
    let typ_kind = kind(m);
    switch (TPat.tyvar_of_utpat(utpat)) {
    | Some(name) =>
      let m =
        utpat_to_info_map(
          ~pending,
          ~only_type,
          ~alias_kind=typ_kind,
          ~ctx,
          ~ancestors=ancestors_inclusive,
          TPat.rename(TyVar.of_written(TyVar.written(name)), utpat),
          m,
        )
        |> snd;
      /* As for an alias (TypeDecl.resolve), a sibling's type can be
         demanded inside the definition. Only expose the judged body. */
      let abstract = Typ.bind_apart(~typ_kind, ctx, utpat);
      let (inside, body) =
        Kinding.recursive_body(
          ~forms=seen.forms,
          abstract,
          utpat,
          [],
          typ_kind,
          tbody,
        );
      let body_ctx =
        Typ.bind_named(
          ctx,
          ~name,
          ~typ_kind,
          TPat.unwrap_parens(utpat),
          Singleton({
            ...utyp,
            term: Rec(utpat, inside),
          }),
        );
      let m =
        record_type(
          ~only_type,
          tbody,
          ~ctx=body_ctx,
          ~ancestors=ancestors_inclusive,
          ~expects=AnyKindExpected,
          ~seen=under_type_binder(utpat, seen),
          m,
        )
        |> snd;
      let m =
        switch (TypeDecl.needs_entries_of_itself(abstract, name, body)) {
        | [] => m
        | operands => mark_own_entries(publish(m), tbody, operands)
        };
      add(
        ~typ_kind,
        ~warnings=Warning.rec_type(ctx, utpat, utyp),
        ~slicer=slice_rec(ctx, me, utyp, utpat),
        m,
      );
    | None =>
      let m =
        record_type(
          ~only_type,
          tbody,
          ~ctx,
          ~ancestors=ancestors_inclusive,
          ~expects=AnyKindExpected,
          ~seen,
          m,
        )
        |> snd;
      let m =
        utpat_to_info_map(
          ~pending,
          ~only_type,
          ~ctx,
          ~ancestors=ancestors_inclusive,
          utpat,
          m,
        )
        |> snd;
      add(
        ~typ_kind,
        ~slicer={
          syn: slice_components(me, utyp),
          ana_of: [
            (
              TPat.rep_id(utpat),
              (eng, q) =>
                Slicer.is_gap(q)
                  ? Slicer.gap
                  : Slicer.mine(me, [Slicer.ask(eng, me, Syn, q)]),
            ),
          ],
        },
        m,
      );
    };
  | Sig(items) =>
    /* The names are the labels of the signature's tuple, and repeated as those
       of a tuple type are. */
    let labels = List.map(items, ~f=ModuleHelpers.signature_label);
    let is_repeated =
      TupleEntry.is_repeated_name(() =>
        List.filter_map(
          labels,
          ~f=Option.bind(~f=((l, _)) => Label.name(l)),
        )
      );
    let (_, m) =
      List.fold(
        List.zip_exn(items, labels),
        ~init=(ctx, publish(m)),
        ~f=((ctx, m), (item, label)) => {
          let (_, _, m) =
            sig_to_info_map(
              ~only_type,
              ~ctx,
              ~ancestors=ancestors_inclusive,
              item,
              m,
            );
          let m =
            Option.fold(label, ~init=m, ~f=(m, (l, at)) =>
              LabeledTupleStaticsHelpers.check_label(
                ~expected_labels=None,
                ~is_repeated=Option.exists(Label.name(l), ~f=is_repeated),
                l,
              )
              |> append_mark_any(m, at)
            );
          (TypeDecl.bind_sig_item(ctx, item), m);
        },
      );
    add(~slicer=slice_signature(ctx, me, items), m);
  };
}
and utpat_to_info_map =
    (
      ~only_type,
      ~pending: Written.t=ref(None),
      ~at_alias_head=false,
      ~alias_kind: option(TypKind.t)=?,
      ~alias_def: option(Typ.t)=?,
      ~ctx,
      ~ancestors,
      ~warnings=[],
      ~duplicate_binders: list(TyVar.t)=[],
      utpat: TPat.t,
      m: Map.t,
    )
    : (Info.tpat, Map.t) => {
  /* `at_alias_head`: this is the tpat of a `type … = …` declaration,
     the only place the `T(a, b)` form (`TPat.Param`) is allowed.
     `alias_kind`: the alias's kind, as computed by `TyAlias`, or that of a
     `rec`, whose variable names it as an alias does.
     `duplicate_binders`: names bound more than once by the enclosing
     binder list (`poly a, a`) or alias head (`type E(a, a)`); a `Var`
     among them is marked, as duplicate pattern variables are. */
  let ids = IdTagged.(own_ids(ids(utpat)));
  let term = IdTagged.term_of(utpat);
  let rec status_for_node =
          (utpat: TPat.t): (list(Mark.t), option(Message.ok_tpat)) =>
    switch (utpat.term) {
    /* `Parens` is transparent — the cursor inspector entry for a
       parens tile shows the inner node's info (class and message),
       matching the exp/pat/typ convention. */
    | Parens(inner) => status_for_node(inner)
    | EmptyHole => ([], Some(Message.Empty))
    | Var(name) when Ctx.is_base_typ(name) => (
        [TPatShadowsType(TyVar.written(name), BaseTyp)],
        None,
      )
    | Var(name) when List.mem(duplicate_binders, name, ~equal=TyVar.equal) => (
        [
          Mark.DuplicateVar(
            TyVar.written(name),
            Unknown(Internal) |> Typ.temp,
          ),
        ],
        None,
      )
    /* What this pattern binds, whatever the name means outside: the alias
       being defined, or a type parameter. */
    | Var(name) =>
      let name = TyVar.written(name);
      (
        [],
        Some(
          at_alias_head
            ? Message.TypeAlias({
                name,
                kind: Option.value(alias_kind, ~default=TypKind.Type),
                definition: alias_def,
              })
            : Message.TypeParameter({
                name,
                kind: Option.value(alias_kind, ~default=TypKind.Type),
              }),
        ),
      );
    | Param(head, _params) when !at_alias_head =>
      let name =
        TPat.head_name_of(head)
        |> Option.map(~f=TyVar.written)
        |> Option.value(~default="?");
      ([Mark.TPatParamNotAtAliasHead(name)], None);
    | Param(head, params) =>
      switch (TPat.head_name_of(head)) {
      | Some(name) when Ctx.is_base_typ(name) => (
          [TPatShadowsType(TyVar.written(name), BaseTyp)],
          None,
        )
      | Some(name) =>
        /* Prefer the caller-supplied kind over `of_param_count`,
           which counts only surface params and would miss any
           `TypAbs` tail in the body. */
        let kind =
          switch (alias_kind) {
          | Some(k) => k
          | None => TypKind.of_param_count(List.length(params))
          };
        (
          [],
          Some(
            Message.TypeAlias({
              name: TyVar.written(name),
              kind,
              definition: alias_def,
            }),
          ),
        );
      | None =>
        switch (TPat.unwrap_parens(head).term) {
        /* marked itself */
        | Invalid(_)
        | MultiHole(_) => ([], Some(Message.Default))
        | Var(_)
        | Param(_)
        | Tuple(_)
        | Parens(_)
        | EmptyHole => ([TPatNotAVar(Other)], None)
        }
      }
    | Tuple(_) => ([], Some(Message.Default))
    | Invalid(_)
    | MultiHole(_) when !at_alias_head => (
        [TPatNotAVar(NotAParameter)],
        None,
      )
    | Invalid(_) => ([TPatNotAVar(NotCapitalized)], None)
    | MultiHole(_) => ([TPatNotAVar(Other)], None)
    };
  let add = m => {
    let st = status_for_node(utpat);
    let info: Info.tpat = {
      cls: Cls.TPat(TPat.cls_of_term(utpat.term)),
      ancestors,
      marks: fst(st),
      message: Option.map(~f=x => Message.TPatOk(x), snd(st)),
      warnings,
      ctx,
      user_term: utpat,
      ana_slicer: Slicer.Made,
    };
    (info, Written.put(pending, ids, InfoTPat(info), m));
  };
  let ancestors_inclusive = [TPat.rep_id(utpat)] @ ancestors;
  let ancestors = (); // Deliberately shadowed so there's no risk of using it by mistake
  let _ = ancestors;
  switch (term) {
  /* Whatever the form: only this node's info can be read (see
     any_to_info_map). */
  | _ when only_type => add(m)
  | MultiHole(tms) =>
    let (_, _, m) =
      multi(
        ~only_type,
        ~ctx,
        ~ancestors=ancestors_inclusive,
        Written.publish(pending, m),
        tms,
      );
    add(m);
  | Invalid(_)
  | EmptyHole
  | Var(_) => add(m)
  | Param(head, params) =>
    /* The head is a sibling AST node with its own tile id, and names the
       alias, so it is an alias head too, of the alias's kind. Not a head that
       has parameters itself: `type T(a)(b) = …` binds only `b`, so the inner
       list is marked. Only `abs` writes a curried type function. */
    let head_is_name =
      switch (TPat.unwrap_parens(head).term) {
      | Param(_) => false
      | Var(_)
      | Tuple(_)
      | Parens(_)
      | Invalid(_)
      | EmptyHole
      | MultiHole(_) => true
      };
    let head_kind =
      switch (alias_kind) {
      | Some(kind) => kind
      | None => TypKind.of_param_count(List.length(params))
      };
    let m =
      utpat_to_info_map(
        ~pending,
        ~only_type,
        ~at_alias_head=at_alias_head && head_is_name,
        ~alias_kind=head_kind,
        ~ctx,
        ~ancestors=ancestors_inclusive,
        head,
        m,
      )
      |> snd;
    let param_ctx =
      List.fold_left(
        ~f=
          (ctx, param) =>
            switch (TPat.tyvar_of_utpat(param)) {
            | Some(name) =>
              Ctx.extend_tvar(
                ctx,
                {
                  name,
                  in_term: name,
                  id: TPat.rep_id(param),
                  written_at: TPat.place_of_name(param),
                  kind: Abstract,
                  typ_kind: TypKind.Type,
                },
              )
            | None => ctx
            },
        ~init=ctx,
        params,
      );
    let duplicate_binders = TPat.duplicate_binders(params);
    let m =
      List.fold_left(
        ~f=
          (m, param) =>
            utpat_to_info_map(
              ~pending,
              ~only_type,
              ~ctx=param_ctx,
              ~ancestors=ancestors_inclusive,
              ~duplicate_binders,
              param,
              m,
            )
            |> snd,
        ~init=m,
        params,
      );
    add(m);
  | Tuple(tps) =>
    /* `Tuple` is a binder list for `Poly`/`TypFun`/`TypAbs`/`Rec`.
       Each element is a single binder; recurse with each extending
       a local tvar context so siblings see each other as abstract
       type parameters. */
    let elt_ctx =
      List.fold_left(
        ~f=
          (ctx, tp) =>
            switch (TPat.tyvar_of_utpat(tp)) {
            | Some(name) =>
              Ctx.extend_tvar(
                ctx,
                {
                  name,
                  in_term: name,
                  id: TPat.rep_id(tp),
                  written_at: TPat.place_of_name(tp),
                  kind: Abstract,
                  typ_kind: TypKind.Type,
                },
              )
            | None => ctx
            },
        ~init=ctx,
        tps,
      );
    let duplicate_binders = TPat.duplicate_binders(tps);
    let m =
      List.fold_left(
        ~f=
          (m, tp) =>
            utpat_to_info_map(
              ~pending,
              ~only_type,
              ~ctx=elt_ctx,
              ~ancestors=ancestors_inclusive,
              ~duplicate_binders,
              tp,
              m,
            )
            |> snd,
        ~init=m,
        tps,
      );
    add(m);
  | Parens(inner) =>
    /* `Parens` is transparent — propagate `at_alias_head` and `alias_kind`
       so e.g. `type (T(a)) = …` recognizes the inner `T(a)` as an alias
       head with the right kind. */
    let m =
      utpat_to_info_map(
        ~pending,
        ~only_type,
        ~at_alias_head,
        ~alias_kind?,
        ~ctx,
        ~ancestors=ancestors_inclusive,
        ~duplicate_binders,
        inner,
        m,
      )
      |> snd;
    add(m);
  };
}
and variant_to_info_map =
    (
      ~only_type,
      ~ctx,
      ~ancestors,
      ~seen,
      ~ty_sum,
      (m, ctrs),
      uty: ConstructorMap.variant(Typ.t),
    ) => {
  open TypExpectation;
  let go = (~ancestors=ancestors, expects) =>
    record_type(~only_type, ~ctx, ~ancestors, ~expects, ~seen);
  switch (uty) {
  | BadEntry(uty) =>
    let m = go(VariantExpected(Unique, ty_sum), uty, m) |> snd;
    (m, ctrs);
  | Variant(ctr, ann, param) =>
    let m =
      go(
        ConstructorExpected(
          List.mem(ctrs, ctr, ~equal=String.equal) ? Duplicate : Unique,
          ty_sum,
        ),
        {
          term: Var(TyVar.of_written(ctr)),
          annotation: IdTagged.IdTag.mk_internal(ann.ids),
        },
        m,
      )
      |> snd;
    let m =
      switch (param) {
      | Some(param_ty) =>
        go(
          ~ancestors=List.take(ann.ids, 1) @ ancestors,
          TypeExpected,
          param_ty,
          m,
        )
        |> snd
      | None => m
      };
    (m, [ctr, ...ctrs]);
  };
}
and rul_to_info_map =
    (
      ~only_type,
      ~ctx,
      ~ancestors,
      ~probe_ids: Id.Map.t(unit)=Id.Map.empty,
      r: Rul.t,
      m: Map.t,
    )
    : (CoCtx.t, Any.t, Map.t) =>
  /* These are stranded rules. MakeTerm absorbs the others into Match. */
  switch (r.term) {
  | Rules(scrut, []) =>
    /* With no rule delimiters, only the scrutinee has syntax and an id.
       A synthetic multihole here would have no representative. */
    any_to_info_map(~only_type, ~ctx, ~ancestors, ~probe_ids, Exp(scrut), m)
  | Rules(scrut, rules) =>
    let tms =
      List.concat_map(rules, ~f=((p, e)) =>
        [Grammar.Pat(p), Grammar.Exp(e)]
      );
    any_to_info_map(
      ~only_type,
      ~ctx,
      ~ancestors,
      ~probe_ids,
      Exp({
        term: MultiHole([Exp(scrut), ...tms]),
        annotation: r.annotation,
      }),
      m,
    );
  | MultiHole(tms) =>
    let (co_ctxs, _, m) =
      multi(~only_type, ~ctx, ~ancestors, ~probe_ids, m, tms);
    (CoCtx.union(co_ctxs), Rul(r), m);
  | Invalid(_) => (CoCtx.empty, Rul(r), m)
  }
and mod_to_info_map =
    (
      ~only_type,
      ~ctx,
      ~ancestors,
      ~probe_ids: Id.Map.t(unit)=Id.Map.empty,
      m_term: Mod.t,
      m: Map.t,
    )
    : (CoCtx.t, Any.t, Map.t) => {
  /* NOTE: This function is only used for module parts that are not properly positioned in modules.
     Properly positioned module parts are handled in the module cases of exp_to_info_map. */
  let ids = IdTagged.ids(m_term);
  let cls = Cls.Mod(Mod.cls_of_term(m_term.term));
  let add_mod_info = m =>
    add_info(
      ids,
      InfoMod({
        id: IdTagged.rep_id(m_term),
        user_term: m_term,
        cls,
        sort: Mod,
        ctx,
        ancestors,
        slicer: Slicer.default(IdTagged.rep_id(m_term)),
        ana_slicer: Slicer.Made,
      }),
      m,
    );
  switch (m_term.term) {
  | Invalid(_)
  | EmptyHole => (CoCtx.empty, Mod(m_term), add_mod_info(m))
  | MultiHole(tms) =>
    let (co_ctxs, _, m) =
      multi(~only_type, ~ctx, ~ancestors, ~probe_ids, m, tms);
    (CoCtx.union(co_ctxs), Mod(m_term), add_mod_info(m));
  | ModLet(p, e) =>
    let (co_ctx_e, _, m) =
      any_to_info_map(~only_type, ~ctx, ~ancestors, ~probe_ids, Exp(e), m);
    let (_, _, m) =
      any_to_info_map(~only_type, ~ctx, ~ancestors, ~probe_ids, Pat(p), m);
    (co_ctx_e, Mod(m_term), add_mod_info(m));
  | ModType(tp, t) =>
    let m = type_item_to_info_map(~only_type, ~ctx, ~ancestors, tp, t, m);
    (CoCtx.empty, Mod(m_term), add_mod_info(m));
  | ModExp(e) =>
    let (co_ctx, _, m) =
      any_to_info_map(~only_type, ~ctx, ~ancestors, ~probe_ids, Exp(e), m);
    (co_ctx, Mod(m_term), add_mod_info(m));
  | ModuleMod(mp, e) =>
    let (_, _, m) =
      any_to_info_map(~only_type, ~ctx, ~ancestors, ~probe_ids, MPat(mp), m);
    let (co_ctx, _, m) =
      any_to_info_map(~only_type, ~ctx, ~ancestors, ~probe_ids, Exp(e), m);
    (co_ctx, Mod(m_term), add_mod_info(m));
  };
}
/* The item `type tp = t` of a signature, or of a module that is not properly
   positioned: a type declaration. Its name may be a renaming, if it shadows
   one (Typ.resolve_vars), and is shown as written. */
and type_item_to_info_map =
    (~only_type, ~ctx, ~ancestors, tp: TPat.t, t: Typ.t, m: Map.t): Map.t => {
  let decl = TypeDecl.resolve(ctx, tp, t);
  let tp = TPat.to_written(tp);
  switch (decl) {
  | Some(decl) when !Ctx.is_base_typ(decl.written) =>
    type_decl_to_info_map(~only_type, ~ctx, ~ancestors, tp, decl, m)
  | Some(_)
  | None =>
    let (_, m) =
      utpat_to_info_map(
        ~only_type,
        ~at_alias_head=true,
        ~ctx,
        ~ancestors,
        tp,
        m,
      );
    utyp_to_info_map(
      ~only_type,
      ~ctx,
      ~ancestors,
      ~expects=TypExpectation.AnyKindExpected,
      t,
      m,
    )
    |> snd;
  };
}
and sig_to_info_map =
    (
      ~only_type,
      ~ctx,
      ~ancestors,
      ~probe_ids: Id.Map.t(unit)=Id.Map.empty,
      s_term: Sig.t,
      m: Map.t,
    )
    : (CoCtx.t, Any.t, Map.t) => {
  /* ctx is where the item is written: in a signature, the type members
     before it are in scope. */
  let ids = IdTagged.ids(s_term);
  let cls = Cls.Sig(Sig.cls_of_term(s_term.term));
  let add_sig_info = (~marks=[], m) =>
    add_info(
      ids,
      InfoSig({
        id: IdTagged.rep_id(s_term),
        user_term: s_term,
        cls,
        sort: Sig,
        marks,
        ctx,
        ancestors,
        ana_slicer: Slicer.Made,
      }),
      m,
    );
  let ancestors = [IdTagged.rep_id(s_term), ...ancestors];
  switch (s_term.term) {
  | Invalid(token) => (
      CoCtx.empty,
      Sig(s_term),
      add_sig_info(~marks=[BadToken(token)], m),
    )
  | EmptyHole => (CoCtx.empty, Sig(s_term), add_sig_info(m))
  | MultiHole(tms) =>
    let (co_ctxs, _, m) =
      multi(~only_type, ~ctx, ~ancestors, ~probe_ids, m, tms);
    /* Mark what stands beside an item, e.g. `B : T` in `module A B : T`.
       The item keeps its own marks. */
    let mark = (tm: Any.t): Mark.t =>
      switch (tm) {
      | Typ(_) => TypParseFailure
      | TPat(_) => TPatNotAVar(Other)
      | Exp(_)
      | Pat(_)
      | Rul(_)
      | Mod(_)
      | Sig(_)
      | Hyp(_)
      | MPat(_)
      | Label(_)
      | Drv(_)
      | Any () => IsMulti
      };
    let m =
      List.fold(tms, ~init=m, ~f=(m, tm) =>
        append_mark_any(m, tm, [mark(tm)])
      );
    (CoCtx.union(co_ctxs), Sig(s_term), add_sig_info(m));
  | SigLet(p) =>
    let hole_co_ctx =
      CoCtx.singleton(
        "$hole",
        IdTagged.rep_id(s_term),
        Unknown(Internal) |> Typ.temp,
      );
    /* A signature needs a single name where a value binding could use any
       pattern. What is no pattern yet has its own error, or is a hole. */
    let name = Pat.unannotated(p);
    let not_a_name =
      switch (name.term) {
      | Var(_)
      | EmptyHole
      | Invalid(_)
      | MultiHole(_) => false
      | Wild
      | Atom(_)
      | ListLit(_)
      | Constructor(_)
      | Cons(_)
      | Tuple(_)
      | LabelLit(_)
      | Ap(_)
      /* Not reached: unannotated has gone through them. */
      | Parens(_)
      | Projector(_)
      | Asc(_) => true
      };
    let (_, _, m) =
      upat_to_info_map(
        ~only_type,
        ~is_synswitch=false,
        ~not_a_name,
        ~co_ctx=hole_co_ctx,
        ~ancestors,
        ~ctx,
        ~probe_ids,
        p,
        m,
      );
    /* This is its one error, beside those of its parts and its annotation. */
    let m = not_a_name ? set_marks_pat(m, name, [ExpectedSignatureName]) : m;
    (CoCtx.empty, Sig(s_term), add_sig_info(m));
  | SigType(tp, t) =>
    let m = type_item_to_info_map(~only_type, ~ctx, ~ancestors, tp, t, m);
    (CoCtx.empty, Sig(s_term), add_sig_info(m));
  | SigModule(mp) =>
    let (_, _, m) =
      any_to_info_map(~only_type, ~ctx, ~ancestors, ~probe_ids, MPat(mp), m);
    (CoCtx.empty, Sig(s_term), add_sig_info(m));
  };
}
/* A module's name, with its type or without, is checked as the pattern it is
   (MPat.to_pat), and shown as a module's name, with that pattern's marks. */
and mpat_to_info_map =
    (
      ~only_type,
      ~ctx,
      ~ancestors,
      ~probe_ids: Id.Map.t(unit)=Id.Map.empty,
      mp_term: MPat.t,
      m: Map.t,
    )
    : (CoCtx.t, Any.t, Map.t) => {
  let (_, _, m) =
    upat_to_info_map(
      ~only_type,
      ~is_synswitch=false,
      ~co_ctx=
        CoCtx.singleton(
          "$hole",
          IdTagged.rep_id(mp_term),
          Unknown(Internal) |> Typ.temp,
        ),
      ~ancestors,
      ~ctx,
      ~probe_ids,
      MPat.to_pat(mp_term),
      m,
    );
  let rec show_as_name = (~ancestors, mp: MPat.t, m) => {
    let m =
      switch (mp.term) {
      | Asc(inner, _) =>
        show_as_name(
          ~ancestors=[IdTagged.rep_id(mp), ...ancestors],
          inner,
          m,
        )
      | Invalid(_)
      | EmptyHole
      | MultiHole(_)
      | Var(_) => m
      };
    add_info(
      IdTagged.ids(mp),
      InfoMPat({
        id: IdTagged.rep_id(mp),
        user_term: mp,
        cls: MPat(MPat.cls_of_term(mp.term)),
        sort: MPat,
        ctx,
        ancestors,
        marks:
          Id.Map.find(m, IdTagged.rep_id(mp))
          |> Option.value_map(~default=[], ~f=Info.marks_of),
        ana_slicer: Slicer.Made,
      }),
      m,
    );
  };
  (CoCtx.empty, MPat(mp_term), show_as_name(~ancestors, mp_term, m));
}
/* The label of a tuple's entry, with the error that only its tuple can see
   (LabeledTupleStaticsHelpers.check_label) */
and entry_label_to_info_map =
    (
      ~only_type,
      ~pending: Written.t=ref(None),
      ~ctx,
      ~ancestors,
      ~probe_ids: Id.Map.t(unit)=Id.Map.empty,
      ~expected_labels,
      ~is_repeated,
      l: Label.t,
      m: Map.t,
    )
    : (CoCtx.t, Label.t, Map.t) =>
  label_to_info_map(
    ~pending,
    ~only_type,
    ~ctx,
    ~ancestors,
    ~probe_ids,
    ~marks=
      LabeledTupleStaticsHelpers.check_label(
        ~expected_labels,
        ~is_repeated,
        l,
      ),
    l,
    m,
  )
/* ~marks are the errors only the label's context can see, like a label
   the analyzed type doesn't have */
and label_to_info_map =
    (
      ~only_type,
      ~pending: Written.t=ref(None),
      ~ctx,
      ~ancestors,
      ~probe_ids: Id.Map.t(unit)=Id.Map.empty,
      ~marks as context_marks: list(Mark.t)=[],
      ~dot_labels: list(string)=[],
      ~labels_to_apply: list(string)=[],
      l: Label.t,
      m: Map.t,
    )
    : (CoCtx.t, Label.t, Map.t) => {
  let (co_ctx, l_elab, marks, m): (CoCtx.t, Label.t, list(Mark.t), Map.t) =
    switch (l.term) {
    | Label(_)
    | ExplicitNonlabel
    | EmptyHole => (CoCtx.empty, l, [], m)
    | Invalid(token) => (CoCtx.empty, l, [BadToken(token)], m)
    | MultiHole(_) when only_type => (CoCtx.empty, l, [IsMulti], m)
    | MultiHole(tms) =>
      /* A malformed label stays one, around its terms' elaborations. */
      let (co_ctxs, tms_elab, m) =
        multi(
          ~only_type,
          ~ctx,
          ~ancestors=[Label.rep_id(l), ...ancestors],
          ~probe_ids,
          Written.publish(pending, m),
          tms,
        );
      /* A term where a label belongs, e.g. `x + y` left of `=`, is marked
         on its own tiles */
      let m =
        List.fold(tms, ~init=m, ~f=(m, tm) =>
          append_mark_any(m, tm, [BadLabel(tm)])
        );
      (
        CoCtx.union(co_ctxs),
        {
          ...l,
          term: MultiHole(tms_elab),
        },
        [IsMulti],
        m,
      );
    };
  let info =
    Info.InfoLabel({
      user_term: l,
      cls: Label(Label.cls_of_term(l.term)),
      ctx,
      ancestors,
      marks: marks @ context_marks,
      dot_labels,
      labels_to_apply,
    });
  switch (l.term) {
  /* The multihole shares the ids of the term it holds, whose info owns
     those tiles and carries the BadLabel */
  | MultiHole(_) => (
      co_ctx,
      l_elab,
      add_missing_info(IdTagged.ids(l), info, m),
    )
  | Label(_)
  | ExplicitNonlabel
  | EmptyHole
  | Invalid(_) => (
      co_ctx,
      l_elab,
      Written.put(pending, IdTagged.ids(l), info, m),
    )
  };
}
and hyp_to_info_map =
    (
      ~only_type,
      ~ctx,
      ~ancestors,
      ~probe_ids: Id.Map.t(unit)=Id.Map.empty,
      h: Hyp.t,
      m: Map.t,
    )
    : (CoCtx.t, Hyp.t, Map.t) => {
  /* A misplaced pattern can carry an annotation. Keep its spelling for
     the editor and its resolved type in the elaboration. */
  let (co_ctx, elab, marks, m): (CoCtx.t, Hyp.t, list(Mark.t), Map.t) =
    switch (h.term) {
    | EmptyHole
    | Var(_) => (CoCtx.empty, h, [], m)
    | Invalid(token) => (CoCtx.empty, h, [BadToken(token)], m)
    | MultiHole(tms) =>
      let (co_ctxs, tms_elab, m) =
        multi(
          ~only_type,
          ~ctx,
          ~ancestors=[Hyp.rep_id(h), ...ancestors],
          ~probe_ids,
          m,
          tms,
        );
      (
        CoCtx.union(co_ctxs),
        {
          ...h,
          term: MultiHole(tms_elab),
        },
        /* The info below takes the place of the pattern's own, as the two
           share their ids. What is no pattern yet keeps its own error, or is
           a hole. */
        Hyp.is_unfinished(h)
          ? Map.lookup(Hyp.rep_id(h), m)
            |> Option.value_map(~default=[], ~f=Info.marks_of)
          : [ExpectedTheoremName],
        m,
      );
    };
  let info =
    Info.InfoHyp({
      id: Hyp.rep_id(h),
      user_term: h,
      cls: Hyp(Hyp.cls_of_term(h.term)),
      ctx,
      ancestors,
      marks,
    });
  (co_ctx, elab, add_info(IdTagged.ids(h), info, m));
};

/* Only a rule knows that what it goes to is applied, or reads what its binders
   have. */
let uexp_to_info_map =
  uexp_to_info_map(~is_ap_head=false, ~reads_binders=false);

/* Outside of a let's passes, every info is wanted. The other arguments say
   where in a rule a pattern stands: outside, it stands on its own. */
let upat_to_info_map =
  upat_to_info_map(
    ~only_type=false,
    ~under_ascription=false,
    ~is_of_value=false,
    ~is_ap_head=false,
    ~cast_variables=false,
    ~not_a_name=false,
    ~probe_ids=Id.Map.empty,
    ~warn_unused=true,
    ~refine_lists=true,
  );
let utyp_to_info_map = utyp_to_info_map(~only_type=false);

let mk_uncached = ((ana, ctx, e, probe_ids)) => {
  /* A type from outside names bindings as a program would. */
  let ana = Typ.resolve_vars(ctx, ana);
  let (_, elab, m) =
    uexp_to_info_map(~ana, ~ctx, ~ancestors=[], ~probe_ids, e, Id.Map.empty);
  /* Some syntax nodes carry multiple equivalent ids (e.g. shard ids).
     Ensure they all resolve to the same info entry for cursor features. */
  let m_ref = ref(m);
  Exp.each_tag(
    ({ ids, _ }) =>
      switch (ids) {
      | []
      | [_] => ()
      | [_, _, ..._] =>
        List.find_map(ids, ~f=Id.Map.find(m_ref^))
        |> Option.iter(~f=info =>
             m_ref := add_missing_info(ids, info, m_ref^)
           )
      },
    e,
  );
  (Map.settle_ana_slicers(m_ref^), elab);
};

/* Polymorphic compare and hash take 0.0 and -0.0 as equal, so a key holding
   a zero float literal (in `ana`, `ctx` or `e`) must also be told apart by
   `FloatLitBits.of_key`, the bits of every float literal: else an
   id-preserving edit 0.0 -> -0.0 (in the program, or in a hole or
   context binding) would hit the cache and return the old elaboration.

   `of_key` walks the whole key, builtins ctx included, so running it on
   every call made each memo hit cost a walk (a caret move re-running
   statics on an unchanged program went from a hash and a compare to a full
   traversal). So there is one cache, keyed on the plain polymorphic key,
   and the walk runs once, on a miss, to record whether the key holds a
   zero literal at all. Only zero presence needs to agree across
   compare-equal keys: equal keys have float literals at the same positions,
   polymorphic compare tells those floats apart unless both are zeros or
   both NaNs, and `FloatUtil.bits` takes every NaN as one. (Only zero
   presence is claimed to agree, not the collected bit lists: compare-equal
   keys can collect different lists when their closure environments are
   shared differently.) So a zero-free key's cached
   result is right for every equal key, and a hit is a single lookup with
   no walk. A key with a zero literal stores the bits it was computed under
   with its result, and each call walks the key and reuses the result only
   if its bits are equal, else recomputes and replaces it. The cache holds
   at most one result per key class, so the total stays within the bounds
   below. */
type float_key =
  | NoSignedZero(Map.t, Exp.t)
  | SignedZero(ref((FloatLitBits.t, Map.t, Exp.t)));

let bits_equal = (a: FloatLitBits.t, b: FloatLitBits.t) =>
  List.equal(Int64.equal, a.bits, b.bits)
  && List.equal(Int.equal, a.envs, b.envs);

/* Set by `by_key` on a miss, only when the key holds a zero literal, so `mk`
   knows its cell is fresh (comparing it with the bits it was just computed
   under would be vacuous). Set after `mk_uncached` returns (which may
   re-enter `mk`), and reset to `false` by `mk` before `by_key` and when it
   consumes the flag. */
let missed = ref(false);

/* Give each tuple component its own hash budget: the default hash exhausts
   its budget on [ana] and [ctx] before reaching [e], putting every program
   under the same context in one bucket.

   An entry holds the info map of a whole program, some megabytes for a large
   one, and every edit makes a new program: so few are kept, the large ones
   apart: enough for the cells of an exercise, which are all asked for at
   every key. */
let by_key =
  BoundedMemo.by_size(
    ~hash=
      ((ana, ctx, e, probe_ids)) =>
        Stdlib.Hashtbl.(
          hash((hash(ana), hash(ctx), hash(e), hash(probe_ids)))
        ),
    ~small=64,
    ~large=16,
    ~is_large=
      (_, result) => {
        let m =
          switch (result) {
          | NoSignedZero(m, _) => m
          | SignedZero(cell) =>
            let (_, m, _) = cell^;
            m;
          };
        Id.Map.length(m) > 500;
      },
    ((ana, ctx, e, probe_ids)) => {
      let bits = FloatLitBits.of_key(~ana, ~ctx, e);
      let (m, elab) = mk_uncached((ana, ctx, e, probe_ids));
      FloatLitBits.has_signed_zero(bits)
        ? {
          missed := true;
          SignedZero(ref((bits, m, elab)));
        }
        : NoSignedZero(m, elab);
    },
  );

let mk =
    (
      ~ana=Typ.temp(Unknown(SynSwitch)),
      ~probe_ids=Id.Map.empty,
      core: CoreSettings.t,
      ctx,
      exp,
    ) =>
  core.statics
    ? switch (
        {
          missed := false;
          by_key((ana, ctx, exp, probe_ids));
        }
      ) {
      | NoSignedZero(m, elab) => (m, elab)
      | SignedZero(cell) =>
        let (cached_bits, m, elab) = cell^;
        missed^
          /* Just computed under this key's own bits. */
          ? {
            missed := false;
            (m, elab);
          }
          : {
            let bits = FloatLitBits.of_key(~ana, ~ctx, exp);
            if (bits_equal(bits, cached_bits)) {
              (m, elab);
            } else {
              let (m, elab) = mk_uncached((ana, ctx, exp, probe_ids));
              cell := (bits, m, elab);
              (m, elab);
            };
          };
      }
    : (Id.Map.empty, Exp.fresh(Tuple([])));
