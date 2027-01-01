/* Helpers for checking a module body (Statics' `Module` arm): what a
   signature expects of its items, what the body exports, and how the two
   compare. Signature types are closed (TypeDecl.close). */

/* Only a tuple field names a value. A list column computes a new list. */
let is_module_dot = (m, id) =>
  switch (StaticsBase.Map.lookup_exp(id, m)) {
  | Some({ cls: Exp(ModuleProjection), _ }) => true
  | Some({
      cls: Exp(TupleProjection),
      user_term: { term: Dot(receiver, _), _ },
      _,
    }) =>
    switch (StaticsBase.Map.lookup_exp(Exp.rep_id(receiver), m)) {
    | Some({ ctx, elab_syn_ty, _ }) =>
      switch (Typ.view(ctx, elab_syn_ty)) {
      | List(_) => false
      | _ => true
      }
    | None => true
    }
  | _ => false
  };

type path_expression = {
  ctx: Ctx.t,
  exp: Exp.t,
  no_paths: list(Typ.t),
  unstable: StaticsBase.Map.t => list(Typ.t),
};

/* Check calls with the expression rule. Keep every occurrence id, so
   a mismatch belongs to the argument, including inside a nested call.
   A seal creates a new owner, even if the sealed module has a name. */
let as_expression = (ctx, path: Typ.t) => {
  let dots = ref([]);
  /* In a normalized path such as f(a.i).T the call and its argument
     can both have the temporary id. Give the dot a place of its own
     or the call overwrites the entry that invalid_dot reads. */
  let dot = p => {
    let p = Grammar.typ(IdTagged.replace_temp(Grammar.written(p)));
    dots := [p, ...dots^];
    p;
  };
  /* Neither may be in a stable path, and the rest is still checked: a view that
     hides members, which is checked in its place, and what is no path, for which
     a hole stands. */
  let hiding = ref([]);
  let view = (p: Typ.t) => {
    switch (Typ.written_term(p)) {
    | Path(Narrow(_, t))
        when Typ.hides_members(ctx, TypeDecl.close(ctx, t)) =>
      hiding := [p, ...hiding^]
    /* The view hides nothing, or [p] is no view. */
    | _ => ()
    };
    p;
  };
  let no_paths = ref([]);
  let other = (p: Typ.t) =>
    if (phys_equal(p, path)) {
      Error(p);
    } else {
      no_paths := [p, ...no_paths^];
      Ok(
        {
          annotation: Grammar.written(p).annotation,
          term: EmptyHole,
        }: Exp.t,
      );
    };
  /* After a module has stepped, an earlier item binds a path root
     only. Make it available to the expression checker just for this
     path, including a call's argument as well as its function. */
  let in_path = ref(ctx);
  let root = x => {
    let written = TyVar.written(x);
    switch (TyVar.site(x)) {
    | Some(PathRoot(id)) =>
      Option.iter(Ctx.lookup_var_named(ctx, x), ~f=v =>
        in_path :=
          Ctx.extend(
            in_path^,
            VarEntry({
              ...v,
              name: TyVar.at(written, Binder(id)),
              known: Known.at(Typ.temp(Var(x))),
            }),
          )
      )
    | _ => ()
    };
    written;
  };
  TypWalk.as_expression(~root, ~dot, ~view, ~other, path)
  |> Result.map(~f=exp =>
       {
         ctx: in_path^,
         exp,
         no_paths: no_paths^,
         unstable: m =>
           hiding^
           @ Option.to_list(
               List.find(dots^, ~f=t => !is_module_dot(m, Typ.rep_id(t))),
             ),
       }
     );
};

let root_co_ctx = (ctx: Ctx.t, ~id: Id.t, x: TyVar.t): CoCtx.t =>
  switch (Ctx.lookup_var_named(ctx, x)) {
  | Some({ name, _ })
      when Option.is_some(Ctx.lookup_var(ctx, TyVar.written(name))) =>
    CoCtx.singleton(TyVar.written(x), id, Unknown(Internal) |> Typ.temp)
  | Some(_)
  | None => CoCtx.empty
  };

/* Visit items from the right, and names within an item from the left.
   Each label is exported once. Keep the binder alongside its label so
   rechecking after substitution uses exactly the same exports. */
type exported = {
  values: list((Var.t, Var.t)),
  type_: option(Var.t),
};

let exported_names = (items: list(Mod.t)) => {
  module Index = Stdlib.Hashtbl;
  let seen = Index.create(List.length(items));
  let first = key =>
    if (Index.mem(seen, key)) {
      false;
    } else {
      Index.add(seen, key, ());
      true;
    };
  List.fold_right(
    items,
    ~init=[],
    ~f=(item: Mod.t, rest) => {
      let values =
        List.filter_map(
          Mod.bound_names(item),
          ~f=name => {
            let label = Mod.label(item, name);
            Option.some_if(first(Grammar.ValueRoot(label)), (name, label));
          },
        );
      let type_ =
        switch (item.term) {
        | ModType(tpat, _) =>
          TPat.head_name_of(tpat)
          |> Option.map(~f=TyVar.written)
          |> Option.filter(~f=name => first(Grammar.TypeRoot(name)))
        | _ => None
        };
      [
        (
          item,
          {
            values,
            type_,
          },
        ),
        ...rest,
      ];
    },
  );
};

/* An expectation on a binder pattern and the names it holds to it. */
type pat_expectation = {
  ty: Typ.t,
  names: list(Var.t),
};

/* Expectations on one component, met in order. One that does not meet the
   expectation so far is dropped with its names. Its members are
   checked separately at the binders. */
let meet_expectations =
    (~ctx: Ctx.t, es: list(option(pat_expectation)))
    : option(pat_expectation) =>
  List.fold_left(
    ~f=
      (acc, e) =>
        switch (acc, e) {
        | (None, e) => e
        | (acc, None) => acc
        | (Some(acc), Some(e)) =>
          switch (Typ.meet(ctx, acc.ty, e.ty)) {
          | Some(ty) =>
            Some({
              ty,
              names: acc.names @ e.names,
            })
          | None => Some(acc)
          }
        },
    ~init=None,
    es,
  );

let rec annotated_names = (pat: Pat.t): list(Var.t) =>
  switch (pat.term) {
  | Asc(p, _) => Pat.bound_vars(p)
  | Parens(p)
  | Projector(_, p) => annotated_names(p)
  | Tuple(ps) =>
    List.concat_map(ps, ~f=p => annotated_names(TupleEntry.value(p)))
  /* As in expected_pat_type, the others are checked at their names. */
  | Var(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | Wild
  | Atom(_)
  | ListLit(_)
  | Constructor(_)
  | Cons(_)
  | Ap(_)
  | Qualified(_)
  | LabelLit(_)
  | TypeParams(_) => []
  };

/* The expectation on a binder pattern, assembled from the signature's
   expectations on the names it binds: none when it binds none of them. A
   component the signature says nothing about is left to synthesis. */
let rec expected_pat_type =
        (~ctx: Ctx.t, expected: list(Sig.member), pat: Pat.t)
        : option(pat_expectation) => {
  let go = expected_pat_type(~ctx, expected);
  let list_of = (e: pat_expectation) => {
    ...e,
    ty: List(e.ty) |> Typ.temp,
  };
  switch (pat.term) {
  | Var(x) =>
    Sig.find_value(expected, x)
    |> Option.map(~f=ty =>
         {
           ty,
           names: [x],
         }
       )
  | Asc(p, _)
  | Parens(p)
  | Projector(_, p) => go(p)
  | Tuple(ps) =>
    let es = List.map(~f=p => go(TupleEntry.value(p)), ps);
    List.exists(~f=Option.is_some, es)
      ? Some({
          ty:
            Prod(
              List.map2_exn(
                ps,
                es,
                ~f=(p, e): TupleEntry.t(Typ.t) => {
                  let ty =
                    Option.value_map(
                      e,
                      ~default=Unknown(SynSwitch) |> Typ.temp,
                      ~f=(e: pat_expectation) =>
                      e.ty
                    );
                  switch (p) {
                  | Labeled(_, l, _) =>
                    Labeled(IdTagged.IdTag.temp(), Label.for_type(l), ty)
                  /* The signature fixes the member's type, but a variable
                     without a label can still take the definition's. */
                  | Unlabeled(p) when Option.is_some(Pat.is_var(p)) =>
                    let id =
                      Id.derive_implicit(~salt="open-label", Pat.rep_id(p));
                    let label =
                      IdTagged.mk_internal([id], EmptyHole: Label.term);
                    Labeled(IdTagged.IdTag.temp(), label, ty);
                  | Unlabeled(_) => Unlabeled(ty)
                  };
                },
              ),
            )
            |> Typ.temp,
          names:
            List.concat_map(
              ~f=
                Option.value_map(~default=[], ~f=(e: pat_expectation) =>
                  e.names
                ),
              es,
            ),
        })
      : None;
  | Cons(p1, p2) =>
    meet_expectations(~ctx, [Option.map(~f=list_of, go(p1)), go(p2)])
  | ListLit(ps) =>
    meet_expectations(
      ~ctx,
      List.map(~f=p => Option.map(~f=list_of, go(p)), ps),
    )
  | TypeParams(_)
  | Ap(_, _)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | Wild
  | Atom(_)
  | Qualified(_)
  | Constructor(_)
  | LabelLit(_) => None
  };
};

/* The analyzed signature's items the module does not define. */
let missing_items =
    (~ana_items: list(Sig.t), have: list(Sig.t)): list(Sig.t) => {
  let have = Sig.members(have);
  ana_items
  |> List.filter(~f=item =>
       switch (Sig.member_of_item(item)) {
       | Some(Val(x, _)) => Option.is_none(Sig.find_value(have, x))
       | Some(TypeManifest(t, _) | TypeAbstract(t, _)) =>
         !Sig.has_type(have, t)
       | None => false
       }
     );
};

/* A signature leaves the members that it declares or a hole can
   declare. Read an item on its own if it mentions a member left out
   or one of [narrowed]. */
let left_in =
    (~ctx, ~want, ~keeps: Sig.holes, ~narrowed, have: list(Sig.t))
    : list(Sig.t) => {
  let declared = m => Sig.covers_member(keeps, m) || Sig.contains(want, m);
  let stays = ({ root, _ }: Grammar.member_ref) =>
    switch (root) {
    | TypeRoot(t) => keeps.types || Sig.has_type(want, t)
    | ValueRoot(x) =>
      (keeps.values || Option.is_some(Sig.find_value(want, x)))
      && !Map.mem(narrowed, x)
    };
  let mentions_only_what_stays = item => {
    let only = ref(true);
    ignore(
      Sig.map_typ(
        Typ.map_member_refs(~f=(member, ty) => {
          only := only^ && stays(member);
          ty;
        }),
        item,
      ),
    );
    only^;
  };
  List.map2_exn(
    have,
    Typ.resolved_items(~ctx, Closed(ClosedSig.of_items(have))),
    ~f=(item, read) =>
    mentions_only_what_stays(item) ? item : read
  )
  |> List.filter(~f=item =>
       Option.exists(Sig.member_of_item(item), ~f=declared)
     );
};

/* Narrowing and the cast that implements it follow the same finite
   signature. Leave recursive references folded in its members. */
let sig_inside = (ctx, ty) =>
  switch (Typ.written_term(Typ.folded_head(ctx, ty))) {
  | Sig(s) => Some(s)
  | _ => None
  };

let fits = (~seal, ~holes=Sig.no_holes, ctx, ~known=Known.nothing, ~ana, ty) =>
  /* A module that is gone is none that a type can name. */
  Compare.fits(
    ~seal,
    ~holes,
    ctx,
    {
      ...known,
      at: Path.here(ctx, known),
    },
    ty,
    ana,
  )
  |> fst;

/* [f] of each entry's type with the other's and its fit. */
let map_entries = (~f, ctx, fits, ~ana, ty) =>
  switch (Typ.view(ctx, ty), Typ.view(ctx, ana)) {
  | (Prod(xs), Prod(ys)) =>
    Prod(
      List.map3_exn(fits, xs, ys, ~f=(fit, x, y) =>
        TupleEntry.map(f(fit, ~ana=TupleEntry.value(y)), x)
      ),
    )
    |> Typ.temp
  | _ => ty
  };

/* Whether these members declare a type at this path through submodules:
   each leading segment names a module, and the last names a type. */
let rec declares_type = (ctx, members, names) =>
  switch (names) {
  | [] => false
  | [x] => Sig.has_type(members, x)
  | [m, ...names] =>
    switch (Option.bind(Sig.find_value(members, m), ~f=Typ.head_sig(ctx))) {
    | Some(s) => declares_type(ctx, Typ.sig_members(~ctx, s), names)
    | None => false
    }
  };

let rec at_expected =
        (~keep_definitions, ~self=?, ctx, fit: Compare.fit, ~ana, ty) =>
  switch (fit) {
  | As_it_is
  | Misfit
  | Undecided => ty
  | Entries(fits) =>
    map_entries(
      ~f=
        (fit, ~ana, ty) =>
          at_expected(~keep_definitions, ctx, fit, ~ana, ty),
      ctx,
      fits,
      ~ana,
      ty,
    )
  | Members({ values, _ }) =>
    switch (Typ.head_sig(ctx, ana), Typ.head_sig(ctx, ty)) {
    | (Some(declared), Some(own)) =>
      let own_items = Sig.items(own);
      let given = Typ.sig_members(~ctx, own);
      let at_path = lazy(Typ.sig_members(~ctx, ~self?, own));
      let expected = Typ.sig_members(~ctx, declared);
      /* What the module has for a member, by the names that the signature has
         too; else read on its own; else by the path of the module. None if it is
         still hidden then. */
      let actual = find => {
        let names_what_stays = ty => {
          let stays = ref(true);
          ignore(
            Typ.map_dependencies(
              ty,
              ~f=(~out, ~call, names, ty) => {
                stays :=
                  stays^
                  && (out > 0 || !call && declares_type(ctx, expected, names));
                ty;
              },
            ),
          );
          stays^;
        };
        switch (
          Option.filter(find(Sig.members(own_items)), ~f=names_what_stays)
        ) {
        | Some(ty) => Some(ty)
        | None =>
          switch (find(given)) {
          | Some(ty) when Option.is_some(Typ.dependency(ty)) =>
            find(Lazy.force(at_path))
            |> Option.filter(~f=ty => Option.is_none(Typ.dependency(ty)))
          | found => found
          }
        };
      };
      /* The type that the module has, but at a type that is hidden now: there only
         what the signature leaves open is filled. */
      let refined = (written, find) =>
        switch (actual(find)) {
        | None => written
        | Some(ty) =>
          /* Read the declaration beside its siblings. A projection
             like P..x can stand for a hidden type there and look like
             an unknown when P is out of scope. */
          let declared = Option.value(find(expected), ~default=written);
          Typ.is_consistent(ctx, declared, ty)
            ? ty : Typ.refine_member(ctx, written, ty);
        };
      let item = (item: Sig.t) => {
        let at = f => Sig.map_typ(f, item);
        switch (Sig.member_of_item(item)) {
        | Some(Val(x, _)) =>
          switch (
            List.Assoc.find(values, x, ~equal=String.equal),
            Sig.find_value(given, x),
          ) {
          | (Some(As_it_is), Some(_)) =>
            at(refined(_, Sig.find_value(_, x)))
          | (Some(fit), Some(actual)) =>
            let ana =
              Option.value(
                Sig.find_value(expected, x),
                ~default=Typ.temp(Unknown(Internal)),
              );
            let self =
              Option.map(self, ~f=p =>
                Typ.project(~last=ModuleStep, p, [x])
              );
            let ty =
              at_expected(~keep_definitions, ~self?, ctx, fit, ~ana, actual);
            at(_ => ty);
          | (_, None)
          | (None, _) => item
          }
        | Some(TypeManifest(x, _)) =>
          at(refined(_, Sig.find_type_def(_, x)))
        | Some(TypeAbstract(_))
        | None => item
        };
      };
      let items = Sig.items(declared);
      let holes = Sig.holes(items);
      let others =
        List.filter(given, ~f=member =>
          Sig.covers_member(holes, member) && !Sig.contains(expected, member)
        )
        |> List.filter_map(~f=(member: Sig.member) =>
             switch (member) {
             | Val(x, _) =>
               actual(Sig.find_value(_, x))
               |> Option.map(~f=ty => Sig.Val(x, ty))
             | TypeManifest(x, _) =>
               actual(Sig.find_type_def(_, x))
               |> Option.map(~f=ty => Sig.TypeManifest(x, ty))
             | TypeAbstract(_) => Some(member)
             }
           )
        |> List.map(~f=Sig.item_of_member);
      let items =
        List.map(items, ~f=item)
        @ others
        |> Sig.realize(~by=(x, params) =>
             keep_definitions
               ? Sig.find_type_def(given, x)
                 |> Option.filter(~f=ty =>
                      TypKind.consistent(
                        Sig.hidden_kind(params),
                        Kinding.kind_of_typ(ctx, ty),
                      )
                    )
               : None
           );
      Typ.temp(Sig(Closed(ClosedSig.of_items(items))));
    | (Some(_), None)
    | (None, _) => ty
    }
  };

let rec at_odds = (~seal, ~self=?, ctx, fit: Compare.fit, ~ana, ty) =>
  switch (fit) {
  | As_it_is
  | Misfit
  | Undecided => ty
  | Entries(fits) =>
    map_entries(
      ~f=(fit, ~ana, ty) => at_odds(~seal, ctx, fit, ~ana, ty),
      ctx,
      fits,
      ~ana,
      ty,
    )
  | Members({ values, _ }) =>
    switch (Typ.head_sig(ctx, ana), Typ.head_sig(ctx, ty)) {
    | (Some(declared), Some(own)) =>
      let want = Typ.sig_members(~ctx, declared);
      let given = Typ.sig_members(~ctx, own);
      let narrowed =
        List.filter_map(values, ~f=((x, fit)) =>
          switch (fit, Sig.find_value(want, x), Sig.find_value(given, x)) {
          | (Members(_) | Entries(_), Some(ana), Some(ty)) =>
            let self =
              Option.map(self, ~f=p =>
                Typ.project(~last=ModuleStep, p, [x])
              );
            Some((x, at_odds(~seal, ~self?, ctx, fit, ~ana, ty)));
          | (As_it_is | Misfit | Undecided, _, _)
          | (_, None, _)
          | (_, _, None) => None
          }
        )
        |> String.Map.of_alist_exn;
      /* What it hides is its own, and that is why it is not what the signature
         says. */
      let named =
        Sig.realize(Sig.items(own), ~by=(x, _) =>
          Option.is_some(Sig.find_type_def(want, x))
            ? Option.map(self, ~f=p => Typ.project(p, [x])) : None
        );
      let items =
        (
          seal
            ? left_in(
                ~ctx,
                ~want,
                ~keeps=Sig.holes(Sig.items(declared)),
                ~narrowed,
                named,
              )
            : named
        )
        |> Sig.map_values(~f=(x, _) => Map.find(narrowed, x));
      Typ.temp(Sig(Closed(ClosedSig.of_items(items))));
    | (Some(_), None)
    | (None, _) => ty
    }
  };

let leave_out = (ctx: Ctx.t, ~kept: Typ.t, d: Exp.t, ty: Typ.t): Exp.t => {
  let rec cast = (~sig_of, ~kept, ty) =>
    switch (sig_of(kept), sig_of(ty)) {
    | (Some(kept), Some(s)) =>
      let own = Typ.sig_members(~ctx, s);
      let unchanged = ref([]);
      let items =
        Typ.resolved_items(~ctx, kept)
        |> Sig.map_values(~f=(x, kept) =>
             switch (Sig.find_value(own, x)) {
             | Some(ty) when !Typ.fast_equal(kept, ty) =>
               Some(cast(~sig_of=sig_inside(ctx), ~kept, ty))
             | Some(ty)
                 when
                   StaticsBase.holds_of_definitions(
                     ctx,
                     ~holds=Typ.knows_a_module,
                     ty,
                   ) =>
               unchanged := [x, ...unchanged^];
               None;
             | Some(_)
             /* assumed for a hole */
             | None => None
             }
           );
      Sig(Closed(ClosedSig.keeping(~unchanged=unchanged^, items)))
      |> Typ.temp;
    | (None, _)
    | (_, None) => kept
    };
  StaticsBase.ascribe(
    ctx,
    Some(cast(~sig_of=Typ.head_sig(ctx), ~kept, ty)),
    d,
    ty,
  );
};

/* The module's type under the signature it is checked against: each
   member [checked] against the signature on its item at the type
   [expected] gives it where the two disagree, that disagreement having
   been reported there; any other member at its own type, so the module as
   a whole reports the disagreement. The types are compared as read on their
   own. */
let sealed =
    (
      ~ctx: Ctx.t,
      ~expected: list(Sig.member),
      ~checked: list(Var.t),
      ~mismatched_types: list(Var.t),
      have: list(Sig.t),
    )
    : list(Sig.t) => {
  let checked = String.Set.of_list(checked);
  let mismatched_types = String.Set.of_list(mismatched_types);
  List.map2_exn(
    have,
    Typ.resolved_items(~ctx, Closed(ClosedSig.of_items(have))),
    ~f=(item, read) =>
    switch (Sig.member_of_item(read)) {
    | Some(Val(x, ty)) when Set.mem(checked, x) =>
      switch (Sig.find_value(expected, x)) {
      | Some(expected) =>
        /* An outer module may still need the parts that agree to decide
           whether this member fits either definition of an outer type. */
        let fixed = StaticsBase.refined_where_consistent(ctx, ty, expected);
        Typ.fast_equal(fixed, ty) ? item : Sig.map_typ(_ => fixed, item);
      | None => item
      }
    | Some(TypeManifest(name, _)) when Set.mem(mismatched_types, name) =>
      switch (Sig.lookup(expected, TypeRoot(name))) {
      | Manifest(expected) => Sig.map_typ(_ => expected, item)
      | Abstract(_, _, params) =>
        /* A wrong kind has already been marked at the definition.
           Check the other members at the required arity. */
        Sig.map_typ(
          _ => Typ.type_function(params, Typ.temp(Unknown(Internal))),
          item,
        )
      | Missing => item
      }
    | Some(Val(_) | TypeManifest(_) | TypeAbstract(_))
    | None => item
    }
  );
};

/* When a module inside a module disagrees with its signature, its
   definition and its signature with that member left unknown must
   both make it to the enclosing binder. They pass through the same
   scopes and containers as the result of the expression. */
let map_dispute = (d, ~f) =>
  Option.map(d, ~f=((actual, later)) => (f(actual), f(later)));

let both = (parts, make) => {
  let (a, b) = List.unzip(parts);
  (make(a), make(b));
};

let tuple_disputes = (es, vs, ~of_entry) =>
  if (List.exists(vs, ~f=v => Option.is_some(of_entry(v)))) {
    let parts =
      List.map2_exn(
        es,
        vs,
        ~f=(e, v) => {
          let t = TupleEntry.value(e);
          Option.value(of_entry(v), ~default=(t, t));
        },
      );
    Some(
      both(parts, ts => Typ.temp(Prod(TupleEntry.with_values(es, ts)))),
    );
  } else {
    None;
  };

/* A disagreement at an item, found by name and namespace. */
let at_members = (items, ~below) => {
  let at_member = (item: Sig.t) => {
    let compare = (~is_value, name, declared, find) => {
      let (a, b) =
        below(~is_value, declared, members => find(members, name));
      (Sig.map_typ(_ => a, item), Sig.map_typ(_ => b, item));
    };
    switch (Sig.member_of_item(item)) {
    | Some(Val(x, t)) => compare(~is_value=true, x, t, Sig.find_value)
    | Some(TypeManifest(x, t)) =>
      compare(~is_value=false, x, t, Sig.find_type_def)
    | Some(TypeAbstract(_))
    | None => (item, item)
    };
  };
  both(List.map(items, ~f=at_member), items =>
    Typ.temp(Sig(Closed(ClosedSig.of_items(items))))
  );
};

/* A disputed type is unknown, but a constructor that belongs to it
   still has a declaration. Keep its payload type for checking a use
   or a pattern. A constructor defined locally keeps its meaning. */
let disputed_type = (ctx, ~declared, actual) => {
  let rec recover = (ctx, declared: Typ.t, actual: Typ.t) => {
    Util.OptUtil.Syntax.(
      switch (Typ.written_term(declared), Typ.written_term(actual)) {
      | (TypAbs(p, t), TypAbs(q, u)) =>
        let* (p, t, u) = Typ.shared_binders(ctx, p, t, q, u);
        let ctx = Typ.bind_apart(ctx, p);
        let+ body = recover(ctx, Typ.head(ctx, t), Typ.head(ctx, u));
        Typ.temp(TypAbs(p, body));
      | _ =>
        let variants = t =>
          Typ.get_sum_constructors(ctx, t) |> Option.value(~default=[]);
        let local = variants(actual);
        let (_, others, _) =
          ConstructorMap.venn_regions(
            ConstructorMap.same_constructor(Typ.fast_equal),
            variants(declared),
            local,
          );
        switch (local @ others) {
        | [] => None
        | variants =>
          Some(Typ.unknown_with_constructors(Typ.temp(Sum(variants))))
        };
      }
    );
  };
  Option.value(
    recover(
      ctx,
      MatchedTyp.head(ctx, declared),
      MatchedTyp.head(ctx, actual),
    ),
    ~default=Typ.temp(Unknown(Internal)),
  );
};

/* A nonliteral, such as an application or a name, can fail at the
   whole signature. Recover each member just as for a literal. Read
   both signatures on their own, while their siblings are in scope.
   Do not unfold a recursive type again inside. Only a module has members, so a
   type without one is not gone through. */
let supplied = (~at_binding=false, ctx, ~ana, actual) => {
  let rec compare = (visits, expected, ty) =>
    TypWalk.visit_pair(visits, expected, ty, () =>
      Typ.may_have_module(ctx, expected) && Typ.may_have_module(ctx, ty)
        ? parts(
            visits,
            Typ.folded_head(ctx, expected),
            Typ.folded_head(ctx, ty),
          )
        : None
    )
  and parts = (visits, expected, ty) =>
    switch (Typ.written_term(expected), Typ.written_term(ty)) {
    | (Sig(declared), Sig(provided)) =>
      let want = Sig.items(declared);
      let own = Typ.resolved_items(~ctx, provided);
      let have = Sig.members(own);
      let required = Typ.sig_members(~ctx, declared);
      let local = lazy(Typ.supplied_members(~ctx, ~by=have, declared));
      /* The binding can have a wider signature inside the literal.
         A mismatch on one of its other members does not hide those. */
      let items =
        at_binding ? want @ missing_items(~ana_items=own, want) : want;
      let unknown = Typ.temp(Unknown(Internal));
      Some(
        at_members(
          items,
          ~below=(~is_value, written, find) => {
            let expected = Option.value(find(required), ~default=written);
            switch (find(have)) {
            | None => (expected, unknown)
            | Some(ty) when Typ.is_consistent(ctx, expected, ty) => (
                expected,
                expected,
              )
            /* A value at the implementation's T still refers to T.
               Resolving x : T to its public sum here would lose the
               constructors retained at the disputed member. */
            | Some(ty)
                when
                  Option.is_some(Typ.dependency(written))
                  && Option.exists(find(Lazy.force(local)), ~f=t =>
                       Typ.is_consistent(ctx, t, ty)
                     ) => (
                written,
                written,
              )
            | Some(ty) when !is_value => (
                ty,
                disputed_type(ctx, ~declared=expected, ty),
              )
            | Some(ty) =>
              Option.value(
                compare(visits, expected, ty),
                ~default=(ty, unknown),
              )
            };
          },
        ),
      );
    /* Recover at the places of the binding pattern, even if the
       supplied tuple failed to meet its type in that order. */
    | (Prod(es), Prod(ts)) when List.length(es) == List.length(ts) =>
      let ts =
        TupleEntry.arrange(
          ~place=Typ.label_claim,
          ~entry=Typ.label_claim,
          es,
          ts,
        );
      let ds =
        List.map2_exn(es, ts, ~f=(e, t) =>
          compare(visits, TupleEntry.value(e), TupleEntry.value(t))
        );
      tuple_disputes(es, ds, ~of_entry=Fn.id);
    | (List(e), List(t)) =>
      map_dispute(compare(visits, e, t), ~f=ty => Typ.temp(List(ty)))
    | _ => None
    };
  parts(
    TypWalk.visits(),
    MatchedTyp.head(ctx, ana),
    MatchedTyp.head(ctx, actual),
  );
};

/* A disagreement in either branch counts. Combine them at the members
   where they arose: a correct declaration in one branch doesn't settle
   a disagreement in another. If even the local definitions disagree
   there is no common alternative to the declared type. */
let join_disputes = (ctx, ds, ty) => {
  let rec join = (~is_value=true, ty, pairs) =>
    switch (List.filter(pairs, ~f=((a, b)) => !Typ.fast_equal(a, b))) {
    | [] => (ty, ty)
    | [d] => d
    | pairs =>
      let below = (~is_value=true, declared, project) =>
        join(
          ~is_value,
          declared,
          List.filter_map(pairs, ~f=((a, b)) =>
            Option.both(project(a), project(b))
          ),
        );
      if (!is_value
          || List.exists(pairs, ~f=((_, b)) => Typ.written_unknown(b))) {
        let actual =
          Typ.meet_all(
            ~empty=Typ.temp(Unknown(Internal)),
            ctx,
            List.map(pairs, ~f=fst),
          )
          |> Option.value(~default=ty);
        (
          actual,
          is_value
            ? Typ.temp(Unknown(Internal))
            : disputed_type(ctx, ~declared=ty, actual),
        );
      } else {
        switch (Typ.view(ctx, ty)) {
        | Sig(s) =>
          at_members(Sig.items(s), ~below=(~is_value, declared, find) =>
            below(~is_value, declared, t =>
              switch (Typ.written_term(t)) {
              | Sig(s) => find(Sig.members(Sig.items(s)))
              | _ => None
              }
            )
          )
        | Prod(ts) =>
          let parts =
            List.mapi(ts, ~f=(i, entry) =>
              below(TupleEntry.value(entry), t =>
                switch (Typ.written_term(t)) {
                | Prod(es) =>
                  Option.map(List.nth(es, i), ~f=TupleEntry.value)
                | _ => None
                }
              )
            );
          both(parts, vs => Typ.temp(Prod(TupleEntry.with_values(ts, vs))));
        | List(t) =>
          let (a, b) =
            below(t, t =>
              switch (Typ.written_term(t)) {
              | List(elem) => Some(elem)
              | _ => None
              }
            );
          (Typ.temp(List(a)), Typ.temp(List(b)));
        | _ => (ty, ty)
        };
      };
    };
  switch (List.filter_map(ds, ~f=x => x)) {
  | [] => None
  | [d] => Some(d)
  | pairs => Some(join(ty, pairs))
  };
};
