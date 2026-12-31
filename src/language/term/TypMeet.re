open Util;
open TypSyntax;
open TypSubstitution;
open TypBinding;
open TypHead;
open TypSignature;

/* Where in a type a function is: under the value members [members], at [ty]. */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type fun_in = {
  members: list(Var.t),
  ty: t,
};

type comparison_error =
  | FunctionValue(fun_in)
  | HiddenPath(t)
  | AbstractMember(string);

/* Executing a comparison at ? still asks just about functions.
   Checking a written comparison also rules out hidden types. A
   manifest type is evidence used by module equality, but a function
   in that definition alone need never be compared as a value. */
let find_comparison_error =
    (~asked, ctx: Ctx.t, ty: t): option(comparison_error) => {
  let s = Definition.scope(ctx);
  Definition.obstacle(s, asked, Definition.of_typ(s, ty))
  |> Option.map(~f=((members, found: Definition.obstacle)) =>
       switch (found) {
       /* By what it is, as where a name is unfolded. */
       | A_function(v) =>
         FunctionValue({
           members,
           ty: IdTagged.with_called([], typ_of(s, v)),
         })
       | A_hidden(v) => HiddenPath(typ_of(s, v))
       | An_abstract(name) => AbstractMember(name)
       }
     );
};
let comparison_error = find_comparison_error(~asked=`Equality);

let fun_in = (ctx, ty) =>
  switch (find_comparison_error(~asked=`Functions, ctx, ty)) {
  | Some(FunctionValue(found)) => Some(found)
  | _ => None
  };

let has_fun_up_to_aliases = (ctx: Ctx.t, ty: t): bool =>
  Option.is_some(fun_in(ctx, ty));

let has_fun = has_fun_up_to_aliases(Ctx.empty_post_elaboration);

let written_unknown = (ty: t): bool =>
  switch (written_term(ty)) {
  | Unknown(_) => true
  | _ => false
  };

/* Whether [ty] is its own [head] whatever the ctx. */
let is_own_head = (ty: t): bool =>
  switch (written_term(ty)) {
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | List(_)
  | Arrow(_)
  | Sum(_)
  | Deferral
  | Label(_)
  | Poly(_)
  | TypAbs(_) => true
  | Var(_)
  | Prod(_)
  | Parens(_)
  | Projector(_)
  | Rec(_)
  | TypParamAp(_)
  | TypTuple(_)
  | Path(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | TypeMember(_)
  | Sig(_) => false
  };

/* For [meet_of]. Two orders of three parameters take 1 of these, of four 6, and of
   five 266. */
let max_orders = 50;

/* A pair whose meet is being made: its question, the names in it, and how many
   of these were bound on the way to it. What came back to it calls it [name]. */
type making = {
  question: string,
  names: list(Definition.needed),
  bound: list(TyVar.t),
  /* What the two are uses of, whatever the arguments. */
  definitions: option(string),
  name: TyVar.t,
  mutable came_back: bool,
};

let member_application = ty => {
  let (head, _) = head_and_args(ty);
  switch (written_term(head)) {
  | TypeMember(_) => true
  | Path(Select(_, TypeStep, _)) => Option.is_some(dependency(head))
  | _ => false
  };
};

let has_synswitch =
  somewhere(ty =>
    switch (written_term(ty)) {
    | Unknown(SynSwitch) => true
    /* Any other form is what it says. */
    | _ => false
    }
  );

/* Which things branches hide, what is left of a type of one where another has a `?`, and
   what two of them are joined to. */
type joining = {
  of_branches: TyVar.t => bool,
  with_a_hole: t => t,
  of_two:
    (Grammar.hidden(IdTagged.IdTag.t), Grammar.hidden(IdTagged.IdTag.t)) =>
    Grammar.hidden(IdTagged.IdTag.t),
};

/* RULE (the page, §6, branches). Two paths that are joined, step by step from
   their first names: `h, k` to z, `P, Q to R ⟹ P.m, Q.m to R.m`, and calls
   likewise. What is the same in both stays. */
let join_paths = (~part, ~joining, ctx, p, q) => {
  let visits = TypWalk.visits();
  let rec go = (p: t, q: t): t =>
    TypWalk.visit_pair(
      visits,
      p,
      q,
      () => {
        let made = (step): t => temp(Path(step));
        switch (written_term(p), written_term(q)) {
        | _ when phys_equal(p, q) => p
        | (Path(Hidden(h)), Path(Hidden(k))) =>
          TyVar.equal(h.name, k.name)
            ? p : made(Hidden(joining.of_two(h, k)))
        | (Path(Select(p, kind, name)), Path(Select(q, _, _))) =>
          made(Select(go(p, q), kind, name))
        | (Path(Call(f, x)), Path(Call(g, y))) =>
          let f = go(f, g);
          made(Call(f, go(x, y)));
        | (Path(Instantiate(p, a)), Path(Instantiate(q, b))) =>
          let p = go(p, q);
          made(Instantiate(p, part(a, b)));
        /* The same root, as they are joined. */
        | _ => p
        };
      },
    );
  let first = (path: t): t =>
    switch (written_term(path)) {
    | Path(Select(owner, TypeStep, name)) =>
      with_term(
        path,
        Path(Select(canonical_path(ctx, owner), TypeStep, name)),
      )
    | _ => canonical_path(ctx, path)
    };
  go(first(p), first(q));
};

/* RULE. `σ ⊓ τ`, for types that are consistent, stands for the trees that both
   stand for. It is the one that says more, if one does, by the names it has.
   Otherwise it is made of the meets of the parts: of the arguments, if both are
   uses of one definition, or else of what is below the two heads. A question
   that comes back is a new recursive type, named where it was asked first.

   Two consistent types lead to finitely many questions (Compare.run), and this
   asks the same ones, so it would end. But a question that comes back is one type
   only for what is below where it was asked first, so it is made again beside that,
   and a definition that calls itself with its parameters in other orders leads to
   more types than there is room for. So None after [max_orders] uses of two
   definitions inside a use of the same two at other arguments.

   With [keep_members], [a] is a definition in a signature and [b] what a module
   has for it: each `?` of the first is filled from the second, and a type that
   the signature hides stays hidden. */
let meet_of =
    (
      ~on_misfit=?,
      ~labels_known,
      ~keep_members,
      ~joining=?,
      ctx: Ctx.t,
      a: t,
      b: t,
    )
    : option(t) => {
  exception Too_many_orders;
  let orders = ref(0);
  /* The meets that speak of none that was being made around them, by their questions,
     each with the two types. Two that are written alike, by the same names, have the
     same one wherever they are. */
  let made_before = Hashtbl.create((module String));
  let of_branches =
    Option.map(joining, ~f=({ of_branches, _ }) => of_branches);
  let is = (judgment, ctx, a, b) =>
    switch (
      Compare.types(
        ~on_misfit?,
        ~casts=labels_known,
        ~of_branches?,
        judgment,
        ctx,
        a,
        b,
      )
    ) {
    | Yes(_) => true
    | No
    | Stopped => false
    };
  let rec without_parens = ty =>
    switch (written_term(ty)) {
    | Parens(ty)
    | Projector(_, ty) => without_parens(ty)
    | _ => ty
    };
  /* RULE (the page on holes, §2). `τ` joined with `?` is `?` where τ speaks of a thing
     that its branch hides, and else τ. */
  /* A name for a hole must not displace an explicit answer. */
  let with_unknown = (ctx, p, answer, other) =>
    switch (p) {
    | Grammar.Dynamic
        when !is_own_head(other) && written_unknown(head(ctx, other)) => answer
    | _ =>
      Option.value_map(joining, ~default=other, ~f=({ with_a_hole, _ }) =>
        with_a_hole(other)
      )
    };
  let rec meet = (~making: list(making), ~bound, ctx, a, b): t => {
    /* What says all of the other is no join of the two. Where it says more by a hole of
       the other, it is their join if it speaks of nothing that its branch hides. */
    let says_all = (a, b) =>
      switch (Compare.types(~casts=labels_known, Keeps_meet, ctx, a, b)) {
      | Yes(by_a_hole) =>
        Option.for_all(joining, ~f=({ with_a_hole, _ }) =>
          phys_equal(with_a_hole(a), a)
        )
        || !Lazy.force(by_a_hole)
      | No
      | Stopped => false
      };
    let (a, b) = (without_parens(a), without_parens(b));
    switch (written_term(a), written_term(b)) {
    | (Unknown(p1), Unknown(p2)) =>
      let ty = Unknown(meet_type_provenance(p1, p2)) |> temp;
      equal(ty, a) ? a : equal(ty, b) ? b : ty;
    | (Unknown(p), _) => with_unknown(ctx, p, a, b)
    | (_, Unknown(p)) => with_unknown(ctx, p, b, a)
    | _ when keep_members =>
      member_application(a) || !has_unknown(a)
        ? a : by_parts(~making, ~bound, ctx, a, b)
    | _ when says_all(a, b) =>
      /* What an expression still has to synthesize is not forgotten. */
      has_synswitch(b) && !has_synswitch(a) && says_all(b, a) ? b : a
    | _ when says_all(b, a) => b
    | _ =>
      switch (by_arguments(~making, ~bound, ctx, a, b)) {
      | Some(ty) => ty
      | None => by_parts(~making, ~bound, ctx, a, b)
      }
    };
  }
  /* Only a definition can come back to itself. */
  and by_parts = (~making, ~bound, ctx, a, b) =>
    (is_own_head(a) && is_own_head(b) ? by_heads : by_question)(
      ~making,
      ~bound,
      ctx,
      a,
      b,
    )
  /* `D(σ̄) ⊓ D(τ̄)` is `D(σ̄ ⊓ τ̄)`, unless an argument that goes into a path is
     not the same. */
  and by_arguments = (~making, ~bound, ~through=true, ctx, a, b) =>
    switch (written_term(a), written_term(b)) {
    | (TypParamAp(f, xs), TypParamAp(g, ys)) when is(Equal, ctx, f, g) =>
      let s = Definition.scope(~casts=labels_known, ctx);
      let uses =
        Definition.uses_of_parameters(
          s,
          ~params=0,
          ~entry=[],
          Definition.of_typ(s, f),
        );
      let argument = (i, (x, y)) =>
        switch (List.nth(uses, i)) {
        | Some(Compatible) =>
          is(Consistent, ctx, x, y)
            ? Some(meet(~making, ~bound, ctx, x, y)) : None
        | Some(Exact) => is(Equal, ctx, x, y) ? Some(x) : None
        | Some(Idle)
        | None => Some(x)
        };
      switch (List.zip(TypDeferral.slots(xs), TypDeferral.slots(ys))) {
      | Ok(pairs) =>
        Option.all(List.mapi(pairs, ~f=argument))
        |> Option.map(~f=args => at_args(f, [argument_group(args)]))
      | Unequal_lengths => None
      };
    /* Compare can see one family through projections and aliases.
       Take its arguments there too, before unfolding a growing call. */
    | _ when through && !is_own_head(a) && !is_own_head(b) =>
      by_arguments(
        ~making,
        ~bound,
        ~through=false,
        ctx,
        last_call(ctx, a),
        last_call(ctx, b),
      )
    /* No common application. The heads have to meet by parts. */
    | _ => None
    }
  /* The two definitions of which these are uses, without the arguments, and None if
     there are none. */
  and definitions = (ctx, a, b) => {
    let rec without_arguments = (~labels=[], ~applied=false, ty) =>
      switch (written_term(ty)) {
      | TypParamAp(f, _) => without_arguments(~labels, ~applied=true, f)
      | ProdProjection(ty, label) =>
        without_arguments(
          ~labels=[
            Option.value(Label.name(label), ~default="?"),
            ...labels,
          ],
          ~applied,
          ty,
        )
      | Parens(ty)
      | Projector(_, ty) => without_arguments(~labels, ~applied, ty)
      | _ => (ty, labels, applied)
      };
    let (f, labels1, applied1) = without_arguments(a);
    let (g, labels2, applied2) = without_arguments(b);
    applied1 || applied2
      ? Some(
          String.concat(
            ~sep="|",
            [
              fst(Compare.question(~casts=labels_known, ctx, f, g)),
              String.concat(~sep=".", labels1),
              String.concat(~sep=".", labels2),
            ],
          ),
        )
      : None;
  }
  and by_question = (~making, ~bound, ctx, a, b) => {
    let (question, names) = Compare.question(~casts=labels_known, ctx, a, b);
    let name: Definition.needed => option(TyVar.t) =
      fun
      | A_name(x) => Some(x)
      /* The self of a signature around the two, where they are items of it. */
      | An_unknown(_)
      | Of_nobody => None;
    let is_bound_in = (bound, what) =>
      Option.exists(name(what), ~f=List.mem(bound, ~equal=TyVar.equal));
    /* The names that were bound around the first can be others now. */
    let comes_back = it =>
      String.equal(it.question, question)
      && List.for_all2_exn(it.names, names, ~f=(x, y) =>
           is_bound_in(it.bound, x)
             ? Option.is_some(name(y)) : Definition.equal_needed(x, y)
         );
    let at_names = (fn, it, names) =>
      switch (
        List.filter_map(List.zip_exn(it.names, names), ~f=((x, y)) =>
          is_bound_in(it.bound, x) ? name(y) : None
        )
      ) {
      | [] => fn
      | [_, ..._] as names =>
        let args = List.map(names, ~f=x => Var(x) |> temp);
        TypParamAp(fn, argument_group(args)) |> temp;
      };
    let before =
      Hashtbl.find_multi(made_before, question)
      |> List.find_map(~f=((others, x, y, ty)) =>
           List.equal(Definition.equal_needed, others, names)
           && fast_equal_with_annotations(a, x)
           && fast_equal_with_annotations(b, y)
             ? Some(ty) : None
         );
    switch (List.find(making, ~f=comes_back), before) {
    | (Some(it), _) =>
      it.came_back = true;
      at_names(Var(it.name) |> temp, it, names);
    | (None, Some(ty)) => ty
    | (None, None) =>
      let definitions = definitions(ctx, a, b);
      if (Option.is_some(definitions)
          && List.exists(making, ~f=it =>
               Option.equal(String.equal, it.definitions, definitions)
             )) {
        incr(orders);
        if (orders^ > max_orders) {
          raise(Too_many_orders);
        };
      };
      let own_name =
        List.find_map([a, b], ~f=ty =>
          switch (written_term(fst(head_and_args(ty)))) {
          | Rec(tp, _) => TPat.tyvar_of_utpat(tp)
          /* It has another name, or none. */
          | _ => None
          }
        )
        |> Option.value(~default=TyVar.of_written("X"));
      let it = {
        question,
        names,
        bound,
        definitions,
        name: TyVar.fresh(~taken=is_bound(ctx), own_name),
        came_back: false,
      };
      let tp: TPat.t = Var(it.name) |> TPat.temp;
      let ty =
        by_heads(
          ~making=[it, ...making],
          ~bound,
          bind_apart(ctx, tp),
          a,
          b,
        );
      let ty =
        if (!it.came_back) {
          ty;
        } else {
          let params =
            List.filter(names, ~f=is_bound_in(bound))
            |> List.filter_map(~f=name)
            |> List.map(~f=x => (Var(x): TPat.term) |> TPat.temp);
          at_names(Rec(tp, type_function(params, ty)) |> temp, it, names);
        };
      let is_free = ({ name, _ }: making) =>
        List.mem(free_vars(ty), name, ~equal=TyVar.equal);
      if (!List.exists(making, ~f=is_free)) {
        Hashtbl.add_multi(
          made_before,
          ~key=question,
          ~data=(names, a, b, ty),
        );
      };
      ty;
    };
  }
  and by_heads = (~making, ~bound, ctx, a, b) => {
    let (a, b) = (head(ctx, a), head(ctx, b));
    let part = meet(~making, ~bound, ctx);
    let part_under = tp =>
      meet(~making, ~bound=TPat.tyvars_of(tp) @ bound, bind_apart(ctx, tp));
    let made = (term: term) => temp(term);
    switch (written_term(a), written_term(b)) {
    | (Unknown(Dynamic), Unknown(_)) => a
    | (Unknown(p), _) => with_unknown(ctx, p, a, b)
    | (_, Unknown(p)) => with_unknown(ctx, p, b, a)
    | (List(x), List(y)) => made(List(part(x, y)))
    | (Arrow(x1, y1), Arrow(x2, y2)) =>
      made(Arrow(part(x1, x2), part(y1, y2)))
    | (Prod(xs), Prod(ys)) => entries(~part, a, xs, ys)
    | (Sum(xs), Sum(ys)) =>
      ConstructorMap.meet(equal, (x, y) => Some(part(x, y)), xs, ys)
      |> Option.value_map(~default=a, ~f=ctrs => made(Sum(ctrs)))
    | (Poly(tp1, x), Poly(tp2, y)) =>
      switch (shared_binders(ctx, tp1, x, tp2, y)) {
      | Some((tp, x, y)) => made(Poly(tp, part_under(tp, x, y)))
      | None => a
      }
    | (TypAbs(tp1, x), TypAbs(tp2, y)) =>
      switch (shared_binders(ctx, tp1, x, tp2, y)) {
      | Some((tp, x, y)) => made(TypAbs(tp, part_under(tp, x, y)))
      | None => a
      }
    | (TypParamAp(f, x), TypParamAp(g, y)) =>
      let fn = part(f, g);
      switch (written_term(fn)) {
      | Unknown(_) => fn
      | _ => made(TypParamAp(fn, part(x, y)))
      };
    | (TypTuple(xs), TypTuple(ys)) when List.length(xs) == List.length(ys) =>
      made(TypTuple(List.map2_exn(xs, ys, ~f=part)))
    /* `h.T, k.T` give `z.T` if the entries of h and k are joined without a hole. */
    | (Path(_), Path(_)) =>
      switch (joining) {
      | None => a
      | Some({ of_branches, _ } as joining) =>
        switch (Compare.types(~of_branches, Consistent, ctx, a, b)) {
        | Yes(by_a_hole) when Lazy.force(by_a_hole) =>
          temp(Unknown(Internal))
        | Yes(_) => join_paths(~part, ~joining, ctx, a, b)
        /* They are no two that are consistent. */
        | No
        | Stopped => a
        }
      }
    | (Sig(Closed(xs)), Sig(Closed(ys))) =>
      items(~part, ~same=is(Equal, ctx), ctx, xs, ys)
    /* No other two heads have parts, or they are no two that are consistent. A
       definition with another form than the module's is refused by the seal. */
    | _ => a
    };
  }
  /* A label that one of the two has, and none if one says that there is none. */
  and entries = (~part, a, xs, ys) => {
    let (xs, ys) =
      TupleEntry.(without_repeated_labels(xs), without_repeated_labels(ys));
    let claims = List.map(~f=label_claim);
    switch (
      TupleEntry.line_up_all(
        ~on_misfit?,
        ~shared_holes=labels_known,
        claims(xs),
        claims(ys),
      )
    ) {
    | Misfit => a
    | Fit(slots)
    | MayFit(slots) =>
      let entry = (slot, x, y) =>
        TupleEntry.(with_slot(slot, part(value(x), value(y))))
        |> closed_if(is_closed(x) || is_closed(y));
      Prod(List.map3_exn(slots, xs, ys, ~f=entry)) |> temp;
    };
  }
  /* The items of the first, then the members that only the second has, then a hole
     for the kinds of members that both still allow. Each is read on its own, with
     a sibling's definition for the sibling, so the order of the items does not
     tell. */
  and items = (~part, ~same, ctx, xs, ys) => {
    let read1 = resolved_items(~ctx, Closed(xs));
    let read2 = resolved_items(~ctx, Closed(ys));
    let (members1, members2) = (Sig.members(read1), Sig.members(read2));
    let only2 =
      List.filter(members2, ~f=m => !Sig.contains(members1, m))
      |> List.map(~f=Sig.item_of_member);
    let shared_hole = (x, y) =>
      switch (Sig.typ_of_item(x), Sig.typ_of_item(y)) {
      | (Some(t), Some(u)) when !same(t, u) =>
        let ty = part(t, u);
        Sig.map_typ(_ => ty, x);
      | _ => x
      };
    let holes =
      if (labels_known) {
        switch (
          List.map2(item_holes(read1), item_holes(read2), ~f=shared_hole)
        ) {
        | Ok(holes) => holes
        | Unequal_lengths => []
        };
      } else {
        Sig.common_holes(
          Sig.holes(ClosedSig.items(xs)),
          Sig.holes(ClosedSig.items(ys)),
        );
      };
    /* An item stays as written while those before it do: what it says of them is
       then the same. */
    let (_, items) =
      List.fold_map(
        List.zip_exn(ClosedSig.items(xs), read1),
        ~init=true,
        ~f=(as_before, (written, item)) =>
        switch (corresponding(members2, item)) {
        | Some((ty, Some(other))) =>
          let met = part(ty, other);
          let as_before = as_before && phys_equal(met, ty);
          (
            as_before,
            Some(as_before ? written : Sig.map_typ(_ => met, item)),
          );
        | Some((_, None)) => (as_before, Some(as_before ? written : item))
        | None => (
            as_before,
            Option.some_if(
              Option.is_some(Sig.member_of_item(item)),
              written,
            ),
          )
        }
      );
    Sig(Closed(ClosedSig.of_items(List.filter_opt(items) @ only2 @ holes)))
    |> temp;
  };
  switch (meet(~making=[], ~bound=[], ctx, a, b)) {
  | ty => Some(ty)
  | exception Too_many_orders => None
  };
};

/* Whether two types are consistent, and their meet if they are. One without the
   other is of no use, so where the meet is stopped the answer is too. */
let compare_and_meet =
    (~on_misfit=?, ~labels_known=false, ~joining=?, ctx: Ctx.t, a: t, b: t) => {
  let of_branches =
    Option.map(joining, ~f=({ of_branches, _ }) => of_branches);
  switch (
    Compare.types(
      ~on_misfit?,
      ~casts=labels_known,
      ~of_branches?,
      Consistent,
      ctx,
      a,
      b,
    )
  ) {
  | Yes(_) as yes =>
    switch (
      meet_of(
        ~on_misfit?,
        ~labels_known,
        ~keep_members=false,
        ~joining?,
        ctx,
        a,
        b,
      )
    ) {
    | Some(_) as met => (yes, met)
    | None => (Compare.Stopped, None)
    }
  | (No | Stopped) as answer => (answer, None)
  };
};
let compare = (~labels_known=?, ctx, a, b) =>
  fst(compare_and_meet(~labels_known?, ctx, a, b));
let meet = (~labels_known=?, ~joining=?, ctx, a, b) =>
  snd(compare_and_meet(~labels_known?, ~joining?, ctx, a, b));

/* [checked] is such a meet, with `?` for what the signature hides. Where there are
   too many orders, the holes of [declared] stay. */
let refine_member = (ctx, declared, checked) =>
  meet_of(~labels_known=true, ~keep_members=true, ctx, declared, checked)
  |> Option.value(~default=declared);

/* Two types that are written alike need no reduction. */
let equal_up_to_aliases = (ctx: Ctx.t, a: t, b: t): bool =>
  fast_equal(a, b)
  || (
    switch (Compare.types(Equal, ctx, a, b)) {
    | Yes(_) => true
    | No
    | Stopped => false
    }
  );

let synswitch_to_internal = (ty: t): t =>
  has_synswitch(ty)
    ? map_term(
        ~f_typ=
          TypWalk.once((continue, ty: t) =>
            switch (written_term(ty)) {
            | Unknown(SynSwitch) => with_term(ty, Unknown(Internal))
            /* Every other type is kept, with the same done inside it: also
               right for a type former added later. */
            | _ => continue(ty)
            }
          ),
        ty,
      )
    : ty;

/* Whether [match_synswitch] can fill anything in [ty]: a synswitch, or what a
   tuple's entry leaves open of its label. */
let is_to_fill =
  somewhere(ty =>
    switch (written_term(ty)) {
    | Unknown(SynSwitch) => true
    | Prod(entries) => List.exists(entries, ~f=is_open_entry)
    /* Any other form is what it says. */
    | _ => false
    }
  );
/* [filled]: what each object was found to become with another beside it, so that
   each pair is matched once. */
let rec match_with =
        (~ctx, ~filled: TypWalk.visits(list((t, t))), t1: t, t2: t): t =>
  if (!is_to_fill(t1)) {
    t1;
  } else {
    TypWalk.visit_pair(filled, t1, t2, () =>
      match_within(~ctx, ~filled, t1, t2)
    );
  }
and match_within = (~ctx, ~filled, t1, t2) => {
  let match_synswitch = match_with(~ctx, ~filled);
  /* Expose only the structure needed to match a pattern. A synthesis
     request takes the original type, including its name. */
  let t2 =
    switch (ctx) {
    | Some(ctx) when !is_syn(t1) && !is_own_head(t2) => head(ctx, t2)
    | Some(_)
    | None => t2
    };
  let (term1, rewrap1) = unwrap_written(t1);
  switch (term1, written_term(t2)) {
  | (Parens(t1), _) => Parens(match_synswitch(t1, t2)) |> rewrap1
  | (Projector(data, t1), _) =>
    Projector(data, match_synswitch(t1, t2)) |> rewrap1
  | (Unknown(SynSwitch), _) => t2
  // These cases can't have a synswitch inside
  | (Unknown(_), _)
  | (Atom(_), _)
  | (DrvQuoteTy(_), _)
  | (Label(_), _)
  | (Deferral, _)
  | (Var(_), _)
  | (Rec(_), _)
  | (TypeMember(_), _)
  | (TypAbs(_), _)
  | (Path(_), _)
  | (ProdProjection(_), _)
  | (ProdExtension(_), _) => t1
  // These might
  | (List(ty1), List(ty2)) => List(match_synswitch(ty1, ty2)) |> rewrap1
  | (List(_), _) => t1
  | (TypParamAp(t1a, t1b), TypParamAp(t2a, t2b)) =>
    TypParamAp(match_synswitch(t1a, t2a), match_synswitch(t1b, t2b))
    |> rewrap1
  /* A type of another form has no matching parts to fill an application's
     synswitches from. */
  | (TypParamAp(_), _) => t1
  | (TypTuple(ts1), TypTuple(ts2)) when List.length(ts1) == List.length(ts2) =>
    TypTuple(List.map2_exn(ts1, ts2, ~f=match_synswitch)) |> rewrap1
  /* Without a tuple of the same width there are no matching parts to fill
     synswitches from. */
  | (TypTuple(_), _) => t1
  | (Arrow(ty1, ty2), Arrow(ty1', ty2')) =>
    Arrow(match_synswitch(ty1, ty1'), match_synswitch(ty2, ty2')) |> rewrap1
  | (Arrow(_), _) => t1
  | (Prod(tys1), Prod(tys2)) when List.length(tys1) == List.length(tys2) =>
    /* an unknown label takes t2's */
    let match_entry = (e1: TupleEntry.t(t), e2: TupleEntry.t(t)) =>
      switch (e1, e2) {
      | (
          Labeled(
            eq,
            { term: EmptyHole | Invalid(_) | MultiHole(_), _ },
            ty1,
          ),
          Labeled(_, l2, ty2),
        ) =>
        Grammar.Labeled(eq, l2, match_synswitch(ty1, ty2))
      | (
          Labeled(eq, { term: Label(_) | ExplicitNonlabel, _ } as l1, ty1),
          Labeled(_, _, ty2),
        ) =>
        Labeled(eq, l1, match_synswitch(ty1, ty2))
      | (Unlabeled(ty1), Unlabeled(ty2)) =>
        closed_if(
          is_closed(e1) || is_closed(e2),
          Unlabeled(match_synswitch(ty1, ty2)),
        )
      /* an explicit _ lines up with an unlabeled entry */
      | (
          Labeled(eq, { term: ExplicitNonlabel, _ } as l1, ty1),
          Unlabeled(ty2),
        ) =>
        Labeled(eq, l1, match_synswitch(ty1, ty2))
      | (Unlabeled(ty1), Labeled(_, { term: ExplicitNonlabel, _ }, ty2)) =>
        closed_if(true, Unlabeled(match_synswitch(ty1, ty2)))
      | (
          Unlabeled(ty1),
          Labeled(
            eq,
            { term: Label(_) | Invalid(_) | EmptyHole | MultiHole(_), _ } as l2,
            ty2,
          ),
        ) =>
        switch (entry_unknown(ty1)) {
        | Some(SynSwitch) => Labeled(eq, l2, match_synswitch(ty1, ty2))
        | Some(Dynamic | Internal | Erased(_) | Hole(_))
        | None => e1
        }
      | (
          Labeled(
            _,
            { term: Label(_) | Invalid(_) | EmptyHole | MultiHole(_), _ },
            _,
          ),
          Unlabeled(_),
        ) => e1
      };
    let aligned =
      TupleEntry.arrange(~place=label_claim, ~entry=label_claim, tys1, tys2);
    Prod(
      List.map2_exn(tys1, aligned, ~f=(e1, e2) =>
        may_line_up(e1, e2) ? match_entry(e1, e2) : e1
      ),
    )
    |> rewrap1;
  | (Prod(_), _) => t1
  | (Sum(sm1), Sum(sm2)) =>
    let sm' =
      ConstructorMap.match_synswitch(match_synswitch, equal, sm1, sm2);
    Sum(sm') |> rewrap1;
  | (Sum(_), _) => t1
  /* A written poly can leave a tuple label open. Only a synthetic
     body asks for the whole poly, including its binder. */
  | (Poly(_, body), Poly(_)) => is_syn(body) ? t2 : t1
  | (Sig(_), Poly(_))
  | (
      Poly(_) | Sig(_),
      Unknown(_) | Atom(_) | DrvQuoteTy(_) | Deferral | Label(_) | Var(_) |
      Rec(_) |
      TypAbs(_) |
      Path(_) |
      ProdProjection(_) |
      ProdExtension(_) |
      List(_) |
      TypParamAp(_) |
      TypTuple(_) |
      Arrow(_) |
      Prod(_) |
      Sum(_) |
      TypeMember(_) |
      Sig(_) |
      Parens(_) |
      Projector(_),
    ) => t1
  };
};
let match_synswitch = (~ctx=?, t1: t, t2: t): t =>
  match_with(~ctx, ~filled=TypWalk.visits(), t1, t2);

let all_consistent_with = (~on_misfit=?, ctx: Ctx.t, tys: list(t)): bool =>
  List.fold(tys, ~init=Some(temp(Unknown(Internal))), ~f=(met, ty) =>
    Option.bind(met, ~f=acc =>
      snd(compare_and_meet(~on_misfit?, ctx, ty, acc))
    )
  )
  |> Option.is_some;

let all_consistent = (ctx, tys) => all_consistent_with(ctx, tys);

let is_meet_stopped = (ctx: Ctx.t, tys: list(t)): bool =>
  List.fold_until(
    tys,
    ~init=temp(Unknown(Internal)),
    ~finish=_ => false,
    ~f=
      (met, ty) =>
        switch (compare_and_meet(ctx, ty, met)) {
        | (_, Some(met)) => Continue(met)
        | (Stopped, None) => Stop(true)
        | (Yes(_) | No, None) => Stop(false)
        },
  );

let is_consistent = (ctx: Ctx.t, ty1: t, ty2: t): bool =>
  switch (compare(ctx, ty1, ty2)) {
  | Yes(_) => true
  | No
  | Stopped => false
  };

let is_more_precise = (ctx: Ctx.t, ty1: t, ty2: t): bool =>
  switch (Compare.types(More_precise, ctx, ty1, ty2)) {
  | Yes(_) => true
  | No
  | Stopped => false
  };

/* A constructor's arguments are those of the family that declares it: of [ty], as
   it is called on the way to its head. That is [owner] or, where the family goes
   by another name, what has its definition. */
let called_by_family = (ctx, ~owner, ty): option(list(t)) =>
  List.find_map(
    calls(ctx, ty),
    ~f=call => {
      let (fn, args) = head_and_args(call);
      Option.some_if(
        equal(fn, owner) || equal_up_to_aliases(ctx, fn, owner),
        args,
      );
    },
  );
let unfold_sum = (ctx, ty) => {
  let head_of = head_by_path(ctx);
  let head = head_of(ty);
  switch (written_term(head)) {
  | Unknown(Hole(MultiHole([Typ(held)]))) => head_of(held)
  /* Only unknown_with_constructors holds another type. */
  | _ => head
  };
};

/* The first family on the way to the head of [ty] that [f] finds something of,
   before its arguments are put in. */
let find_family = (ctx, ty, ~f) => {
  let in_calls = ty =>
    List.find_map(calls(ctx, ty), ~f=call => f(fst(head_and_args(call))));
  switch (in_calls(ty), written_term(head(ctx, ty))) {
  | (None, Unknown(Hole(MultiHole([Typ(held)])))) => in_calls(held)
  | (found, _) => found
  };
};

/* The constructors of the sum [ty] denotes. A recursive type is unrolled,
   and a higher-kinded recursive family at an argument unfolded, so that
   the constructor types do not mention the rec parameter; their payloads
   refer back to the family at their own (possibly different, for
   non-uniform recursion) arguments. The unrolling need not be a sum
   itself: `type T = Either(T(Int), _)` unfolds at `Bool` to
   `Either(T(Int), Bool)`, a sum once reduced. A loop
   (`type T(a) = Id(T(a))`) has no constructors. The `?` in place of an
   ill-kinded type has those of the type function it holds, so that
   `Done(3)` at `M.Res(Int)`, which lacks an argument, is no unknown name:
   `M`'s constructors are found by the expected type alone. A disputed
   type member holds its constructors in the same way. Only once, as
   `type T(a) = T(a, a)` holds itself. */
let get_sum_constructors = (ctx: Ctx.t, ty: t): option(sum_map) =>
  switch (written_term(unfold_sum(ctx, ty))) {
  | Sum(sm) => Some(sm)
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Var(_)
  | List(_)
  | Arrow(_)
  | Prod(_)
  | Deferral
  | Label(_)
  | Parens(_)
  | Projector(_)
  | Rec(_)
  | Poly(_)
  | TypAbs(_)
  | TypParamAp(_)
  | TypTuple(_)
  | Path(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_)
  | TypeMember(_) => None
  };

/* Exactly a synthetic unknown, with no look-through (cf. is_syn). */
let is_syn_switch = (ty: t): bool =>
  switch (ty |> written_term) {
  | Unknown(SynSwitch) => true
  | Unknown(Hole(_) | Dynamic | Internal | Erased(_))
  | Parens(_)
  | Projector(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Deferral
  | Label(_)
  | Var(_)
  | Rec(_)
  | Poly(_)
  | List(_)
  | Arrow(_)
  | TypAbs(_)
  | TypParamAp(_)
  | TypTuple(_)
  | Prod(_)
  | Sum(_)
  | Path(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | TypeMember(_)
  | Sig(_) => false
  };

let rec is_syn_plus = (ty: t): bool =>
  switch (ty |> written_term) {
  | Parens(x)
  | Projector(_, x) => is_syn_plus(x)
  | Unknown(SynSwitch) => true
  | Arrow(t1, t2) => is_syn(t1) && is_syn_plus(t2)
  | Poly(_, t) => is_syn(t)
  | TypAbs(_, t) => is_syn(t)
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Deferral
  | Label(_)
  | Var(_)
  | Rec(_)
  | TypParamAp(_)
  | TypTuple(_)
  | List(_)
  | Prod(_)
  | Sum(_)
  | Path(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | TypeMember(_)
  | Sig(_) => false
  };

/* The elements of a tuple of two or more. Written bare as an argument, in
   `T(a, b)` or `e@<a, b>`, they are that many arguments, so a single tuple
   argument is written in its own parentheses: `T((a, b))`. */
let tuple_elements = (ty: t): option(list(TupleEntry.t(t))) =>
  switch (written_term(ty)) {
  | Prod([_, _, ..._] as ts) => Some(ts)
  | Prod([] | [_])
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Var(_)
  | List(_)
  | Arrow(_)
  | TypAbs(_)
  | TypParamAp(_)
  | TypTuple(_)
  | Sum(_)
  | Deferral
  | Label(_)
  | Parens(_)
  | Projector(_)
  | Rec(_)
  | Poly(_)
  | Path(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_)
  | TypeMember(_) => None
  };

let arg_of_entry = (entry: TupleEntry.t(t)): t =>
  switch (entry) {
  | Labeled(eq, _, _) =>
    Grammar.typ({
      term: Prod([entry]),
      annotation: eq,
    })
  | Unlabeled(ty) => ty
  };

let entry_of_arg = (ty: t): TupleEntry.t(t) =>
  switch (Grammar.written(ty)) {
  | { term: Prod([Labeled(_, l, value)]), annotation } =>
    Labeled(annotation, l, value)
  /* Only the shape above comes from a labeled entry (`arg_of_entry`). */
  | _ => Unlabeled(ty)
  };
