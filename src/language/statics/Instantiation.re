/* Implicit type application (#1271): the type arguments of a call that
   writes none. See docs/design/implicit-type-application.md.

   `id(1)`, with `id : poly a -> a -> a`, means `id@<Int>(1)`. The binders
   of the callee's leading `poly`s stand for type arguments to be found.
   They are found from this call's arguments alone:

   - Each argument is analyzed once, against its parameter type with the
     binders not yet found read as `?`. Its type, matched against the
     parameter type, says what the binders are used at.
   - Function literals, empty holes and deferred arguments (`_`) are
     analyzed last, left to right: they have little type of their own, and
     are better checked against what the other arguments found.
   - A binder's argument is the meet of its uses. With no uses it stays
     `?`, and so it does when its uses do not meet, which is marked on the
     callee.

   A type argument only ever comes from a type some argument has. An
   unknown says nothing, so it is never the reason for a type argument.

   This module is pure: Statics analyzes the arguments, in the order
   [checked_last] gives, and tells it their types. */

open Util;

type binder = {
  name: string, /* as written in the `poly` */
  var: TyVar.t, /* stands for the binder during this call, apart from
                   every variable in scope */
  uses: list(Typ.t) /* what the arguments use it at, first one first */
};

type t = {
  /* The binders of each leading `poly`, one type application each:
     `poly a, b -> …` is one group, `poly a -> poly b -> …` two. */
  groups: list(list(binder)),
  ty_in: Typ.t, /* mentions the binders' [var]s */
  ty_out: Typ.t, /* likewise */
  /* The call's context, with the [var]s bound as abstract types. Types that
     mention them are only to be looked into here: an unbound variable reads
     as `?` (Ctx.lookup_alias). */
  ctx: Ctx.t,
};

let binders = (inst: t): list(binder) => List.concat(inst.groups);

let as_tpat = (b: binder): TPat.t =>
  IdTagged.mk_internal([Id.invalid], Var(b.var): TPat.term);

/* A `poly` nested deeper than this can only come from a recursive type
   like `rec t -> poly a -> t`, which has no last `poly` to peel. */
let max_groups = 16;

/* The instantiation to be found at a call whose callee has type [ty]: None
   unless [ty] is a `poly` that is a function under its binders. (An
   unknown body is one, as an unknown callee is.) */
let of_callee = (ctx: Ctx.t, ty: Typ.t): option(t) => {
  let rec peel = (~taken, ~ctx, groups, ty) =>
    switch (MatchedTyp.poly_pair(ctx, ty)) {
    | Some((Some(tp), body)) when List.length(groups) < max_groups =>
      let tpats = TPat.binders_of(tp);
      let taken =
        taken
        @ Typ.free_vars(body)
        @ List.concat_map(tpats, ~f=TPat.tyvars_of);
      let (taken, group) =
        List.fold_map(
          tpats,
          ~init=taken,
          ~f=(taken, tpat) => {
            /* A binder that is a hole binds no variable: nothing can use
               it, and it stays `?`. */
            let written =
              Option.value(
                TPat.tyvar_of_utpat(tpat),
                ~default=TyVar.of_written("?"),
              );
            let var =
              TyVar.fresh(written, ~taken=x =>
                List.mem(taken, x, ~equal=TyVar.equal)
                || Option.is_some(Ctx.lookup_tvar(ctx, x))
              );
            (
              [var, ...taken],
              {
                name: TyVar.written(written),
                var,
                uses: [],
              },
            );
          },
        );
      let vars = List.map(group, ~f=b => Typ.temp(Var(b.var)));
      let ctx =
        List.fold(group, ~init=ctx, ~f=(ctx, b) =>
          Typ.bind_named(ctx, ~name=b.var, as_tpat(b), Abstract)
        );
      peel(
        ~taken,
        ~ctx,
        groups @ [group],
        Typ.subst_many(vars, tpats, body),
      );
    | Some(_)
    | None => (ctx, groups, ty)
    };
  switch (peel(~taken=[], ~ctx, [], ty)) {
  | (_, [], _) => None
  | (ctx, groups, body) =>
    switch (MatchedTyp.arrow(ctx, body)) {
    | Some((ty_in, ty_out)) =>
      Some({
        groups,
        ty_in,
        ty_out,
        ctx,
      })
    | None when ImplicitQuantification.is_unknown(ctx, body) =>
      let unknown = Typ.temp(Unknown(Internal));
      Some({
        groups,
        ty_in: unknown,
        ty_out: unknown,
        ctx,
      });
    | None => None
    }
  };
};

/* The expected type a call gives its callee: any function. */
let is_callee_ana = (ana: Typ.t): bool =>
  switch (Typ.term_of(ana)) {
  | Arrow(t1, t2) => Typ.is_syn(t1) && Typ.is_syn(t2)
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Var(_)
  | List(_)
  | TypAbs(_)
  | TypParamAp(_)
  | TypTuple(_)
  | Sum(_)
  | Prod(_)
  | ExplicitNonlabel
  | Label(_)
  | TupLabel(_)
  | Parens(_)
  | Projector(_)
  | Rec(_)
  | Poly(_)
  | ProofOf(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_) => false
  };

/* Whether a callee of type [ty] fits its position once instantiated. */
let fits_callee = (ctx: Ctx.t, ~ana: Typ.t, ty: Typ.t): bool =>
  is_callee_ana(ana) && Option.is_some(of_callee(ctx, ty));

let found = (inst: t, b: binder): Message.type_argument =>
  switch (b.uses) {
  | [] => Undetermined
  | [_, ..._] as uses =>
    switch (
      Typ.meet_all(~empty=Typ.temp(Unknown(Internal)), inst.ctx, uses)
    ) {
    | Some(ty) => Solved(ty)
    | None =>
      /* each type once, in order */
      let distinct =
        List.fold(uses, ~init=[], ~f=(seen, ty) =>
          List.exists(seen, ~f=Typ.equal_up_to_aliases(inst.ctx, ty))
            ? seen : seen @ [ty]
        );
      Conflict(distinct);
    }
  };

let typ_of_found: Message.type_argument => Typ.t =
  fun
  | Solved(ty) => ty
  | Undetermined
  | Conflict(_) => Typ.temp(Unknown(Internal));

let fill = (inst: t, ~f: binder => Typ.t, ty: Typ.t): Typ.t => {
  let bs = binders(inst);
  Typ.subst_many(List.map(bs, ~f), List.map(bs, ~f=as_tpat), ty);
};

/* [ty] with every binder `?`. */
let erased = (inst: t, ty: Typ.t): Typ.t =>
  fill(inst, ty, ~f=_ => Typ.temp(Unknown(Internal)));

/* [ty] with every binder what has been found for it so far. */
let known = (inst: t, ty: Typ.t): Typ.t =>
  fill(inst, ty, ~f=b => typ_of_found(found(inst, b)));

/* What [actual] uses the variables [vars] of [param] at. Anywhere the two
   have different shapes, or a shape that is not looked into, says nothing:
   a mismatch is reported by the check against the parameter type, and a
   binder nothing speaks for stays `?`. */
let rec uses_of =
        (ctx: Ctx.t, ~vars: list(TyVar.t), param: Typ.t, actual: Typ.t)
        : list((TyVar.t, Typ.t)) => {
  let is_mine = List.mem(vars, ~equal=TyVar.equal);
  let go = uses_of(ctx, ~vars);
  let go_all = (params, actuals) =>
    switch (List.zip(params, actuals)) {
    | Ok(pairs) => List.concat_map(pairs, ~f=((p, a)) => go(p, a))
    | Unequal_lengths => []
    };
  if (!List.exists(Typ.free_vars(param), ~f=is_mine)) {
    [];
  } else {
    let param = Typ.weak_head_normalize(ctx, param);
    switch (Typ.term_of(param)) {
    | Var(x) when is_mine(x) =>
      ImplicitQuantification.is_unknown(ctx, actual) ? [] : [(x, actual)]
    | Parens(param)
    | Projector(_, param) => go(param, actual)
    | List(param) =>
      switch (MatchedTyp.list_strict(ctx, actual)) {
      | Some(actual) => go(param, actual)
      | None => []
      }
    | Arrow(param_in, param_out) =>
      switch (MatchedTyp.arrow(ctx, actual)) {
      | Some((actual_in, actual_out)) =>
        go(param_in, actual_in) @ go(param_out, actual_out)
      | None => []
      }
    | Prod(params) =>
      switch (MatchedTyp.args(ctx, actual, List.length(params))) {
      | Ok(actuals) => go_all(params, actuals)
      | Error(_) => []
      }
    | TupLabel(label, param) =>
      switch (MatchedTyp.label(ctx, actual)) {
      | Some((label', actual)) when Typ.fast_equal(label, label') =>
        go(param, actual)
      | Some(_) => []
      /* an unlabeled entry in a labeled place */
      | None => go(param, actual)
      }
    | TypParamAp(_) =>
      /* A recursive type at its arguments (any other application has been
         reduced). It is taken to be injective, as in [Typ.meet]. */
      let actual = Typ.weak_head_normalize(ctx, actual);
      switch (Typ.recursive_spine(param), Typ.recursive_spine(actual)) {
      | (Some(p), Some(a)) when Typ.fast_equal(p.head, a.head) =>
        go_all(
          List.concat_map(p.args, ~f=Typ.family_parameters),
          List.concat_map(a.args, ~f=Typ.family_parameters),
        )
      | (Some(_), Some(_))
      | (Some(_), None)
      | (None, Some(_))
      | (None, None) => []
      };
    | Sum(params) =>
      switch (Typ.get_sum_constructors(ctx, actual)) {
      | None => []
      | Some(actuals) =>
        List.concat_map(params, ~f=variant =>
          switch (variant) {
          | ConstructorMap.Variant(ctr, _, Some(param)) =>
            switch (ConstructorMap.get_entry(ctr, actuals)) {
            | Some(Some(actual)) => go(param, actual)
            | Some(None)
            | None => []
            }
          | Variant(_, _, None)
          | BadEntry(_) => []
          }
        )
      }
    /* Not looked into: a use under a binder could mention the variable
       bound there, which means nothing outside it. */
    | Poly(_)
    | Rec(_)
    | TypAbs(_)
    /* Nothing of the binders is left in these once head-normal, or they
       are not the type of a value. */
    | Var(_)
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Label(_)
    | ExplicitNonlabel
    | TypTuple(_)
    | ProofOf(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | Sig(_) => []
    };
  };
};

/* [inst], having seen an argument of type [actual] for the parameter type
   [param]. An argument that was [~checked_last] was given what the others
   found, so it speaks only for binders still open. */
let learn = (~checked_last: bool, inst: t, ~param: Typ.t, ~actual: Typ.t): t => {
  let open_vars =
    List.filter_map(binders(inst), ~f=b =>
      checked_last && !List.is_empty(b.uses) ? None : Some(b.var)
    );
  let uses = uses_of(inst.ctx, ~vars=open_vars, param, actual);
  let learn_binder = b => {
    ...b,
    uses:
      b.uses
      @ List.filter_map(uses, ~f=((x, ty)) =>
          TyVar.equal(x, b.var) ? Some(ty) : None
        ),
  };
  {
    ...inst,
    groups: List.map(inst.groups, ~f=List.map(~f=learn_binder)),
  };
};

/* Arguments that are better given an expected type than asked for one. */
let checked_last = (e: Exp.t): bool =>
  Option.is_some(ImplicitQuantification.fun_of(e))
  || (
    switch (Exp.strip_wrappers(e).term) {
    | EmptyHole
    | Deferral(_) => true
    /* every other form has a type of its own to go by */
    | _ => false
    }
  );

/* The entries of an argument written as a tuple. */
let tuple_entries = (e: Exp.t): option(list(Exp.t)) =>
  switch (e.term) {
  | Tuple(es) => Some(es)
  /* anything else is a single argument, whatever its type */
  | _ => None
  };

/* The parameter type of each of the arguments [es], when they are matched
   to the parameters one to one by position. Labels can reorder a tuple's
   entries, so with any, the arguments are taken as one. */
let params_of = (inst: t, es: list(Exp.t)): option(list(Typ.t)) =>
  switch (MatchedTyp.args(inst.ctx, inst.ty_in, List.length(es))) {
  | Ok(params)
      when
        List.length(es) > 1
        && !
             List.exists(params, ~f=t =>
               Option.is_some(MatchedTyp.label(inst.ctx, t))
             )
        && !List.exists(es, ~f=e => Option.is_some(Exp.match_tup_label(e))) =>
    Some(params)
  | Ok(_)
  | Error(_) => None
  };

/* What to say about each binder: its name, and what was found. */
let summary = (inst: t): list((string, Message.type_argument)) =>
  List.map(binders(inst), ~f=b => (b.name, found(inst, b)));

/* The binders whose uses do not meet, as a mark. */
let conflict_mark = (args: list((string, Message.type_argument))) =>
  switch (
    List.filter_map(args, ~f=((name, arg)) =>
      switch (arg) {
      | Message.Conflict(tys) => Some((name, tys))
      | Solved(_)
      | Undetermined => None
      }
    )
  ) {
  | [] => None
  | [_, ..._] as conflicts => Some(Mark.InstantiationConflict(conflicts))
  };
