open Util;

/*
     This module is a combination of a Ctx.t and a ClosureEnvironment.t
     It is used in places where we need to associate both types and values
     with variables, such as in the stepper.
 */

[@deriving (show({with_path: false}), sexp, yojson)]
type t = {
  ctx: Ctx.t,
  env: Environment.t(Exp.t),
};

let free_name = (t: t, base: Var.t): Var.t =>
  Var.free_name(
    base,
    List.map(~f=(e: Ctx.var_entry) => e.name, Ctx.get_var_entries(t.ctx)),
  );

let of_ctx_and_env: (Ctx.t, Environment.t(Exp.t)) => t =
  (ctx, env) => {
    ctx,
    env,
  };

let add_entry: (t, Id.t, Var.t, Typ.t, option(Exp.t)) => t =
  ({ctx, env}, id, name, typ, value) => {
    let ctx =
      Ctx.extend(
        ctx,
        Ctx.VarEntry({
          name,
          id,
          typ,
          custom_statics: None,
        }),
      );
    let value = OptUtil.get(() => Exp.fresh(Var(name)), value);
    let env = env |> Environment.extend(_, (name, value));
    {
      ctx,
      env,
    };
  };

let add_entry_free_name =
    (t: t, name: Var.t, typ: Typ.t, value: option(Exp.t)): (t, Binding.t) => {
  let name = free_name(t, name);
  let id = Id.mk();
  let t = add_entry(t, id, name, typ, value);
  (
    t,
    {
      id,
      name,
    },
  );
};

/* `ctx` with the variables `dhpat` binds, at their types when `dhpat`
   has type `ty`. `None` when `dhpat` can't have that type. */
let bind_pattern = (dhpat: DHPat.t, ty: Typ.t, ctx: Ctx.t): option(Ctx.t) => {
  open OptUtil.Syntax;
  let rec dhpat_var_entry =
          (dhpat: DHPat.t, ty: Typ.t): option(list(Ctx.entry)) => {
    let ty' = ty;
    let ty =
      switch (ty.term) {
      | TupLabel(_, ty) => ty
      | _ => ty
      };
    switch (dhpat |> Pat.term_of) {
    | Var(name) =>
      let entry =
        Ctx.VarEntry({
          name,
          id: Id.invalid,
          typ: ty,
          custom_statics: None,
        });
      Some([entry]);
    | Label(name) =>
      Typ.equal(ty, Label(name) |> Typ.temp) ? Some([]) : None
    | ExplicitNonlabel =>
      raise(
        Failure(
          "bind_pattern ExplicitNonlabel shouldn't show up since they should only show up in in tuplabels below",
        ),
      )
    | TupLabel({term: ExplicitNonlabel, _}, dhpat) =>
      dhpat_var_entry(dhpat, ty)
    | TupLabel(_, dp1) =>
      switch (ty'.term) {
      | TupLabel(_, ty2)
          when
            LabeledTuple.has_same_labels(
              DHPat.match_tup_label(dhpat),
              Typ.match_tup_label(ty'),
            ) =>
        dhpat_var_entry(dp1, ty2)
      | TupLabel(_, _) => None
      | _ => dhpat_var_entry(dp1, ty)
      }
    | Tuple(l1) =>
      let (l1, ts) =
        MatchedTyp.prod(ctx, l1, Pat.match_tup_label, ty, (name, b) =>
          TupLabel(Label(name) |> Pat.fresh, b) |> Pat.fresh
        );
      let* l =
        List.map2_exn(l1, ts, ~f=(dhp, typ) => {dhpat_var_entry(dhp, typ)})
        |> OptUtil.sequence;
      Some(List.concat(l));
    | Cons(dhp1, dhp2) =>
      let* t = MatchedTyp.list_strict(ctx, ty);
      let* l1 = dhpat_var_entry(dhp1, t);
      let* l2 = dhpat_var_entry(dhp2, List(t) |> Typ.temp);
      Some(l1 @ l2);
    | ListLit(l) =>
      let* t = MatchedTyp.list_strict(ctx, ty);
      let* l =
        List.map(~f=dhp => {dhpat_var_entry(dhp, t)}, l) |> OptUtil.sequence;
      Some(List.concat(l));
    | Ap(f, dhp) =>
      let* name = Pat.ctr_name(f);
      let* ctrs = Typ.get_sum_constructors(ctx, ty);
      let* typ = ConstructorMap.get_entry(name, ctrs);
      let* typ' = typ;
      dhpat_var_entry(dhp, typ');
    | EmptyHole
    | Wild
    | Invalid(_)
    | MultiHole(_) => Some([])
    | Parens(dhp)
    | Projector(_, dhp) => dhpat_var_entry(dhp, ty)
    | Atom(c) =>
      Typ.equal(ty, Atom(Atom.cls_of_t(c)) |> Typ.temp) ? Some([]) : None
    | Constructor(_) => Some([]) // TODO: make this stricter
    | Asc(dhp, ty1) => dhpat_var_entry(dhp, ty1)
    };
  };
  let+ l = dhpat_var_entry(dhpat, ty);
  List.fold_left(~f=(ctx, entry) => Ctx.extend(ctx, entry), ~init=ctx, l);
};

let add_from_pattern = ({ctx, env}: t, pattern: Pat.t, pat_typ: Typ.t) => {
  let ctx =
    bind_pattern(pattern, pat_typ, ctx) |> Option.value(~default=ctx);
  let env =
    List.fold_left(
      ~f=Environment.extend,
      ~init=env,
      List.map(
        ~f=v => (v, Exp.fresh(Var(v))),
        pattern |> Pat.bindings |> Binding.variable_names,
      ),
    );
  {
    ctx,
    env,
  };
};

let add_hypothesis = (t: t, name: Var.t, hyp: Exp.t): (t, Binding.t) => {
  add_entry_free_name(
    t,
    name,
    Typ.fresh(ProofOf(hyp)),
    Some(Exp.fresh(ProofObject(hyp))),
  );
};

let get_ctx = (t: t): Ctx.t => t.ctx;
let get_env = (t: t): Environment.t(Exp.t) => t.env;
