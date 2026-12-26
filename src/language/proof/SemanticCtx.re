open Util;

/*
     This module is a combination of a Ctx.t and a ClosureEnvironment.t
     It is used in places where we need to associate both types and values
     with variables, such as in the stepper.
 */

[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  ctx: Ctx.t,
  env: Environment.t(Exp.t),
};

let free_name = (t: t, base: Var.t): Var.t =>
  Var.free_name(
    base,
    List.map(
      ~f=(e: Ctx.var_entry) => TyVar.written(e.name),
      Ctx.get_var_entries(t.ctx),
    ),
  );

let of_ctx_and_env: (Ctx.t, Environment.t(Exp.t)) => t = (ctx, env) => {
  ctx,
  env,
};

let add_entry: (t, Id.t, Var.t, Typ.t, option(Exp.t)) => t =
    ({ ctx, env }, id, name, typ, value) => {
  let ctx =
    Ctx.extend(
      ctx,
      Ctx.VarEntry({
        name: TyVar.of_written(name),
        id,
        typ,
        custom_statics: None,
        member_aliases: [],
        sealed_from: None,
        stands_for: None,
      }),
    );
  let value =
    Option.value_or_thunk(value, ~default=() => Exp.fresh(Var(name)));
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

let add_from_pattern = ({ ctx, env }: t, pattern: Pat.t, pat_typ: Typ.t) => {
  let ctx =
    ProofHacks.dhpat_extend_ctx(pattern, pat_typ, ctx)
    |> Option.value(~default=ctx);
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

/* For a term the user types against this context (a rewrite, an induction
   scrutinee or the pattern of a case). The new term is not elaborated yet, so
   statics must still decide its operators and literals (`-x` with `x : Float`
   is float negation, and `1` is a float where one is expected): a context
   built from the elaborated program has no use mode, so it gets the default.
   One taken from the program's info map keeps the program's (`use Float`). */
let ctx_for_new_term = (t: t): Ctx.t =>
  switch (t.ctx.use_mode) {
  | Some(_) => t.ctx
  | None => Ctx.set_use_mode(t.ctx, Some(Operators.default_mode))
  };
let get_env = (t: t): Environment.t(Exp.t) => t.env;
