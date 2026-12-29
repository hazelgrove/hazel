open Grammar;

/* Function-definition syntactic sugar for `let`-bindings.

   Hazel supports a user-facing shorthand for defining functions:

       let f(x: Int, y) = x + y

   is sugar for the explicit `Fun` form:

       let f = fun (x: Int, y) -> x + y

   An optional return-type annotation on the binder

       let f(x: Int, y): Ret = x + y

   desugars to an ascription on the body:

       let f = fun (x: Int, y) -> (x + y : Ret)

   The surface parser produces `Let(Ap(Var(f), args), def, body)` (optionally
   wrapped in `Asc(_, ret_ty)`). Statics elaborates it away: its `Let` case
   recurses on the desugared `Let`. But terms that are not elaborated, such as
   the proposition in a `proof_of` type, keep it, so whatever follows the
   binding structure of a `let` has to go through `desugar` (or `binder`) too:
   `f` is bound in the body, and the parameters in the definition. This file
   is below Pat and Exp so that all of them can; FunctionSugar has what statics
   adds.

   This is structurally analogous to other sugar handlers in the statics
   pipeline:
     - `lift_into_singleton` (in Statics.re) which lifts values into
       singleton labeled tuples,
     - `ModuleExp(mp, def, body)` (in Statics.re) which expands to
       `Let(MPat.to_pat(mp), def, body)`,
     - `Typ.desugar_sig` which expands signature types.

   All of these reuse the id (and formatting secondary) of the surface
   term for the desugared outer term by going through `Exp.unwrap`, so
   that statics on the desugared form populates the info map under the
   user's original ids. */

/* Match an `Ap` spine headed by `Var(f)`.

   For the nullary form `f()`, the parser tags the empty tuple with
   `Id.nullary_ap_flag` so it can be distinguished from a 0-tuple
   literal. We replace that placeholder with a real deterministic id
   so each argument pattern is well-formed once it becomes a `Fun`
   parameter. */
let argument = (fn: TermBase.Pat.t, arg: TermBase.Pat.t): TermBase.Pat.t =>
  Id.is_nullary_ap_flag(IdTagged.ids(arg))
    ? (Tuple([]): TermBase.Pat.term)
      |> IdTagged.fresh_deterministic(IdTagged.rep_id(fn))
    : arg;

let fun_id = (arg: TermBase.Pat.t): Id.t => Id.next(IdTagged.rep_id(arg));

let match_inner_binder =
    (pat: TermBase.Pat.t): option((TermBase.Pat.t, list(TermBase.Pat.t))) => {
  let rec go = (pat, args) =>
    switch (IdTagged.term_of(pat)) {
    | Ap(fn, arg) => go(fn, [argument(fn, arg), ...args])
    /* A name annotated with the function's type, as module lowering
       writes it for a member with a signature. */
    | Var(_)
    | Asc({ term: Var(_), _ }, _) =>
      switch (args) {
      | [] => None
      | _ => Some((pat, args))
      }
    | _ => None
    };
  go(pat, []);
};

/* Detect whether a let-binder has the form `f(args)…` or
   `f(args): Ret`, returning the function name pattern, argument
   pattern, and optional return-type annotation. */
let detect =
    (pat: TermBase.Pat.t)
    : option(
        (TermBase.Pat.t, list(TermBase.Pat.t), option(TermBase.Typ.t)),
      ) => {
  let (inner_pat, ret_ty) =
    switch (IdTagged.term_of(pat)) {
    | Asc(inner, ret_ty) => (inner, Some(ret_ty))
    | _ => (pat, None)
    };
  match_inner_binder(inner_pat)
  |> Option.map(~f=((fn, args)) => (fn, args, ret_ty));
};

/* The name pattern of a let-binder: `f` for `f(args)...`, and otherwise the
   whole pattern. These are the names a `let` binds in its body; the
   parameters are bound in the definition only. */
let binder = (pat: TermBase.Pat.t): TermBase.Pat.t =>
  switch (detect(pat)) {
  | Some((f_name, _, _)) => f_name
  | None => pat
  };

/* The binder and definition of `let pat = def in ...` as written without the
   sugar. The `Fun` and (optional) `Asc` get fresh deterministic ids derived
   from adjacent surface ids, keeping the result stable across runs. */
let desugar =
    (pat: TermBase.Pat.t, def: TermBase.Exp.t)
    : (TermBase.Pat.t, TermBase.Exp.t) =>
  switch (detect(pat)) {
  | None => (pat, def)
  | Some((f_name, args, ret_ty)) =>
    let def_in_fun =
      switch (ret_ty) {
      | Some(ty) =>
        (Asc(def, ty): TermBase.Exp.term)
        |> IdTagged.fresh_deterministic(IdTagged.rep_id(ty))
      | None => def
      };
    let fun_exp =
      List.fold_right(
        args,
        ~f=
          (args, body) =>
            (Fun(args, body, None, None): TermBase.Exp.term)
            |> IdTagged.mk_internal([fun_id(args)]),
        ~init=def_in_fun,
      );
    (f_name, fun_exp);
  };

let surface_of = (pat: TermBase.Pat.t): list((Id.t, Id.t)) => {
  let rec spine = (pat: TermBase.Pat.t) =>
    switch (IdTagged.term_of(pat)) {
    | Ap(fn, written) =>
      let arg = argument(fn, written);
      let ap = IdTagged.rep_id(pat);
      let unit =
        Id.is_nullary_ap_flag(IdTagged.ids(written))
          ? [(IdTagged.rep_id(arg), ap)] : [];
      [(fun_id(arg), ap), ...unit] @ spine(fn);
    | _ => []
    };
  switch (IdTagged.term_of(pat)) {
  | Asc(inner, _) => spine(inner)
  | _ => spine(pat)
  };
};
