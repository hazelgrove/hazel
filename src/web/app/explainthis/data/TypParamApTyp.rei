/* `F(A)` or `F(A, B)`, a type function applied to type arguments. */
let typ_param_aps:
  (~callee_id: Haz3lcore.Id.t, ~arg_ids: list(Haz3lcore.Id.t)) =>
  ExplainThisForm.group;

/* `F(A, _)`, an application with deferred slots, one (id, is deferred)
   per slot; [kind] is the resulting type function's kind as written. */
let deferred_typ_param_aps:
  (
    ~callee_id: Haz3lcore.Id.t,
    ~slots: list((Haz3lcore.Id.t, bool)),
    ~kind: string
  ) =>
  ExplainThisForm.group;

/* `_` in a type application's argument slot. */
let deferral_typs: ExplainThisForm.group;

/* `A, B`, the argument group of a multi-argument type application. */
let typ_argss: (~arg_ids: list(Haz3lcore.Id.t)) => ExplainThisForm.group;
