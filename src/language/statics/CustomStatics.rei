/* Statics for the builtins whose result type depends on the labels written at
   the call site, and so cannot be given as an ordinary arrow type:
   `project_labels`, `omit_labels`, `omit_all_labels`,
   `group_by_label` and `to_lvs`, all defined in BuiltinsTupleOperations.
   Each carries a `Ctx.custom_statics` tag on its context entry, and that tag
   selects the rule applied here.

   The checking rules take the enclosing statics as a module. They cannot call
   Statics directly because Statics calls them. */

/* Names of builtins taking label arguments after the receiver. */
let label_builtins: list(string);

/* Once the head is resolved, read label positions in full and partial calls. */
let read_call: (Ctx.custom_statics, Exp.t) => Exp.term;

/* Both report a written label on an argument of a builtin that reads its
   arguments by position. A partial application takes repeated labels away, so it
   is also given its arguments `as_written`, with all the labels to mark. */
let custom_statics_deferred_ap:
  (
    ~annotation: IdTagged.IdTag.t,
    ~ctx: Ctx.t,
    ~ana: Typ.t,
    ~fn_info: Info.exp,
    Ctx.custom_statics,
    (module StaticsBase.ExpressionStatics),
    StaticsBase.Map.t,
    ~as_written: list(TupleEntry.t(Exp.t)),
    list(TupleEntry.t(Exp.t))
  ) =>
  (Info.exp, Exp.t, StaticsBase.Map.t);

let custom_statics_ap:
  (
    Ctx.custom_statics,
    (module StaticsBase.ExpressionStatics),
    ~annotation: IdTagged.IdTag.t,
    ~fn_info: Info.exp,
    ~ctx: Ctx.t,
    StaticsBase.Map.t,
    Exp.t
  ) =>
  (Info.exp, Exp.t, StaticsBase.Map.t);
