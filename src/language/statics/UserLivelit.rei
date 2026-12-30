/* Livelits defined in the program, `let ^name = { ... }`: see the rules in
   UserLivelit.re. */

/* The livelit a `let` pattern `^name` binds: its name without the caret. */
let binder_name: Pat.t => option(string);

/* The signature a livelit definition is checked against, at its own Model,
   Action and Expansion, read where [ctx] is in scope. None when the
   definition is not a module literal. */
let signature: (Ctx.t, Exp.t) => option(Typ.t);

/* What that mark says: its words, and the code they end with. */
let not_module_message: (string, string);

/* The marks on [def] in `let ^x = def` when [signature] gives it none. */
let not_module: Exp.t => list(Mark.t);

/* The livelit `let ^name = def` binds, given the signature [signature] gave
   [def] and def elaborated, whose members the editor runs, if it gave one.
   With none, its types are unknown. */
let entry:
  (Ctx.t, ~name: string, ~id: Util.Id.t, option((Typ.t, Exp.t))) =>
  LivelitCtx.raw_livelit;

/* Where a pattern stands, for what `^x` in it binds. */
type binder =
  /* An expression's let's whole pattern, or what one wraps: `^x` binds a
     livelit. */
  | ExpLet
  /* A module item's let's whole pattern: marked, as a livelit is not yet
     defined in a module. */
  | ModuleLet
  /* Anywhere else: marked. */
  | NotLet;

/* The marks on a pattern variable and the ctx it is bound in, which binds it,
   with what it adds: `^x` binds a livelit only as an expression's let's whole
   pattern ([ExpLet]), and is marked anywhere else, where it shadows the
   livelit ^x with one of unknown types. */
let pattern_var:
  (Ctx.t, ~livelit_binder: binder, ~var: string, ~id: Util.Id.t) =>
  (list(Mark.t), Ctx.t);

/* `SpliceRef((id, value))`: the ref to the splice id, holding the value. */
let splice_ref: (string, Exp.t) => Exp.t;

/* A defined livelit's use's model argument, with each splice, or parens,
   where Model says SpliceRef read as `SpliceRef(("<id>", <the code>))`, so
   the code is typed and run in the client's scope as the ref's value. */
let expose_splice_refs: (~ctx: Ctx.t, ~model_t: Typ.t, Exp.t) => Exp.t;

let write_splice_refs:
  (
    ~ctx: Ctx.t,
    ~model_t: Typ.t,
    ~strip: Exp.t => Exp.t,
    ~write: Exp.t => Exp.t,
    Exp.t
  ) =>
  Exp.t;
/* Parenthesis tiles to reserve when loading a use before typing. */
let splice_candidates: Exp.t => Util.Id.Set.t;
let model_splice_ids: (~ctx: Ctx.t, ~model_t: Typ.t, Exp.t) => list(string);

/* A defined use calls the expand member of its binding. */
let expansion: (~name: string, Exp.t) => Exp.t;

/* Closed model data as written at a use. */
let model_value: (~written: Exp.t, ~elaborated: Exp.t) => bool;

/* init and update return a single evaluated term to write back. */
let runtime_model_value: Exp.t => bool;

let closed_model:
  (~elaborated: Exp.t=?, ~ctx: Ctx.t, ~model_t: Typ.t, Exp.t) => bool;
let closed_model_message: string;
