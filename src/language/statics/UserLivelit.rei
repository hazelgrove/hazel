/* Livelits defined in the program, `let ^name = { ... }`: see the rules in
   UserLivelit.re. */

/* The livelit a `let` pattern `^name` binds: its name without the caret. */
let binder_name: Pat.t => option(string);

/* The signature a livelit definition is checked against, at its own Model,
   Action and Expansion, read where [ctx] is in scope. None when the
   definition is not a module literal. */
let signature: (Ctx.t, Exp.t) => option(Typ.t);

/* The livelit `let ^name = def` binds, given the signature [signature] gave
   [def] and def elaborated, whose members the editor runs. */
let entry:
  (
    Ctx.t,
    ~name: string,
    ~id: Util.Id.t,
    ~def_elab: Exp.t,
    Typ.t
  ) =>
  LivelitCtx.raw_livelit;
