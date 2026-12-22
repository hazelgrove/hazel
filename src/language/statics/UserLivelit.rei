/* User-defined livelits: `let ^name = { ... }`. The definition's form is
   described in UserLivelit.re. */

/* The livelit bound by this let pattern, if any (bare name, no caret). */
let binder_name: TermBase.Pat.t => option(string);
let is_user_livelit: (Ctx.t, string) => bool;
/* The type of a surface member access, ^name.member. */
let member_ty: (Ctx.t, string, string) => TermBase.Typ.t;
/* The transition an interaction commits: ^name.update(model, action). */
let mk_update_redex:
  (~name: string, ~model_value: TermBase.Exp.t, ~action: TermBase.Exp.t) =>
  TermBase.Exp.t;
/* A projected use of a user-defined livelit: (bare name, model term). */
let use_parts: (Ctx.t, TermBase.Exp.t) => option((string, TermBase.Exp.t));
/* Also computes view(model) in the main run, sampled at the projector's id. */
let instrument_view:
  (
    ~projector_id: Id.t,
    ~name: string,
    ~model: TermBase.Exp.t,
    TermBase.Exp.t
  ) =>
  TermBase.Exp.t;
/* The livelit a definition binds, from its surface and elaborated forms. */
let mk:
  (
    ~name: string,
    ~id: Id.t,
    ~def_user: TermBase.Exp.t,
    ~def_elab: TermBase.Exp.t,
    ~def_ty: TermBase.Typ.t
  ) =>
  result(LivelitCtx.raw_livelit, Mark.livelit_def_error);
