let is_livelit_name: string => bool;
let binder_name: TermBase.Pat.t => option(string);
let strip_parens: LivelitCtx.model_exp => LivelitCtx.model_exp;
let ap_arg: LivelitCtx.model_exp => option(LivelitCtx.model_exp);
let pat_name: TermBase.Pat.t => option(string);
type def = {
  members: list((string, LivelitCtx.model_exp)),
  model_t: Typ.t,
  action_t: Typ.t,
  expansion_t: Typ.t,
  tparam: option(string),
  vparam: bool,
};
let pp_def: (Format.formatter, def) => unit;
let show_def: def => string;
let required_members: list(string);
let required_types: list(string);
let module_members: list(Mod.t) => list((string, LivelitCtx.model_exp));
let missing: (list(string), list((string, 'a))) => list(string);
let is_splice_ref_ty: Typ.t => bool;
let labeled_ty: (list(Typ.t), string) => option(Typ.t);
let pair_value_ty: Typ.t => option(Typ.t);
let realized_livelit_sig:
  (~ctx: Ctx.t, ~types: list((string, Typ.t))) => option(Typ.t);
let detect:
  (~ctx: Ctx.t, ~m: StaticsBase.Map.t, LivelitCtx.model_exp) =>
  result(def, Mark.t);
let livelit_ana_ty:
  (~ctx: Ctx.t, ~m: StaticsBase.Map.t, LivelitCtx.model_exp) => option(Typ.t);
let unknown: unit => Grammar.typ_t(IdTagged.IdTag.t);
let shape_of: LivelitCtx.model_exp => option(Util.ProjectorShape.t);
let default_shape: Util.ProjectorShape.t;
let expose_splice_refs:
  (~ctx: Ctx.t, ~model_t: Typ.t, LivelitCtx.model_exp) => LivelitCtx.model_exp;
let mk_expand_dot_def:
  (~def: LivelitCtx.model_exp, ~expansion_t: Typ.t, LivelitCtx.model_exp) =>
  option(Grammar.exp_t(IdTagged.IdTag.t));
let mk_expand_dot:
  (~name: string, ~expansion_t: Typ.t, LivelitCtx.model_exp) =>
  option(Grammar.exp_t(IdTagged.IdTag.t));
let runtime_ref: LivelitCtx.raw_livelit => LivelitCtx.model_exp;
let requalify:
  (~module_name: string, LivelitCtx.raw_livelit) => LivelitCtx.raw_livelit;
let path_key: LivelitCtx.model_exp => option(string);
let head_key: LivelitCtx.model_exp => option(string);
let ap_head: LivelitCtx.model_exp => option((string, option(Typ.t)));
let ap_head_key: LivelitCtx.model_exp => option(string);
let strip_value: LivelitCtx.model_exp => LivelitCtx.model_exp;
let of_ctr: LivelitCtx.model_exp => option((string, LivelitCtx.model_exp));
let ref_id: LivelitCtx.model_exp => option(string);
let blank_refs: LivelitCtx.model_exp => LivelitCtx.model_exp;
let splice_code:
  (LivelitCtx.model_exp, string) => option(LivelitCtx.model_exp);
let run_macro_expand:
  (~def_elab: LivelitCtx.model_exp, ~model: LivelitCtx.model_exp) =>
  option((LivelitCtx.model_exp, list(string)));
let is_user_livelit: (Ctx.t, string) => bool;
let member_ty: (Ctx.t, string, string) => Typ.t;
let strip_use: LivelitCtx.model_exp => LivelitCtx.model_exp;
let use_parts:
  (~elab: LivelitCtx.model_exp=?, Ctx.t, LivelitCtx.model_exp) =>
  option((LivelitCtx.model_exp, LivelitCtx.model_exp));
let instrument_view:
  (
    ~projector_id: Id.t,
    ~def: LivelitCtx.model_exp,
    ~model: LivelitCtx.model_exp,
    LivelitCtx.model_exp
  ) =>
  LivelitCtx.model_exp;
let mk:
  (
    ~ctx: Ctx.t,
    ~m: StaticsBase.Map.t,
    ~name: string,
    ~id: Id.t,
    ~def_user: LivelitCtx.model_exp,
    ~def_elab: LivelitCtx.model_exp
  ) =>
  (option(LivelitCtx.raw_livelit), list(Mark.t));
let instantiate:
  (~name: string, ~id: Id.t, ~ty: Typ.t, LivelitCtx.raw_livelit) =>
  option(LivelitCtx.raw_livelit);
let apply_args:
  (
    ~name: string,
    ~id: Id.t,
    ~args: LivelitCtx.model_exp,
    ~runtime: LivelitCtx.model_exp=?,
    LivelitCtx.raw_livelit
  ) =>
  option(LivelitCtx.raw_livelit);
let at_type:
  (~name: string, ~id: Id.t, ~ty: option(Typ.t), LivelitCtx.raw_livelit) =>
  option(LivelitCtx.raw_livelit);
let macro_expansion_mark:
  (
    Ctx.t,
    ~expansion: Typ.t,
    ~splices: list(Typ.t),
    ~code: Typ.t,
    ~code_has_error: bool
  ) =>
  list(Mark.t);
let expansion_mark: (Ctx.t, ~declared: Typ.t, ~actual: Typ.t) => list(Mark.t);
