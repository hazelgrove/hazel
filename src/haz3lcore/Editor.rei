module Model: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type state = Perform.state;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    root: Language.Sort.t,
    state,
    /* A successful action replaces the previous request. Only a new edit
       triggers probe effects. A deferred edit still awaits its completion. */
    pending_edit: [
      | `Idle
      | `Edited
      | `Awaiting_statics
    ],
    sample_source:
      option((Language.Dynamics.Map.t, Util.Id.Map.t(Language.Any.t))),
    syntax: CachedSyntax.t,
  };
  let mk: (Zipper.t, ~root: Language.Sort.t) => t;
  let refresh_ids: t => t;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type persistent = {
    root: Language.Sort.t,
    zipper: PersistentZipper.t,
  };
  let persist: t => persistent;
  let unpersist: persistent => t;
  let mk_persistent:
    (PersistentZipper.t, ~root: Language.Sort.t) => persistent;
  let to_string: t => string;
  let trailing_hole_ctx:
    (t, Language.Statics.Map.t) => option(Language.Ctx.t);
};
module Update: {
  type t = Action.t;
  let update_col_target:
    (~measured: Measured.t, Action.t, Model.state) => Model.state;
  let should_clear_buffer:
    (~settings: Language.CoreSettings.t, ~a: Action.t, Model.state) => bool;
  let clear_buffer:
    (
      ~settings: Language.CoreSettings.t,
      ~old_zipper: Zipper.t,
      ~old_statics: CachedStatics.t,
      ~old_dynamics: Language.Dynamics.Map.t,
      ~a: Action.t,
      Model.state,
      CachedSyntax.t
    ) =>
    (Model.state, CachedSyntax.t);
  let update:
    (
      ~scope: Perform.scope=?,
      ~settings: Language.CoreSettings.t,
      Action.t,
      CachedStatics.t,
      Language.Dynamics.Map.t,
      Model.t
    ) =>
    Action.Result.t(Model.t);
  let calculate:
    (
      ~settings: Language.CoreSettings.t,
      ~autoprobe_mode: AutoProbe.t,
      ~tail_probe: bool=?,
      ~is_edited: bool,
      CachedStatics.t,
      Language.Dynamics.Map.t,
      Model.t
    ) =>
    Model.t;
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type t = Model.t;
