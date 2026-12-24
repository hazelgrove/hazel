module Model: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type state = Perform.state;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    root: Language.Sort.t,
    state,
    syntax: CachedSyntax.t,
    tydi_pending: bool,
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
      ~settings: Language.CoreSettings.t,
      Action.t,
      CachedStatics.t,
      Language.Dynamics.Map.t,
      Model.t
    ) =>
    Action.Result.t(Model.t);
  /* ~statics_fresh: whether `statics` were computed for the current text, so
   * that a completion waiting for them can be offered. Pass it when the
   * caller tracks statics deferral; without it, statics count as fresh when
   * their info map is not the one last used here. */
  let calculate:
    (
      ~settings: Language.CoreSettings.t,
      ~autoprobe_mode: AutoProbe.t,
      ~is_edited: bool,
      ~statics_fresh: bool=?,
      ~run: Language.Dynamics.run,
      CachedStatics.t,
      Language.Dynamics.Map.t,
      Model.t
    ) =>
    Model.t;
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type t = Model.t;
