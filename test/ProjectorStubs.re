/* For projector tests that do not need to render embedded types or syntax. */
open Haz3lcore.ProjectorBase;
open Virtual_dom.Vdom;

let view_typ: View.typ =
    (~against as _=?, ~ctx as _, ~together as _=?, ~of_constructor as _=?, _) => Node.none;
let view_seg: View.seg =
    (
      ~background as _=?,
      ~classes as _=?,
      ~text_only as _=?,
      ~bare as _=?,
      _,
      _,
    ) => Node.none;

/* A syntax projector in an active editor. Record only actions whose
   effects actually run, in the order the editor would receive them. */
let syntax_args = (~kind, ~model, ~info, ~local, ~on_syntax): View.args(_, _) => {
  let send = (action: external_action) =>
    switch (action) {
    | SetSyntax(seg) => on_syntax(seg)
    | SampleFocus(_)
    | Probe(_)
    | Remove
    | Escape(_)
    | EscapeToLineEnd(_)
    | JoinTextLines(_)
    | FocusById(_) =>
      Alcotest.fail("the projector sent something other than syntax")
    };
  {
    model,
    info,
    local: Effect.of_sync_fun(local),
    parent: Effect.of_sync_fun(send),
    view_typ,
    view_seg,
    status: {
      kind,
      sort: Exp,
      editor_active: true,
      indication: None,
      selected: false,
      error: false,
      warning: false,
    },
    core_settings: Language.CoreSettings.on,
  };
};
