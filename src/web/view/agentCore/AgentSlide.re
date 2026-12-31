/* The editor and conversation move together as a slide is renamed or
   switched out. The enclosing mode supplies its stable address. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  editor: CellEditor.Model.t,
  agent: Agent.Model.t,
};

type calculate =
  (
    ~settings: Language.CoreSettings.t,
    ~autoprobe_mode: Haz3lcore.AutoProbe.t,
    ~is_edited: bool,
    CellEditor.Model.t
  ) =>
  CellEditor.Model.t;
let create = editor => {
  editor,
  agent: Agent.Utils.init(),
};

/* Worker results also need the calculation that derives test and probe
   data before the assistant builds its next context. */
let finish =
    (
      ~settings: Settings.t,
      ~background,
      ~calculate: calculate,
      agent,
      slide: t,
      updated: Updated.t(CellEditor.Model.t),
    ) => {
  let editor =
    if (background && !phys_equal(updated.model, slide.editor)) {
      calculate(
        ~settings=settings.core,
        ~autoprobe_mode=settings.autoprobe_mode,
        ~is_edited=updated.is_edit,
        updated.model,
      );
    } else {
      updated.model;
    };
  {
    ...updated,
    model: {
      agent,
      editor,
    },
    scroll: background ? Updated.Never : updated.scroll,
  };
};

let result = (~settings, ~background, ~calculate, action, slide: t) =>
  finish(
    ~settings,
    ~background,
    ~calculate,
    slide.agent,
    slide,
    CellEditor.Update.update(~settings, ResultAction(action), slide.editor),
  );

let update =
    (
      ~settings: Settings.t,
      ~schedule_action,
      ~background,
      ~calculate: calculate,
      action,
      slide: t,
    ) => {
  let (agent, updated) =
    Agent.Update.update(
      action,
      slide.agent,
      slide.editor,
      settings,
      schedule_action,
    );
  finish(~settings, ~background, ~calculate, agent, slide, updated);
};
