/* The editor and conversation move together as a slide is renamed or
   switched out. The enclosing mode supplies its stable address. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  editor: CellEditor.Model.t,
  agent: Agent.Model.t,
};

let create = editor => {
  editor,
  agent: Agent.Utils.init(),
};

let update =
    (
      ~settings: Settings.t,
      ~schedule_action,
      ~background,
      ~calculate,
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
  /* The page calculates the visible editor only. Check a background edit
     before the next tool dispatch, without consuming the visible debounce. */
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
