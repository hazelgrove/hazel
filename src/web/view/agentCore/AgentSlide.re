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

/* Worker results also need the calculation that derives test and probe
   data before the assistant builds its next context. */
let finish =
    (
      ~settings: Settings.t,
      ~background,
      ~calculate,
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
  finish(~settings, ~background, ~calculate, agent, slide, updated);
};

/* A later edit may have superseded this snapshot's request. Recalculate
   only work that actually started, leaving unopened editors alone. */
let restore = (~settings: Settings.t, ~calculate, slide: t) => {
  let agent = AgentFlight.restore(slide.agent);
  let slide =
    phys_equal(agent, slide.agent)
      ? slide
      : {
        ...slide,
        agent,
      };
  let { editor, _ } = slide;
  let result = editor.result;
  switch (result.cached_settings) {
  | Calculated({ dynamics: true, _ })
      when EvalResult.Model.eval_is_pending(result) =>
    let editor =
      calculate(
        ~settings=settings.core,
        ~autoprobe_mode=settings.autoprobe_mode,
        ~is_edited=false,
        {
          ...editor,
          result: {
            ...result,
            cached_settings: Pending,
          },
        },
      );
    {
      ...slide,
      editor,
    };
  | Calculated(_)
  | Pending => slide
  };
};
