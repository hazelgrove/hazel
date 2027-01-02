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

/* Worker results for a background slide need the EvalResult calculation
   that derives test and probe data before the assistant builds its next
   context, without recalculating statics under another slide's autoprobe
   mode. */
let result = (~settings: Settings.t, ~background, action, slide: t) => {
  let updated =
    CellEditor.Update.update(~settings, ResultAction(action), slide.editor);
  if (phys_equal(updated.model.result, slide.editor.result)) {
    {
      ...updated,
      model: slide,
      scroll: background ? Updated.Never : updated.scroll,
    };
  } else {
    let editor: CellEditor.Model.t =
      if (background) {
        let result =
          EvalResult.Update.calculate(
            ~settings={
              ...settings.core,
              assist: false,
            },
            ~queue_worker=None,
            ~is_edited=false,
            updated.model.editor.statics,
            updated.model.result,
          );
        {
          editor: {
            ...updated.model.editor,
            dynamics: EvalResult.Model.dynamics(result),
          },
          result,
        };
      } else {
        updated.model;
      };
    {
      ...updated,
      model: {
        agent: slide.agent,
        editor,
      },
      scroll: background ? Updated.Never : updated.scroll,
    };
  };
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
  finish(~settings, ~background, ~calculate, agent, slide, updated);
};

/* Undo and redo cancel the worker; the visible slide re-asks in calculate,
   while hidden slides that had started evaluating must re-ask here so their
   pending work resumes. Unopened editors stay untouched. */
let restore = (~settings: Settings.t, ~background, ~calculate, slide: t) => {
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
      when
        background
        && settings.core.dynamics
        && Option.is_none(editor.editor.statics.catch_up)
        && EvalResult.Model.must_ask_again(result) =>
    let editor =
      calculate(
        ~settings=settings.core,
        ~autoprobe_mode=settings.autoprobe_mode,
        ~is_edited=false,
        editor,
      );
    {
      ...slide,
      editor,
    };
  | Calculated(_)
  | Pending => slide
  };
};
