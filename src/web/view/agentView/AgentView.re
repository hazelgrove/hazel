open Virtual_dom.Vdom;
open Node;
open Util.WebUtil;

/* Where the coding agent is deliberately turned off. Each is a choice, not
   an editor nobody wired up, so each is named:
   - Tutorial and Exercises: the agent would do the student's work, and it
     could leak hidden tests and solutions;
   - Derivation: derivation slides (in Scratch or Documentation) get no AI
     assistance at all. */
type exclusion =
  | Tutorial
  | Exercises
  | Derivation;

let exclusion_message =
  fun
  | Tutorial => "The coding agent is not available in Tutorials."
  | Exercises => "The coding agent is not available in Exercises."
  | Derivation => "The coding agent is not available on derivation slides.";

/* The editor the agent works on, its agent, and how to route the agent's
   actions back to it. */
type target = {
  agent: Agent.Model.t,
  editor: CellEditor.Model.t,
  action: Agent.Update.Action.t => Editors.Update.t,
};

type availability =
  | Available(target)
  | Excluded(exclusion);

let availability = (editors: Editors.Model.t): availability =>
  switch (editors) {
  | Scratch(m)
  | Documentation(m) =>
    let { id, kind, _ }: ScratchMode.Scratchpad.t =
      List.nth_exn(m.scratchpads, m.current);
    switch (kind) {
    | Code({ editor, agent }) =>
      Available({
        agent,
        editor,
        action: a => Scratch(AgentAction(id, a)),
      })
    | Drv(_) => Excluded(Derivation)
    };
  | Config(m) =>
    let (config_type, { editor, agent }: ConfigurationMode.Model.slide) =
      ConfigurationMode.Model.get_current_slide(m);
    Available({
      agent,
      editor,
      action: a => Configuration(AgentAction(config_type, a)),
    });
  | Tutorial(_) => Excluded(Tutorial)
  | Exercises(_) => Excluded(Exercises)
  };

let view =
    (
      ~globals: Globals.t,
      ~editors_inject,
      ~editors: Editors.Model.t,
      ~signal: Editors.View.signal => 'a,
    )
    : Node.t => {
  let agent_globals = globals.settings.agent_globals;
  switch (agent_globals.active_screen) {
  | AgentGlobals.Model.MainMenu => AgentMainMenuView.view(~globals, ~signal)
  | AgentGlobals.Model.AgentChatInterface =>
    switch (availability(editors)) {
    | Available({ agent, editor, action }) =>
      ChatView.view(
        ~globals,
        ~agent_model=agent,
        ~agent_inject=a => editors_inject(action(a)),
        ~signal,
        ~code_with_statics=editor.editor,
        ~eval_result=editor.result,
      )
    | Excluded(exclusion) =>
      div(
        ~attrs=[clss(["chat-interface-placeholder"])],
        [text(exclusion_message(exclusion))],
      )
    }
  };
};
