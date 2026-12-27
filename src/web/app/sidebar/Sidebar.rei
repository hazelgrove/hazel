/* The sidebar: its tab bar and whichever panel is open. */

/* The panel showing in `mode`, or None if its sidebar is closed or its
   selected panel is unavailable (see Settings.Model.panel_available). */
let active_panel:
  (
    ~mode: EditorMode.t,
    ~settings: Settings.Model.t,
    ~tutorial_reference: option(TutorialReferencePanel.context)
  ) =>
  option(SidebarModel.Settings.panel);

let view:
  (
    ~globals: Globals.t,
    ~cursor: Cursor.cursor(Editors.Update.t),
    ~explain_this_inject: ExplainThisUpdate.update => Ui_effect.t(unit),
    ~explainThisModel: ExplainThisModel.t,
    ~log_model: LogSidebar.Model.t,
    ~log_count: int,
    ~editors_inject: Editors.Update.t => Ui_effect.t(unit),
    ~editors: Editors.Model.t,
    ~selection: Editors.Selection.t,
    ~editor: CodeWithStatics.Model.t,
    ~inspected: option(Language.Info.t),
    ~problem_collection: Haz3lcore.ProblemCollection.problem_collection,
    ~signal: Editors.View.signal => Ui_effect.t(unit),
    ~tutorial_reference: option(TutorialReferencePanel.context)
  ) =>
  Virtual_dom.Vdom.Node.t;
