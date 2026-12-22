[@deriving (show({ with_path: false }), sexp, yojson)]
type language_server =
  | ShowUseSites(string)
  | ShowReferences(string);
[@deriving (show({ with_path: false }), sexp, yojson)]
type read_action =
  | GetSyntax(Action.Structural.path)
  | GetStatics(Action.Structural.path)
  | GetContext(Action.Structural.path)
  | Select(string)
  | GetCanonical(string)
  | GetCompleteness
  | SelectorGetStatics(string)
  | SelectorGetContext(string);

[@deriving (show({ with_path: false }), sexp, yojson)]
type probe_action =
  | PlaceProbe(list(string))
  | RemoveProbe(list(string))
  | ToggleProbe(list(string));
[@deriving (show({ with_path: false }), sexp, yojson)]
type statics_action =
  | PlaceStatics(list(string))
  | RemoveStatics(list(string))
  | ToggleStatics(list(string));
[@deriving (show({ with_path: false }), sexp, yojson)]
type syntax_projector_action =
  | PlaceSyntaxProjector(Language.ProjectorKind.t, list(string))
  | RemoveSyntaxProjector(list(string))
  | ToggleSyntaxProjector(Language.ProjectorKind.t, list(string));
[@deriving (show({ with_path: false }), sexp, yojson)]
type action =
  | EditorAction(Action.Structural.t)
  | ReadAction(read_action)
  | LanguageServerAction(language_server)
  | InsertAtProgramBoundary(Action.Structural.insert_target, string)
  | WorkbenchAction(AgentWorkbench.Update.Action.BackendAction.action)
  | AgentContextAction(AgentContext.Update.action)
  | ProbeAction(probe_action)
  | StaticsAction(statics_action)
  | SyntaxProjectorAction(syntax_projector_action);
