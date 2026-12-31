module S = Language.BuiltinsADT.Shortcut;
type key_mod = S.key_mod = | Meta | Meta2 | Ctrl | Shift | Alt;
type binding = S.binding = | Unbound | Bound(list(key_mod), string);
type section =
  | General
  | Navigation
  | Selection
  | Projection
  | Refactoring
  | Formatting
  | Scratchpads
  | Export
  | Diagnostics
  | Settings;
let section_label: section => string;
[@deriving (show({ with_path: false }), sexp, yojson, enumerate)]
type t =
  | Undo
  | Redo
  | TydiAssistant
  | GoToDefinition
  | GoToPreviousProblem
  | GoToNextProblem
  | SelectCurrentTerm
  | SelectAll
  | ToggleSelectionFocus
  | SetSelectionFocusLeft
  | SetSelectionFocusRight
  | ExtendSelectionLeftByToken
  | ExtendSelectionRightByToken
  | Fold
  | Probe
  | AutoProbe
  | Statics
  | Livelit
  | Introduce
  | ApplyCompletion
  | TidySpacing
  | Reformat
  | AddNewCodeScratchpad
  | AddNewDerivationScratchpad
  | RenameCurrentScratchpad
  | DeleteCurrentScratchpad
  | ExportCurrentScratchpad
  | EncodeCurrentScratchpadInUrl
  | ExportForInit
  | ExportSubmission
  | ExportExerciseModule
  | ExportTransitionaryExerciseModule
  | RunBenchmark
  | ReparseCurrentEditor
  | ToggleStatics
  | ToggleCompletion
  | ToggleWarnings
  | CompletionDisplayQuiver
  | CompletionDisplayFlag
  | CompletionDisplayNone
  | ToggleShowWhitespace
  | ToggleCharacterLevelMouse
  | TogglePrintBenchmarks
  | ToggleDebugSidebar
  | ToggleDynamics
  | ToggleShowElaboration
  | ToggleShowFunctionBodies
  | ToggleShowCaseClauses
  | ToggleShowFixpoints
  | ToggleShowAscriptionSteps
  | ToggleShowLookupSteps
  | ToggleShowStepperFilters
  | ToggleShowHiddenSteps
  | ToggleShowSidebar
  | ToggleShowDocsFeedback;
type action_meta = {
  label: string,
  description: option(string),
  section,
  mdIcon: string,
  default_binding: binding,
};
let label: t => string;
let description: t => option(string);
let md_icon: t => string;
let default_binding: t => binding;
let in_section: section => list(t);
let populated_sections: list(section);
let section_string: t => option(string);
let default_hotkey: t => option(string);
let conflicts:
  (~overrides: list((string, option(string)))) => list(string);
let hotkey:
  (~overrides: list((string, option(string))), t) => option(string);
let key_label:
  (~overrides: list((string, option(string)))=?, t) => option(string);
/* Whether the action's key also works while a probe has the focus */
let works_in_probe: t => bool;
/* Whether the action's key also works in a projector's text or a dropdown */
let works_in_field: t => bool;
