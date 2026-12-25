/* Opens the text of a share link, without writing over any scratchpad. */
let add_shared:
  (
    ~settings: Language.CoreSettings.t,
    ~name: string,
    ~text: string,
    SlideDeck.t
  ) =>
  SlideDeck.t;
/* Open the current URL's share in Scratch, if present. */
let integrate_share:
  (~settings: Language.CoreSettings.t, SlideDeck.t) => SlideDeck.t;
[@deriving (show({ with_path: false }), sexp, yojson)]
type t =
  | CellAction(CellEditor.Update.t)
  | RefreshStatics
  | AgentAction(Agent.Update.Action.t)
  | DrvAction(DerivationExerciseMode.Update.t)
  | SwitchSlide(int)
  | ResetCurrent
  | InitImportScratchpad(Js_of_ocaml.Js.t(Js_of_ocaml.File.file))
  | FinishImportScratchpad(option(string))
  | Export
  | Encode
  | AddSlide
  | AddDrvSlide
  | RenameSlide
  | DeleteSlide;
/* Parameters to set for a program, or clear for a derivation. */
let share_params: Slide.t => list((string, option(string)));
/* Cancel work on the old slide and select this index without taking an
   undo step. The caller opens the selected item according to its mode. */
let switch_to: int => Updated.t(int);
[@deriving (show({ with_path: false }), sexp, yojson)]
type new_slide_kind =
  | NewCode
  | NewDrv;
/* Append and select a blank slide. Scratch chooses a free name automatically.
   Documentation prompts for one and leaves the deck alone on cancellation. */
let add_new_slide:
  (
    ~kind: new_slide_kind,
    ~settings: Language.CoreSettings.t,
    ~is_documentation: bool,
    SlideDeck.t
  ) =>
  SlideDeck.t;
/* Handle the selected slide or a deck command and report its history,
   recalculation and save effects to the page. */
let update:
  (
    ~schedule_action: t => unit,
    ~settings: Settings.t,
    ~is_documentation: bool,
    t,
    SlideDeck.t
  ) =>
  Updated.t(SlideDeck.t);
/* Recalculate just the selected slide and schedule any worker replies. */
let calculate:
  (
    ~settings: Language.CoreSettings.t,
    ~autoprobe_mode: Haz3lcore.AutoProbe.t,
    ~schedule_action: t => unit,
    ~is_edited: bool,
    SlideDeck.t
  ) =>
  SlideDeck.t;
