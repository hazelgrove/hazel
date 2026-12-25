/* Opens the text of a share link, without writing over any scratchpad. */
let add_shared:
  (
    ~settings: Language.CoreSettings.t,
    ~name: string,
    ~text: string,
    SlideDeck.t
  ) =>
  SlideDeck.t;
let integrate_share: (~settings: Language.CoreSettings.t, SlideDeck.t) => SlideDeck.t;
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
let export_scratch_slide: SlideDeck.t => unit;
let share_params: Slide.t => list((string, option(string)));
let encode_scratch_slide: SlideDeck.t => unit;
[@deriving (show({ with_path: false }), sexp, yojson)]
type new_slide_kind =
  | NewCode
  | NewDrv;
let add_new_slide:
  (
    ~kind: new_slide_kind,
    ~settings: Language.CoreSettings.t,
    SlideDeck.t,
    bool
  ) =>
  SlideDeck.t;
let update:
  (
    ~schedule_action: t => unit,
    ~settings: Settings.t,
    ~is_documentation: bool,
    t,
    SlideDeck.t
  ) =>
  Updated.t(SlideDeck.t);
let calculate:
  (
    ~settings: Language.CoreSettings.t,
    ~autoprobe_mode: Haz3lcore.AutoProbe.t,
    ~schedule_action: t => unit,
    ~is_edited: bool,
    SlideDeck.t
  ) =>
  SlideDeck.t;
