[@deriving (show({ with_path: false }), sexp, yojson)]
type code = {
  editor: CellEditor.Model.t,
  agent: AgentModel.Model.t,
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type kind =
  | Code(code)
  | Drv(DerivationExerciseMode.Model.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  name: string,
  kind,
  dormant: bool,
};
/* A loaded program. Start a conversation unless restoring one. */
let mk_code:
  (
    ~name: string,
    ~editor: CellEditor.Model.t,
    ~agent: AgentModel.Model.t=?,
    unit
  ) =>
  t;
/* A new, empty expression editor. */
let blank_editor: unit => CellEditor.Model.t;
/* A loaded slide with a blank editor and new conversation. */
let blank_code: string => t;
/* A name for navigation. Load the contents before editing or saving. */
let dormant_code: string => t;
/* Open the given derivation in a slide. */
let mk_drv: (~settings: 'a, string, DerivationExercise.spec) => t;
/* An empty derivation named after the slide. */
let blank_drv: (~settings: 'a, string) => t;
