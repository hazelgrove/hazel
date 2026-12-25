[@deriving (show({ with_path: false }), sexp, yojson)]
type code = {
  editor: CellEditor.Model.t,
  agent: Agent.Model.t,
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
[@deriving (show({ with_path: false }), sexp, yojson)]
type code_persistent = {
  editor: option(CellEditor.Model.persistent),
  agent: Agent.Persistent.t,
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type kind_persistent =
  | CodePersist(code_persistent)
  | DrvPersist(DerivationExerciseMode.Model.persistent);
[@deriving (show({ with_path: false }), sexp, yojson)]
type persistent = {
  name: string,
  kind: kind_persistent,
};
let persist: t => persistent;
let mk_code: (~name: string, ~editor: CellEditor.Model.t, unit) => t;
let blank_code: string => t;
let dormant_code: string => t;
let mk_drv: (~settings: 'a, string, DerivationExercise.spec) => t;
let blank_drv: (~settings: 'a, string) => t;
