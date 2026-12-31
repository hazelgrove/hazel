module S = Language.BuiltinsADT.Shortcut;
module Model: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    committed: S.binding,
    pending: option(S.binding),
    isRecording: bool,
  };
};
let model_string: S.binding => string;
module M: ProjectorBase.Projector;
