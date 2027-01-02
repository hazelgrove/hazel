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
/* How a modifier and a key are shown on this platform: ⌘ or Ctrl, ↩, F2. */
let mod_symbol: S.key_mod => string;
let key_symbol: string => string;
module M: ProjectorBase.Projector;
