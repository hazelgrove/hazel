module Model: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    messages: list(string),
    is_playing: bool,
    current_step: int,
    total_steps: int,
    show_details: bool,
  };
};
let view:
  (~globals: Globals.t, ~model: Model.t, ~log_entries_count: int) =>
  Virtual_dom.Vdom.Node.t;
let log_error: string => unit;
