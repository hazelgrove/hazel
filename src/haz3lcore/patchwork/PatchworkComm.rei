let is_in_iframe: unit => bool;
type remote_caret = {
  user_id: string,
  user_name: option(string),
  color: string,
  piece_id: Util.Id.t,
  shard_index: option(int),
  caret_offset: int,
  shape: option(Util.Direction.t),
  side: option(Util.Direction.t),
};
let get_remote_carets: unit => list((string, remote_caret));
/* Not used elsewhere yet; exported so they do not count as unused. */
module JsConvert: {
  type delta;
  let to_string: FlatDoc.Shape.t => string;
  let js_of_delta: delta => Ojs.t;
};
let send_state: (FlatConvert.Doc.t, FlatConvert.Doc.t) => unit;
let init_iframe: (Action.t => unit) => unit;
let send_caret:
  (
    Util.Id.t,
    option(int),
    int,
    option(Util.Direction.t),
    option(Util.Direction.t)
  ) =>
  unit;
