module DB: {
  let get_all: (list(string) => unit) => unit;
  let clear_and: (unit => unit) => unit;
};
module Entry: {
  [@deriving (show({ with_path: false }), yojson, sexp)]
  type timestamp = float;
  [@deriving (show({ with_path: false }), yojson, sexp)]
  type t = (timestamp, Page.Update.t);
  [@deriving (show({ with_path: false }), yojson, sexp)]
  type s = list(t);
  let mk: Page.Update.t => t;
  let save: (~redraw: unit => unit=?, ~editors: Editors.Model.t, t) => unit;
};
let get_and: (string => unit) => unit;
let sync_count: unit => unit;
let read:
  (~from_export: string => string=?, string) => Result.t(Entry.s, string);
let import: string => unit;
let update:
  (~redraw: unit => unit=?, Page.Update.t, Updated.t(History.Model.t)) => unit;
