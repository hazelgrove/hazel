module DB: {
  let add: (string, string) => unit;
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
  let save: t => unit;
  let write_import: (~add: (string, string) => unit, s) => unit;
};
let get_and: (string => unit) => unit;
let sync_count: unit => unit;
let read:
  (~from_export: string => string=?, string) => Result.t(Entry.s, string);
let import: string => unit;
let update: (Page.Update.t, Updated.t('a)) => unit;
let to_actions: unit => list(Page.Update.t);
