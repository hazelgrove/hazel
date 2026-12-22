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
  let save: t => unit;
  let s_of_sexp_opt: Sexplib.Sexp.t => list(option(t));
};
let get_and: (string => unit) => unit;
let sync_count: unit => unit;
let import: string => unit;
/* `now` is the time History was given, so that a replay makes the same undo
   steps. */
let update: (~now: float, Page.Update.t, Updated.t('a)) => unit;
let to_actions: unit => list(Page.Update.t);
let flatten_imports:
  (
    ~of_data: string => list((float, Page.Update.t)),
    list((float, Page.Update.t))
  ) =>
  list((float, Page.Update.t));
