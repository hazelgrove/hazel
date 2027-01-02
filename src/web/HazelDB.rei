let db_name_for_branch: string => string;

[@deriving sexp]
type stamp = (string, int);
let unstamped: stamp;
let stamp_equal: (stamp, stamp) => bool;
let is_own_newer: (~writer: string, ~seq: int, option(stamp)) => bool;
let is_own_earlier: (~writer: string, ~seq: int, option(stamp)) => bool;

/* Context handed to a transaction's `apply` and `journal` callbacks. `base` is
   the record this tab last wrote or loaded, and `before` the value the key had
   in this tab then, without what was merged in from other tabs. `view` is the
   value to save: the newest one, if a later transaction was saved first. */
type tx_ctx = {
  writer: string,
  seq: int,
  next_seq: unit => int,
  base: string => option((stamp, string)),
  before: string => option(string),
  found: string => option((stamp, string)),
  view: string => option(string),
  ops: list((string, option(string))),
};

type write_op = (string, stamp, option(string));

let kv_batch: (unit => unit) => unit;
let kv_remove: string => unit;
let kv_save: (string, string) => unit;

/* One stamped IndexedDB transaction (used by SlideStore for a slide or list).
   `id` identifies the unit, a key, so a newer save merges its `ops` over an
   uncommitted one. So does a save that deletes that key. `ops` and `cache` apply immediately to the cache.
   `journal` returns candidate localStorage encodings (largest to smallest). */
let kv_tx:
  (
    ~id: string,
    ~read: list(string),
    ~ops: list((string, option(string))),
    ~cache: list((string, option(string)))=?,
    ~apply: tx_ctx => list(write_op),
    ~journal: tx_ctx => list(string),
    unit
  ) =>
  unit;

let kv_get: string => option(string);
let kv_committed: string => option(string);
let kv_dirty: string => bool;
let kv_clear: (~callback: unit => unit=?, unit) => unit;

let kv_load_all:
  (
    ~unreferenced:
      (~get: string => option(string), list(string)) => list(string),
    ~replay: (string => option((stamp, string)), string) => list(write_op),
    list((string, string)) => unit
  ) =>
  unit;

let kv_journal: (unit => unit) => unit;
let journaling: unit => bool;

/* Browser state, exposed so tests can switch tabs on one database. */
type tab;
let tab: ref(tab);
let new_tab: unit => tab;
let kv_keys: unit => list(string);
let log_add: (string, string) => unit;
let log_get_all: (list(string) => unit) => unit;
let log_clear: (~callback: unit => unit=?, unit) => unit;
let clear_all: (~callback: unit => unit, unit) => unit;
