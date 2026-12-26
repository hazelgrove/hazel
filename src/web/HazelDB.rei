module IDBStore: {
  type store =
    Ezjs_min.t(
      Ezjs_idb.Types.iDBObjectStore(
        Ezjs_idb.StringTr.js,
        Ezjs_idb.StringTr.js,
      ),
    );
  type keys =
    Ezjs_idb.Store(Ezjs_idb.StringTr)(Ezjs_idb.StringTr).keys =
      | K(Ezjs_idb.StringTr.t)
      | KR(Ezjs_min.t(Ezjs_idb.Types.iDBKeyRange(Ezjs_idb.StringTr.js)));
  let create:
    (
      ~options: Ezjs_idb.db_options=?,
      Ezjs_min.t(Ezjs_idb.Types.iDBDatabase),
      string
    ) =>
    store;
  let store:
    (
      ~mode: Ezjs_idb.mode=?,
      Ezjs_min.t(Ezjs_idb.Types.iDBDatabase),
      string
    ) =>
    store;
  let add:
    (
      ~callback: Ezjs_idb.StringTr.t => unit=?,
      ~error:
        Js_of_ocaml.Js.t(Ezjs_idb.Types.iDBRequest(Ezjs_idb.StringTr.js)) =>
        unit
          =?,
      ~key: Ezjs_idb.StringTr.t=?,
      store,
      Ezjs_idb.StringTr.t
    ) =>
    unit;
  let put:
    (
      ~callback: Ezjs_idb.StringTr.js => unit=?,
      ~error:
        Js_of_ocaml.Js.t(Ezjs_idb.Types.iDBRequest(Ezjs_idb.StringTr.js)) =>
        unit
          =?,
      ~key: Ezjs_idb.StringTr.t=?,
      store,
      Ezjs_idb.StringTr.t
    ) =>
    unit;
  let range:
    (
      ~olower: bool=?,
      ~oupper: bool=?,
      ~lower: Ezjs_idb.StringTr.t=?,
      ~upper: Ezjs_idb.StringTr.t=?,
      unit
    ) =>
    keys;
  let count:
    (
      ~error: Js_of_ocaml.Js.t(Ezjs_idb.Types.iDBRequest(int)) => unit=?,
      ~key: keys=?,
      store,
      int => unit
    ) =>
    unit;
  let get:
    (
      ~error:
        Js_of_ocaml.Js.t(
          Ezjs_idb.Types.iDBRequest(Ezjs_min.aopt(Ezjs_idb.StringTr.js)),
        ) =>
        unit
          =?,
      Ezjs_min.t(
        Ezjs_idb.Types.iDBObjectStore(
          Ezjs_idb.StringTr.js,
          Ezjs_idb.StringTr.js,
        ),
      ),
      option(Ezjs_idb.StringTr.t) => unit,
      keys
    ) =>
    unit;
  let get_all:
    (
      ~error:
        Js_of_ocaml.Js.t(
          Ezjs_idb.Types.iDBRequest(
            Ezjs_min.t(Ezjs_min.js_array(Ezjs_idb.StringTr.js)),
          ),
        ) =>
        unit
          =?,
      ~key: keys=?,
      ~count: int=?,
      Ezjs_min.t(
        Ezjs_idb.Types.iDBObjectStore(
          Ezjs_idb.StringTr.js,
          Ezjs_idb.StringTr.js,
        ),
      ),
      list(Ezjs_idb.StringTr.t) => unit
    ) =>
    unit;
  let get_key:
    (
      ~error:
        Js_of_ocaml.Js.t(
          Ezjs_idb.Types.iDBRequest(Ezjs_min.aopt(Ezjs_idb.StringTr.js)),
        ) =>
        unit
          =?,
      Ezjs_min.t(Ezjs_idb.Types.iDBObjectStore(Ezjs_idb.StringTr.js, 'a)),
      option(Ezjs_idb.StringTr.t) => unit,
      keys
    ) =>
    unit;
  let get_all_keys:
    (
      ~error:
        Js_of_ocaml.Js.t(
          Ezjs_idb.Types.iDBRequest(
            Ezjs_min.t(Ezjs_min.js_array(Ezjs_idb.StringTr.js)),
          ),
        ) =>
        unit
          =?,
      ~key: keys=?,
      ~count: int=?,
      Ezjs_min.t(Ezjs_idb.Types.iDBObjectStore(Ezjs_idb.StringTr.js, 'a)),
      list(Ezjs_idb.StringTr.t) => unit
    ) =>
    unit;
  let delete:
    (
      ~callback: Ezjs_min.aopt(unit) => unit=?,
      ~error:
        Js_of_ocaml.Js.t(Ezjs_idb.Types.iDBRequest(Ezjs_min.aopt(unit))) =>
        unit
          =?,
      Ezjs_min.t(Ezjs_idb.Types.iDBObjectStore(Ezjs_idb.StringTr.js, 'a)),
      keys
    ) =>
    unit;
  let iter:
    (
      ~error:
        Js_of_ocaml.Js.t(
          Ezjs_idb.Types.iDBRequest(
            Ezjs_min.aopt(
              Ezjs_min.t(
                Ezjs_idb.Types.iDBCursorWithValue(
                  Ezjs_idb.StringTr.js,
                  Ezjs_idb.StringTr.js,
                ),
              ),
            ),
          ),
        ) =>
        unit
          =?,
      ~key: keys=?,
      ~direction: Ezjs_idb.direction=?,
      Ezjs_min.t(
        Ezjs_idb.Types.iDBObjectStore(
          Ezjs_idb.StringTr.js,
          Ezjs_idb.StringTr.js,
        ),
      ),
      (Ezjs_idb.StringTr.t, Ezjs_idb.StringTr.t) => unit
    ) =>
    unit;
  let fold:
    (
      ~error:
        Js_of_ocaml.Js.t(
          Ezjs_idb.Types.iDBRequest(
            Ezjs_min.aopt(
              Ezjs_min.t(
                Ezjs_idb.Types.iDBCursorWithValue(
                  Ezjs_idb.StringTr.js,
                  Ezjs_idb.StringTr.js,
                ),
              ),
            ),
          ),
        ) =>
        unit
          =?,
      ~key: keys=?,
      ~direction: Ezjs_idb.direction=?,
      Ezjs_min.t(
        Ezjs_idb.Types.iDBObjectStore(
          Ezjs_idb.StringTr.js,
          Ezjs_idb.StringTr.js,
        ),
      ),
      (Ezjs_idb.StringTr.t, Ezjs_idb.StringTr.t, 'a) => 'a,
      'a,
      'a => unit
    ) =>
    unit;
  let iter_keys:
    (
      ~error:
        Js_of_ocaml.Js.t(
          Ezjs_idb.Types.iDBRequest(
            Ezjs_min.aopt(
              Ezjs_min.t(
                Ezjs_idb.Types.iDBCursor(
                  Ezjs_idb.StringTr.js,
                  Ezjs_idb.StringTr.js,
                ),
              ),
            ),
          ),
        ) =>
        unit
          =?,
      ~key: keys=?,
      ~direction: Ezjs_idb.direction=?,
      Ezjs_min.t(
        Ezjs_idb.Types.iDBObjectStore(
          Ezjs_idb.StringTr.js,
          Ezjs_idb.StringTr.js,
        ),
      ),
      Ezjs_idb.StringTr.t => unit
    ) =>
    unit;
  let fold_keys:
    (
      ~error:
        Js_of_ocaml.Js.t(
          Ezjs_idb.Types.iDBRequest(
            Ezjs_min.aopt(
              Ezjs_min.t(
                Ezjs_idb.Types.iDBCursor(
                  Ezjs_idb.StringTr.js,
                  Ezjs_idb.StringTr.js,
                ),
              ),
            ),
          ),
        ) =>
        unit
          =?,
      ~key: keys=?,
      ~direction: Ezjs_idb.direction=?,
      Ezjs_min.t(
        Ezjs_idb.Types.iDBObjectStore(
          Ezjs_idb.StringTr.js,
          Ezjs_idb.StringTr.js,
        ),
      ),
      (Ezjs_idb.StringTr.t, 'a) => 'a,
      'a,
      'a => unit
    ) =>
    unit;
  let clear:
    (
      ~error:
        Js_of_ocaml.Js.t(Ezjs_idb.Types.iDBRequest(Ezjs_min.aopt(unit))) =>
        unit
          =?,
      ~callback: unit => unit=?,
      Ezjs_min.t(
        Ezjs_idb.Types.iDBObjectStore(
          Ezjs_idb.StringTr.js,
          Ezjs_idb.StringTr.js,
        ),
      )
    ) =>
    unit;
  let create_index_options:
    Ezjs_idb.index_options => Ezjs_min.t(Ezjs_idb.Types.create_index_options);
  let create_index:
    (
      ~options: Ezjs_idb.index_options=?,
      Ezjs_min.t(
        Ezjs_idb.Types.iDBObjectStore(
          Ezjs_idb.StringTr.js,
          Ezjs_idb.StringTr.js,
        ),
      ),
      string,
      string
    ) =>
    Ezjs_min.t(
      Ezjs_idb.Types.iDBIndex(Ezjs_idb.StringTr.js, Ezjs_idb.StringTr.js),
    );
  let delete_index:
    (
      Ezjs_min.t(
        Ezjs_idb.Types.iDBObjectStore(
          Ezjs_idb.StringTr.js,
          Ezjs_idb.StringTr.js,
        ),
      ),
      string
    ) =>
    unit;
  let get_index:
    (
      Ezjs_min.t(
        Ezjs_idb.Types.iDBObjectStore(
          Ezjs_idb.StringTr.js,
          Ezjs_idb.StringTr.js,
        ),
      ),
      string
    ) =>
    Ezjs_min.t(
      Ezjs_idb.Types.iDBIndex(Ezjs_idb.StringTr.js, Ezjs_idb.StringTr.js),
    );
};
type db = Ezjs_min.t(Ezjs_idb.Types.iDBDatabase);
let db_name_for_branch: string => string;
/* Puts and removals in one batch land in one IndexedDB transaction,
   all or none. Reads see preceding changes immediately. Nested calls
   join the outer batch. If its callback raises the cache rolls back and
   nothing is queued. Failed transactions are retried on the next save.
   During kv_journal, a batch and any outstanding batches are recorded
   together and replayed only against a whole matching database snapshot.
   kv_clear is a separate operation, outside a batch. */
let kv_batch: (unit => unit) => unit;
let kv_remove: string => unit;
/* In a batch, a value can name other, immutable values. If another tab
   replaced the old value and collected any of those keys, the transaction
   restores them from the cache. The list is needed only on a conflict.
   A guard names another key that must still match to replay the journal,
   even when the save didn't change that key. */
let kv_save:
  (~dependencies: unit => list(string)=?, ~guard: string=?, string, string) =>
  unit;
let kv_get: string => option(string);
let kv_clear: (~callback: unit => unit=?, unit) => unit;
let kv_load_all: (list((string, string)) => unit) => unit;
/* Runs `save` (which calls kv_save) with its writes going to the journal,
   after those still on their way to the database. */
let kv_journal: (unit => unit) => unit;
/* The in-memory key-value cache; exposed so tests can reset it. */
let cache: ref(Util.Maps.StringMap.t(string));
/* What the database holds, as far as this tab knows; exposed so tests can
   reset it. */
let committed: ref(Util.Maps.StringMap.t(string));
/* Writes queued but not yet committed or aborted, by key, and clears. */
let pending: ref(Util.Maps.StringMap.t(int));
let pending_clears: ref(int);
/* Set by clear_all, which every caller follows with a reload. */
let saves_suspended: ref(bool);
/* The unload journal: localStorage entries, scoped to this build's
   database, for saves made while the page unloads. */
let journal_prefix: string;
let journaling: ref(bool);
/* Journaled values by key */
let journaled: ref(Util.Maps.StringMap.t(string));
let journal_entry: (~base: option(string), string) => string;
/* A write of `key` committed: rebase or drop its journal entry. */
let kv_committed: (string, string) => unit;
/* A clear committed: rebase journaled entries onto the empty store. */
let kv_cleared: unit => unit;
/* Moves a previous page's journal into the cache and the database. */
let recover_journal: unit => unit;
let log_add: (string, string) => unit;
let log_get_all: (list(string) => unit) => unit;
let log_clear: (~callback: unit => unit=?, unit) => unit;
let clear_all: (~callback: unit => unit=?, unit) => unit;
