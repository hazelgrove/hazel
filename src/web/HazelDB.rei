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
   nothing is queued. A single save or removal is a batch too.
   Failed writes retry with later saves of the same keys. Independent saves
   have separate transactions and journal entries, even during replay.
   kv_clear is a separate operation, outside a batch. */
let kv_batch: (unit => unit) => unit;
let kv_remove: string => unit;
/* In a batch, a value can name other, immutable values. If another tab
   replaced the old value and collected any of those keys, the transaction
   restores them from the cache. The list is needed only on a conflict.
   A guard names a companion to restore if another tab deleted both.
   Changes to that companion alone do not veto the write.
   A list can supply reconcile(~writing, previous, stored). In a nonempty batch
   we check it even when unchanged locally. If another tab has changed
   the list, write the result of reconciling with the stored one. The
   predicate writing identifies keys included in this transaction. */
let kv_save:
  (
    ~dependencies: unit => list(string)=?,
    ~guard: string=?,
    ~reconcile:
      (~writing: string => bool, option(string), option(string)) => string=?,
    string,
    string
  ) =>
  unit;
let kv_get: string => option(string);
/* The last value read or committed by this tab, including a merged list. */
let kv_committed: string => option(string);
let kv_clear: (~callback: unit => unit=?, unit) => unit;
/* Delete keys identified as unreferenced in the same transaction that
   reads the store. The callback sees the result after journal replay. */
let kv_load_all:
  (
    ~unreferenced:
      (~get: string => option(string), list(string)) => list(string),
    ~replay_list:
      (
        ~get: string => option(string),
        ~writing: string => bool,
        string,
        option(string),
        string
      ) =>
      string,
    list((string, string)) => unit
  ) =>
  unit;
/* During a hide or close, record pending and final changes synchronously.
   All ordinary writes in a patch must match one prior state. Lists carry
   their previous and requested values for replay_list to merge with the
   stored list. Hiding changes neither the cache nor the last-saved editor.
   If another tab took the page's earlier journal, its changes may be in
   the store: the next journal applies with them or without them. */
let kv_journal: (unit => unit) => unit;
let journaling: unit => bool;
/* True when a key was written to an earlier journal entry of this tab
   that another tab took, so save gates must not skip an undo back to
   the pre-hide value. */
let kv_journaled: string => bool;

/* Browser state, exposed so tests can switch tabs on one database. */
type tab;
let tab: ref(tab);
let new_tab: unit => tab;
let kv_keys: unit => list(string);
let log_add: (string, string) => unit;
let log_get_all: (list(string) => unit) => unit;
let log_clear: (~callback: unit => unit=?, unit) => unit;
/* Suppress page-leave saves during reset. Reload only in the callback,
   after both clear transactions have committed. */
let clear_all: (~callback: unit => unit, unit) => unit;
