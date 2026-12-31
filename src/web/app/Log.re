/* Logging system for actions. Persists log via HazelDB shared database. */

open Util;

module DB = {
  let add = (key: string, value: string): unit => {
    LogCount.increment();
    HazelDB.log_add(key, value);
  };

  let get_all = HazelDB.log_get_all;

  let clear_and = (callback): unit => {
    LogCount.clear();
    HazelDB.log_clear(~callback, ());
  };
};

module Entry = {
  [@deriving (show({ with_path: false }), yojson, sexp)]
  type timestamp = float;

  [@deriving (show({ with_path: false }), yojson, sexp)]
  type t = (timestamp, Page.Update.t);

  [@deriving (show({ with_path: false }), yojson, sexp)]
  type s = list(t);

  let mk = (update): t => {
    (JsUtil.timestamp(), update);
  };

  let save = ((ts, action): t) =>
    DB.add(
      sprintf("%.0f", ts),
      (ts, action) |> sexp_of_t |> Sexplib.Sexp.to_string,
    );
};

let get_and = (f: string => unit): unit => {
  let export = entries => f("(" ++ String.concat(~sep=" ", entries) ++ ")");
  /* A tab that released its connection can still rescue the current work. */
  DB.get_all(
    ~unavailable=
      () =>
        if (JsUtil.confirm(
              "Hazel can't read the log. Export the submission without it?",
            )) {
          export([]);
        },
    export,
  );
};

// Sync the cached count with the database
let sync_count = (): unit => HazelDB.log_count(LogCount.set);

let decode = data => data |> Sexplib.Sexp.of_string |> Entry.s_of_sexp;

let prepare_import = data => {
  let entries = decode(data);
  () =>
    DB.clear_and(() => {
      List.iter(entries, ~f=Entry.save);
      sync_count();
    });
};

let update = (action: Page.Update.t, result: Updated.t('a)): unit =>
  if (result.logged) {
    Entry.save(Entry.mk(action));
  };

/* An imported submission already contains the preceding actions. Follow
   that file through the same reader, before resetting for replay. */
let read = file => {
  let entries = data => Export.read(data, all => decode(all.log));
  let rec inner = (log: Entry.s, acc: Entry.s) =>
    switch (log) {
    | [] => acc
    | [(_, Globals(FinishImportAll(Some(data)))), ..._] =>
      inner(List.rev(entries(data)), acc)
    | [x, ...rest] => inner(rest, [x, ...acc])
    };
  inner(List.rev(entries(file)), []);
};
