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
  include ActionLog.Entry;

  let mk = (update): t => {
    (JsUtil.timestamp(), update);
  };

  let save = ((ts, action): t) =>
    DB.add(
      sprintf("%.0f", ts),
      (ts, action) |> sexp_of_t |> Sexplib.Sexp.to_string,
    );
};

let get_and = (f: string => unit): unit =>
  DB.get_all(entries => f("(" ++ String.concat(~sep=" ", entries) ++ ")"));

// Sync the cached count with the database
let sync_count = (): unit =>
  DB.get_all(entries => LogCount.set(List.length(entries)));

let import = entries =>
  DB.clear_and(() => {
    List.iter(entries, ~f=Entry.save);
    sync_count();
  });

let update = (action: Page.Update.t, result: Updated.t('a)): unit =>
  if (result.logged) {
    Entry.save(Entry.mk(action));
  };
