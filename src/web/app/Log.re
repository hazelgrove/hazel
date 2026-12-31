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

let get_and = (f: string => unit): unit =>
  DB.get_all(entries => f("(" ++ String.concat(~sep=" ", entries) ++ ")"));

// Sync the cached count with the database
let sync_count = (): unit =>
  DB.get_all(entries => LogCount.set(List.length(entries)));

let import = (data: string): unit =>
  /* Should be fine to fire saves concurrently? */
  DB.clear_and(() => {
    try(
      data
      |> Sexplib.Sexp.of_string
      |> Entry.s_of_sexp
      |> List.iter(~f=Entry.save)
    ) {
    | _ => printf("Log.Entry.import: Deserialization error")
    };
    // Sync count after import completes
    sync_count();
  });

let update = (action: Page.Update.t, result: Updated.t('a)): unit =>
  if (result.logged) {
    Entry.save(Entry.mk(action));
  };

let to_actions = () => {
  print_endline("HELLO??");
  let actions = ref([]);
  DB.get_all(entries => {
    print_endline(
      "num of entries: " ++ string_of_int(List.length(entries)),
    );
    entries
    |> List.iter(~f=entry_str =>
         try({
           let (_ts, action) =
             entry_str |> Sexplib.Sexp.of_string |> Entry.t_of_sexp;
           actions := [action, ...actions^];
         }) {
         | _ => print_endline("Log.to_actions: Deserialization error")
         }
       );
    actions := List.rev(actions^);
  });
  print_endline("num of actions: " ++ string_of_int(List.length(actions^)));
  actions^;
};

/* An imported submission already contains the preceding actions. Follow
   that file through the same reader, before resetting for replay. */
let read = file => {
  let entries = data =>
    Export.read(data, all =>
      all.log |> Sexplib.Sexp.of_string |> Entry.s_of_sexp
    );
  let rec inner = (log: Entry.s, acc: Entry.s) =>
    switch (log) {
    | [] => acc
    | [(_, Globals(FinishImportAll(Some(data)))), ..._] =>
      inner(List.rev(entries(data)), acc)
    | [x, ...rest] => inner(rest, [x, ...acc])
    };
  inner(List.rev(entries(file)), []);
};
