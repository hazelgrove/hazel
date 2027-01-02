/* Logging system for actions. Persists log via HazelDB shared database. */

open Util;

module DB = {
  let get_all = HazelDB.log_get_all;
  let clear_and = callback =>
    HazelDB.log_replace(
      ~failed=() => Store.report("Could not clear the action log."),
      ~committed=
        () => {
          LogCount.clear();
          callback();
        },
      [],
    );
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

  let serialize = entry => entry |> sexp_of_t |> Sexplib.Sexp.to_string;
  let save = entry =>
    HazelDB.log_append(
      ~failed=() => Store.report("Could not save the latest action."),
      ~committed=LogCount.increment,
      serialize(entry),
    );
};

let get_and = (f: string => unit): unit =>
  DB.get_all(entries => f("(" ++ String.concat(~sep=" ", entries) ++ ")"));

// Sync the cached count with the database
let sync_count = (): unit =>
  DB.get_all(entries => LogCount.set(List.length(entries)));

/* A complete import replaces the preceding history. A broken import
   inside a replay is itself one unreadable action. */
let flatten_imports = (~of_data, log: Entry.s) => {
  let rec inner = (log: Entry.s, acc) =>
    switch (log) {
    | [] => acc
    | [(_t, Globals(FinishImportAll(Some(data)))), ...rest] =>
      switch (of_data(data)) {
      | Some(entries) => inner(List.rev(entries), acc)
      | None => inner(rest, acc)
      }
    | [x, ...rest] => inner(rest, [x, ...acc])
    };
  inner(List.rev(log), []);
};

let report_omissions = count =>
  if (count > 0) {
    Store.report(
      "Left out "
      ++ Int.to_string(count)
      ++ (count == 1 ? " entry" : " entries")
      ++ " of the action log that could not be read.",
    );
  };

/* Only a list delimits entries safely. Count omissions across the whole
   replay, including the logs inside previous imports. */
let read = (~from_export=?, data) => {
  let omitted = ref(0);
  let keep = parse =>
    switch (Result.try_with(parse)) {
    | Ok(value) => Some(value)
    | Error(_) =>
      incr(omitted);
      None;
    };
  let entries = text =>
    switch (Sexplib.Sexp.of_string(text)) {
    | List(items) =>
      List.filter_map(items, ~f=item => keep(() => Entry.t_of_sexp(item)))
    | Atom(_) => failwith("Expected a list of actions")
    };
  let parse = data =>
    switch (from_export) {
    | None => entries(data)
    | Some(extract) =>
      let unpack = file => entries(extract(file));
      flatten_imports(
        ~of_data=file => keep(() => unpack(file)),
        unpack(data),
      );
    };
  Store.decode("the action log", parse, data)
  |> Result.map(~f=actions => {
       report_omissions(omitted^);
       actions;
     });
};

let import = (data: string): unit =>
  switch (read(data)) {
  | Error(reason) => Store.report(reason ++ " Kept the existing log.")
  | Ok(entries) =>
    HazelDB.log_replace(
      ~failed=
        () =>
          Store.report(
            "Could not replace the action log. Kept the existing log.",
          ),
      ~committed=() => LogCount.set(List.length(entries)),
      List.map(entries, ~f=Entry.serialize),
    )
  };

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
