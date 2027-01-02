// A generic key-value store backed by IndexedDB (via HazelDB cache)

/* Work needs a recovery copy. Preferences can contain private settings
   and should quietly fall back to their defaults. */
type contents =
  | Work
  | Preference;

type key =
  | Settings
  | ExplainThis
  | Mode
  | Configuration
  | Tutorial(Haz3lcore.Id.t)
  | CurrentTutorial
  | CurrentExercise
  | Exercise(Haz3lcore.Id.t)
  | CurrentDerivation
  | Derivation(Haz3lcore.Id.t);

let key_to_string =
  fun
  | Settings => "SETTINGS"
  | ExplainThis => "ExplainThisModel"
  | Mode => "MODE"
  | Configuration => "SAVE_CONFIGURATION"
  | Tutorial(id) => Haz3lcore.Id.to_string(id)
  | CurrentTutorial => "CUR_TUTORIAL"
  | CurrentExercise => "CUR_EXERCISE"
  | CurrentDerivation => "CUR_DERIVATION"
  | Derivation(key) => "DERIVATIONS" ++ Haz3lcore.Id.to_string(key)
  | Exercise(id) => "TUTORIAL" ++ Haz3lcore.Id.to_string(id);

/* Keep parse failures at the boundary. A parser exception can include
   the whole input (even private settings), so identify it by key instead. */
let decode = (key, parse, data) =>
  Result.try_with(() => parse(data))
  |> Result.map_error(~f=_ => "Could not read " ++ key ++ ".");

let sexp = (key, of_sexp, data) =>
  decode(key, text => of_sexp(Sexplib.Sexp.of_string(text)), data);

let report = message =>
  HazelDB.after_import(() => {
    Js_of_ocaml.
      /* The node test page has no dialogs. */
      (
        if (Js.Optdef.test(Js.Unsafe.get(Dom_html.window, "alert"))) {
          Dom_html.window##alert(Js.string(message));
        }
      )
  });

/* Autosave (also the unload journal) must be free to save edits to a
   replacement. Keep the exact original outside the live key space first.
   A later failure of the same key must not overwrite an earlier copy. */
let recovery_prefix = "recovery:";
let clear_live = () =>
  HazelDB.kv_clear(
    ~keep=String.is_prefix(~prefix=recovery_prefix),
    ~failed=() => report("Could not clear previous work for replay."),
    (),
  );

let preserve = (key, data, reason) =>
  HazelDB.kv_preserve(
    ~name=n => recovery_prefix ++ Int.to_string(n) ++ ":" ++ key,
    ~saved=
      backup =>
        report(
          reason
          ++ " The original text is in this browser’s IndexedDB under "
          ++ backup
          ++ ".",
        ),
    ~failed=
      () =>
        report(
          reason
          ++ " Could not save a recovery copy. Export your edits before leaving.",
        ),
    key,
    data,
  );

let read = (~contents, ~label=?, key, of_sexp) => {
  let stored = HazelDB.kv_get(key);
  Option.bind(stored, ~f=data =>
    switch (sexp(Option.value(label, ~default=key), of_sexp, data)) {
    | Ok(value) => Some(value)
    | Error(reason) =>
      switch (contents) {
      | Work => preserve(key, data, reason)
      | Preference => print_endline(reason)
      };
      None;
    }
  );
};

/* The slide index refers to the saved order, which may differ from the
   order shown. Only an empty list needs a caller-supplied default. */
let selected = (key, index, items) =>
  switch (List.nth(items, index)) {
  | Some(item) => Some((index, item))
  | None =>
    report(
      key
      ++ " has no slide at position "
      ++ Int.to_string(index)
      ++ ". Opening the first slide.",
    );
    List.hd(items) |> Option.map(~f=first => (0, first));
  };

/* A file can span several stores. Prepare each write first, including
   resolution of exercise ids, then commit only a complete set. */
type prepared = Result.t(unit => unit, string);

let accept = result =>
  switch (result) {
  | Ok(value) => Some(value)
  | Error(reason) =>
    report(reason ++ " Nothing imported.");
    None;
  };

let commit = (~before=() => (), ~finished=_ => (), writes: prepared) =>
  Option.iter(
    accept(writes),
    ~f=write => {
      before();
      HazelDB.with_import(
        ~finished=() => finished(true),
        ~failed=
          () => {
            finished(false);
            report("Could not save the import. Nothing imported.");
          },
        write,
      );
    },
  );

let lookup = (specs, id_of, id) =>
  List.find(specs, ~f=spec => Haz3lcore.Id.equal(id_of(spec), id));

let known_id = (specs, id_of, id) =>
  switch (lookup(specs, id_of, id)) {
  | Some(_) => id
  | None => failwith("Unknown exercise id")
  };

let prepare_exercises =
    (~name, ~specs, ~id_of, ~save_current, ~save, current, rows) => {
  let available = id => Option.is_some(lookup(specs, id_of, id));
  let (restored, skipped) =
    List.partition_tf(rows, ~f=((id, _)) => available(id));
  /* Each available id names one storage key. Two rows for it would
     silently discard the first answer, even in a single transaction. */
  if (List.contains_dup(
        List.map(restored, ~f=fst),
        ~compare=Haz3lcore.Id.compare,
      )) {
    failwith("Conflicting " ++ name ++ " ids");
  };
  let missing = List.map(skipped, ~f=fst);
  let selected = available(current);
  () => {
    List.iter(restored, ~f=((id, value)) => save(id, value));
    if (selected) {
      save_current(current);
    };
    let missing = selected ? missing : [current, ...missing];
    List.stable_dedup(missing, ~compare=Haz3lcore.Id.compare)
    |> List.iter(~f=id =>
         report(
           "Skipped unavailable "
           ++ name
           ++ " "
           ++ Haz3lcore.Id.to_string(id)
           ++ ".",
         )
       );
  };
};

/* The items of `to_` (the current index and all items) that are off screen
   and that the store may lack, given that everything off screen in `from`
   is stored: the one that just left the screen, and any that `from` holds
   differently, since undo and redo can change a slide while moving to
   another. */
let off_screen_unsaved =
    (~from as (left, before): (int, list('a)), (current, items)) => {
  let left = List.nth_exn(before, left);
  List.filteri(items, ~f=(i, item) =>
    i != current
    && (phys_equal(item, left) || !List.mem(before, item, ~equal=phys_equal))
  );
};

module F =
       (
         STORE_KIND: {
           [@deriving (show({ with_path: false }), sexp, yojson)]
           type t;
           let default: unit => t;
           let key: key;
           let contents: contents;
         },
       ) => {
  include STORE_KIND;

  let key_string = key_to_string(key);

  let serialize = (data: t) => {
    data |> sexp_of_t |> Sexplib.Sexp.to_string;
  };

  let save = (data: t): unit => {
    let serialized = serialize(data);
    HazelDB.kv_save(key_string, serialized);
  };

  let reset = () => {
    save(default());
    default();
  };

  let load_named = label =>
    read(~contents, ~label, key_string, t_of_sexp)
    |> Option.value_or_thunk(~default);

  let load = () => load_named(key_string);
  let export = () => serialize(load());
};
