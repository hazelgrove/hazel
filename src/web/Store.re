// A generic key-value store backed by IndexedDB (via HazelDB cache)

/* Legacy localStorage read — for one-time migration of pre-existing
   data to IndexedDB. Safe to remove once all users have upgraded. */
let legacy_get = (k: string): option(string) =>
  try({
    let local_store =
      Js_of_ocaml.Dom_html.window##.localStorage
      |> Js_of_ocaml.Js.Optdef.get(_, () => assert(false));
    local_store##getItem(Js_of_ocaml.Js.string(k))
    |> (
      x =>
        Js_of_ocaml.Js.Opt.get(x, () => assert(false))
        |> Js_of_ocaml.Js.to_string
        |> Option.some
    );
  }) {
  | _ => None
  };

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

/* The items of `to_` (the current index and all items) that are off screen
   and that the store may lack, given that everything off screen in `from`
   is stored: the one that just left the screen, and any that `from` holds
   differently (by `same`), since undo and redo can change a slide while
   moving to another. */
let off_screen_unsaved =
    (
      ~same=phys_equal,
      ~from as (left, before): (int, list('a)),
      (current, items),
    ) => {
  let left = List.nth_exn(before, left);
  List.filteri(items, ~f=(i, item) =>
    i != current
    && (same(item, left) || !List.mem(before, item, ~equal=same))
  );
};
/* The settings of earlier versions held the user's API key: see Keyless. The
   others never did, and hold the user's work, so they are read as saved. */
let without_api_key = (key: key, data: string): option(string) =>
  switch (key) {
  | Settings => Keyless.clean(data)
  | ExplainThis
  | Mode
  | Configuration
  | Tutorial(_)
  | CurrentTutorial
  | CurrentExercise
  | Exercise(_)
  | CurrentDerivation
  | Derivation(_) => Some(data)
  };

module F =
       (
         STORE_KIND: {
           [@deriving (show({ with_path: false }), sexp, yojson)]
           type t;
           let default: unit => t;
           let key: key;
         },
       ) => {
  include STORE_KIND;

  let key_string = key_to_string(key);

  let serialize = (data: t) => {
    data |> sexp_of_t |> Sexplib.Sexp.to_string;
  };

  /* `default` can be costly (a tutorial lesson's parses it), so it runs only
     when there is nothing else to return. */
  let deserialize = (data: string, default: unit => t) =>
    try(data |> Sexplib.Sexp.of_string |> t_of_sexp) {
    /* Exceptions are an open type, and whichever one decoding raises, the
       data is unreadable and only the default is left. */
    | _ =>
      print_endline("Could not deserialize " ++ key_to_string(key) ++ ".");
      default();
    };

  let save = (data: t): unit => {
    let serialized = serialize(data);
    HazelDB.kv_save(key_string, serialized);
  };

  let reset = () => {
    save(default());
    default();
  };

  /* From the IndexedDB cache, falling back to legacy localStorage for
     migration of pre-existing data. */
  let read = (): option(string) =>
    switch (HazelDB.kv_get(key_string)) {
    | Some(data) => without_api_key(key, data)
    | None => Option.bind(legacy_get(key_string), ~f=without_api_key(key))
    };

  let load = (): t =>
    switch (read()) {
    | Some(data) => deserialize(data, default)
    | None => default()
    };

  let export = () =>
    switch (read()) {
    | Some(data) => data
    | None => serialize(default())
    };

  let import = data => {
    let data = deserialize(data, default);
    save(data);
  };
};
