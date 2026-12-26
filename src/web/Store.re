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

/* The value a stored text or a file holds, if it is one. */
let decode = (t_of_sexp: Sexplib.Sexp.t => 'a, data: string): option('a) =>
  try(Some(data |> Sexplib.Sexp.of_string |> t_of_sexp)) {
  /* Exceptions are an open type, and whichever one decoding raises, the
     data is unreadable. */
  | _ => None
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
    switch (decode(t_of_sexp, data)) {
    | Some(value) => value
    | None =>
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

  /* Load from IndexedDB cache, falling back to legacy localStorage
     for migration of pre-existing data. */
  let load = (): t =>
    switch (HazelDB.kv_get(key_string)) {
    | Some(data) => deserialize(data, default)
    | None =>
      switch (legacy_get(key_string)) {
      | None => default()
      | Some(data) => deserialize(data, default)
      }
    };

  let export = () =>
    switch (HazelDB.kv_get(key_string)) {
    | Some(data) => data
    | None =>
      switch (legacy_get(key_string)) {
      | None => serialize(default())
      | Some(data) => data
      }
    };

  let import = data => {
    let data = deserialize(data, default);
    save(data);
  };
};
