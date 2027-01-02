// A generic key-value store backed by IndexedDB (via HazelDB cache)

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

/* A cache-only copy is the same slide for saving. Share just a token
   between copies, never a pointer back to the page and its caches. Edits
   produce fresh records, which get their own tokens. */
module Slides = (Slide: {
                   type t;
                 }) => {
  let versions = Util.PhysMemo.create();
  let version = (slide: Slide.t) =>
    Util.PhysMemo.find_or_add(versions, slide, ~compute=() => ref());

  /* [copy] differs from [from] only in what is not stored. */
  let same_version = (~from, copy) => {
    if (!phys_equal(from, copy)) {
      ignore(
        Util.PhysMemo.find_or_add(versions, copy, ~compute=() =>
          version(from)
        ),
      );
    };
    copy;
  };

  let map_caches = (slides, ~f) =>
    List.map(slides, ~f=slide => same_version(~from=slide, f(slide)));

  /* Every slide previously off screen is already stored. The slide just
     left, or a different version restored by undo, may need saving. */
  let off_screen_unsaved = (~from as (left, before), (current, items)) => {
    let stored =
      List.filter_mapi(before, ~f=(i, item) =>
        i == left ? None : Some(version(item))
      );
    List.filteri(items, ~f=(i, item) =>
      i != current && !List.mem(stored, version(item), ~equal=phys_equal)
    );
  };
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

  let load = (): t =>
    switch (HazelDB.kv_get(key_string)) {
    | Some(data) => deserialize(data, default)
    | None => default()
    };

  let export = () =>
    switch (HazelDB.kv_get(key_string)) {
    | Some(data) => data
    | None => serialize(default())
    };

  let import = data => {
    let data = deserialize(data, default);
    save(data);
  };
};
