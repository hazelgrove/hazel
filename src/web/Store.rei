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
let key_to_string: key => string;
module Slides:
  (Slide: {
     type t;
   }) =>
   {
    /* Both only for a copy that leaves the persisted state unchanged: it
       need not be saved again. `same_version(~from, copy)` gives `copy` the
       version of `from` and returns `copy`. */
    let same_version: (~from: Slide.t, Slide.t) => Slide.t;
    let map_caches: (list(Slide.t), ~f: Slide.t => Slide.t) => list(Slide.t);
    let off_screen_unsaved:
      (~from: (int, list(Slide.t)), (int, list(Slide.t))) => list(Slide.t);
  };
module F:
  (
    STORE_KIND: {
      type t;
      let pp: (Ppx_deriving_runtime.Format.formatter, t) => unit;
      let show: t => string;
      let t_of_sexp: Sexplib0.Sexp.t => t;
      let sexp_of_t: t => Sexplib0.Sexp.t;
      let t_of_yojson: Yojson.Safe.t => t;
      let yojson_of_t: t => Yojson.Safe.t;
      let default: unit => t;
      let key: key;
    },
  ) =>
   {
    include (module type of {
      include STORE_KIND;
    });
    let key_string: string;
    let serialize: t => string;
    /* Called with a fallback for unreadable data, before any write. */
    let deserialize: (string, unit => t) => t;
    let save: t => unit;
    let reset: unit => t;
    let load: unit => t;
    let export: unit => string;
    let import: string => unit;
  };
