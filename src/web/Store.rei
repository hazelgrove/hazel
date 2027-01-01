let legacy_get: string => option(string);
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
/* The items of the second page (current index, all items) that are off screen
   and may not be stored, given that all those off screen in `~from` are. */
let off_screen_unsaved:
  (~from: (int, list('a)), (int, list('a))) => list('a);
/* The value that a text holds, or None if it cannot be read as one. */
let decode: (Sexplib.Sexp.t => 'a, string) => option('a);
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
    let save: t => unit;
    let reset: unit => t;
    let load: unit => t;
    let export: unit => string;
    let import: string => unit;
  };
