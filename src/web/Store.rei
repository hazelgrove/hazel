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
let check_selection: ((int, list('a))) => (int, list('a));
let prepare_items:
  (
    ~items: list('a),
    ~id: 'a => Haz3lcore.Id.t,
    ~prepare: ('a, 'b, unit) => unit,
    ~save_selection: Haz3lcore.Id.t => unit,
    Haz3lcore.Id.t,
    list((Haz3lcore.Id.t, 'b)),
    unit
  ) =>
  unit;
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
    let decode: string => t;
  };
