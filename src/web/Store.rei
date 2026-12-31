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
let key_to_string: key => string;
let decode: (string, string => 'a, string) => Result.t('a, string);
let sexp: (string, Sexplib.Sexp.t => 'a, string) => Result.t('a, string);
let clear_live: unit => unit;
let report: string => unit;
let read:
  (~contents: contents, ~label: string=?, string, Sexplib.Sexp.t => 'a) =>
  option('a);
let selected: (string, int, list('a)) => option((int, 'a));
type prepared = Result.t(unit => unit, string);
let accept: Result.t('a, string) => option('a);
let accept_import:
  (~on_abort: unit => unit=?, prepared) => option(unit => unit);
let commit: prepared => unit;
let known_id:
  (list('a), 'a => Haz3lcore.Id.t, Haz3lcore.Id.t) => Haz3lcore.Id.t;
let prepare_exercises:
  (
    ~name: string,
    ~specs: list('a),
    ~id_of: 'a => Haz3lcore.Id.t,
    ~save_current: Haz3lcore.Id.t => unit,
    ~save: (Haz3lcore.Id.t, 'b) => unit,
    Haz3lcore.Id.t,
    list((Haz3lcore.Id.t, 'b)),
    unit
  ) =>
  unit;
/* The items of the second page (current index, all items) that are off screen
   and may not be stored, given that all those off screen in `~from` are. */
let off_screen_unsaved:
  (~from: (int, list('a)), (int, list('a))) => list('a);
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
      let contents: contents;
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
    let load_named: string => t;
    let load: unit => t;
    let export: unit => string;
  };
