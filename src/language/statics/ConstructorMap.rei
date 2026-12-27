[@deriving (show({ with_path: false }), sexp, yojson)]
type secondary_runs = (list(Secondary.t), list(Secondary.t));
[@deriving (show({ with_path: false }), sexp, yojson)]
type variant_ann = {
  ids: list(Util.Id.t),
  secondary: secondary_runs,
  /* What stands between the constructor and the parentheses of its argument,
     as in `A (Int)`. No term has it: the parentheses are the variant's own. */
  before_argument: list(Secondary.t),
};
let empty_variant_ann: variant_ann;
let mk_variant_ann:
  (~ids: list(Util.Id.t), ~secondary: secondary_runs=?, unit) => variant_ann;
[@deriving (show({ with_path: false }), sexp, yojson)]
type variant('a) =
  | Variant(Constructor.t, variant_ann, option('a))
  | BadEntry('a);
[@deriving (show({ with_path: false }), sexp, yojson)]
type t('a) = list(variant('a));
/* The same list, compared by its derived equality as it is written, order and
   repeats included, where `equal` compares two sums as sets of variants. */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type ordered('a) = t('a);
let equal_constructor: (('a, 'a) => bool, variant('a), variant('a)) => bool;
let has_leading_plus: (~ids: list(Util.Id.t), t('a)) => bool;
let is_empty: t('a) => bool;
let same_constructor: (('a, 'a) => bool, variant('a), variant('a)) => bool;
let free_variables: ('a => list('b), list(variant('a))) => list('b);
let venn_regions:
  (('a, 'a) => bool, list('a), list('a)) =>
  (list(('a, 'a)), list('a), list('a));
/* Whether the sum has a hole in it, for entries not said. */
let has_bad_entry: t('a) => bool;

/* [size]: of a payload. Those of the constructors both have are met smallest
   first, then by name, so neither the answer nor the time depends on the order
   the constructors are written in. The entries of the meet are in the first
   sum's order. */
let meet:
  (
    ~size: 'a => int,
    ('a, 'a) => bool,
    ('a, 'a) => option('a),
    t('a),
    t('a)
  ) =>
  option(t('a));
/* `syn`, with each argument refined against the one `ana` gives the same
   constructor. An unknown entry of `syn` stands for the entries only `ana`
   has, which replace it, as in `meet`. The order is `syn`'s, with those
   entries last. */
let refine: (('a, 'a) => 'a, ~ana: t('a), ~syn: t('a)) => t('a);
let match_synswitch:
  (('a, 'a) => 'a, ('a, 'a) => bool, t('a), t('a)) => t('a);
let equal: (('a, 'a) => bool, t('a), t('a)) => bool;
/* Every type in the sum, those of its bad entries too. */
let map_preserving: ('a => 'b, t('a)) => t('b);
let get_entry: (string, list(variant('a))) => option(option('a));
