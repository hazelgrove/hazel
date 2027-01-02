/* Incremental recomputation. A `t` is a value marked old or new (changed
   since the last pass); a `saved` is a cached result, or Pending before the
   first computation. `let.calc` recomputes a saved result only when one of
   its inputs is new or nothing is saved yet. */

[@deriving (show({ with_path: false }), sexp, yojson)]
type t('a) =
  | OldValue('a)
  | NewValue('a);
let combine: (t('a), t('b)) => t(('a, 'b));
let combine_list: list(t('a)) => t(list('a));
let make_old: t('a) => t('a);
let make_new: t('a) => t('a);
let get_value: t('a) => 'a;
let map_if_new: ('a => 'a, t('a)) => t('a);
let is_new: t('a) => bool;
[@deriving (show({ with_path: false }), sexp, yojson)]
type saved('a) =
  | Pending
  | Calculated('a);
let get_saved: ('a, saved('a)) => 'a;
let get_saved_opt: saved('a) => option('a);
exception PendingValue;
let get_saved_exc: (~print: string=?, saved('a)) => 'a;
let map_saved: ('a => 'b, saved('a)) => saved('b);
let saved_pair: ((saved('a), saved('b))) => saved(('a, 'b));
let saved_3: ((saved('a), saved('b), saved('c))) => saved(('a, 'b, 'c));
let update: (t('a), 'a => 'b, saved('b)) => t('b);
let update': (t('a), 'a => 'b, t('b)) => t('b);
let set: (~eq: ('a, 'a) => bool=?, 'a, saved('a)) => t('a);
let save: t('a) => saved('a);
let old_if_same': (~eq: ('a, 'a) => bool=?, saved('a), t('a)) => t('a);
let to_option: t(option('a)) => option(t('a));
let to_pair: t(('a, 'b)) => (t('a), t('b));
let to_3: t(('a, 'b, 'c)) => (t('a), t('b), t('c));
module Syntax: {
  let (let.calc): (t('a), 'a => 'b, saved('b)) => t('b);
  let (let.calc_t): (t('a), 'a => 'b, t('b)) => t('b);
  let (and.calc): (t('a), t('b)) => t(('a, 'b));
};
