/* List helpers that Stdlib.List lacks. The `_opt` variants return `None`
   where the plain ones raise. */

/** Keeps the first of each group of elements the predicate considers equal. */
let dedup_f: (('a, 'a) => bool, list('a)) => list('a);
let dedup: list('a) => list('a);
/** Groups by key. Neither the groups nor the elements within one keep
    their input order. */
let group_by: ('x => 'k, list('x)) => list(('k, list('x)));
/** Runs of adjacent elements that the predicate groups with their run's
    first element. The runs come back in reverse order. */
let group_consecutive: (('a, 'a) => bool, list('a)) => list(list('a));
/** Splits around the first element satisfying the predicate. */
let split: (list('x), 'x => bool) => (list('x), option('x), list('x));
let combine_opt: (list('a), list('b)) => option(list(('a, 'b)));
let split_n_opt: (int, list('x)) => option((list('x), list('x)));
let split_n: (int, list('x)) => (list('x), list('x));
/** `split_sublist_opt(i, j, xs)` is `(xs[0, i), xs[i, j), xs[j, ..))`. */
let split_sublist_opt:
  (int, int, list('x)) => option((list('x), list('x), list('x)));
let split_sublist: (int, int, list('x)) => (list('x), list('x), list('x));
let sublist: ((int, int), list('x)) => list('x);
let split_nth_opt: (int, list('a)) => option((list('a), 'a, list('a)));
let put_nth: (int, 'x, list('x)) => list('x);
let map_nth: (int, 'a => 'a, list('a)) => list('a);
let split_last_opt: list('x) => option((list('x), 'x));
let split_last: list('x) => (list('x), 'x);
let split_first_opt: list('x) => option(('x, list('x)));
let split_first: list('a) => ('a, list('a));
/** Each adjacent pair. */
let neighbors: list('x) => list(('x, 'x));
/** Alternates `a b a ... a`; the first list must be one longer than the
    second. */
let map_alt: ('a => 'c, 'b => 'c, list('a), list('b)) => list('c);
let interleave: (list('a), list('a)) => list('a);
let map2_opt: (('a, 'b) => 'c, list('a), list('b)) => option(list('c));
/** Zips to the longer length, padding the shorter list with its default. */
let zip_defaults: (list('a), list('b), 'a, 'b) => list(('a, 'b));
/** Out of range is a no-op, unlike `map_nth`. */
let update_nth: (int, list('a), 'a => 'a) => list('a);
/** The first element the function maps to `Some`, with every other
    element. */
let find_with_rest:
  ('a => option('b), list('a)) => option(('b, list('a)));
/** `List.assoc`, failing with the given message. */
let assoc_err: ('a, list(('a, 'b)), string) => 'b;
/** The runs of `Some`s between `None`s; n `None`s give n + 1 lists. */
let split_at_nones: list(option('a)) => list(list('a));
/** `Some(n)` if the first list is the second with its first `n` elements
    dropped. */
let suffix_at_depth:
  (~eq: ('a, 'a) => bool=?, list('a), list('a)) => option(int);
/** `slice(i, k, xs)`: at most `k` elements starting at index `i`. A negative
    `i` starts at index 0, and a negative `k` gives `[]`. */
let slice: (int, int, list('x)) => list('x);
/** Stops walking once the list is longer than `n`. */
let is_length: (int, list('a)) => bool;
/** `insert(x, xs, i)` puts `x` at index `i`. */
let insert: ('a, list('a), int) => list('a);
let remove: (list('a), int) => list('a);
let remove_nth: (int, list('a)) => option(list('a));
/** Three-valued conjunction: `Some(false)` as soon as any call returns
    `Some(false)` (even after a `None`), `None` if no call returns
    `Some(false)` and at least one returns `None`, `Some(true)` otherwise. */
let forall_opt: ('a => option(bool), list('a)) => option(bool);
/** Two-list `forall_opt`; `Some(false)` if the lengths differ. */
let forall2_opt:
  (('a, 'b) => option(bool), list('a), list('b)) => option(bool);
let assoc_opt_by: (('a, 'b) => bool, 'a, list(('b, 'c))) => option('c);
/** The function receives the key's current value, if any; `None` removes
    the binding. */
let assoc_update:
  ('a, option('b) => option('b), list(('a, 'b))) => list(('a, 'b));
/** Like `List.map`, but gives the list itself back when `f` gives every element
    back as the same object. */
let map_keep: ('a => 'a, list('a)) => list('a);
/** The comparison names which argument is greater. */
let max: (('a, 'a) => Direction.t, list('a)) => option('a);
