type t('a) = list(('a, 'a));
let singleton: ('a, 'b) => list(('a, 'b));
let empty: t('a);
type is_equiv =
  | Free
  | Equiv
  | NotEquiv;
let are_alpha_equiv: (~equal: ('a, 'a) => bool, 'a, 'a, t('a)) => is_equiv;
let combine: (t('a), t('a)) => t('a);
let same_name: (t(string), string, string) => bool;
