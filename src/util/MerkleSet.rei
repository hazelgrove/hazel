type node('a) =
  | Empty
  | Leaf('a)
  | Branch(t('a), t('a))
[@deriving (show({with_path: false}), sexp, yojson)]
and t('a) = {
  hash: int,
  node: node('a),
};
let empty: t('a);
let singleton: 'a => t('a);
let union: (t('a), t('a)) => t('a);
let equal: (t('a), t('a)) => bool;
