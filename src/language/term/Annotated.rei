[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t('a, 'b) = {
  term: 'a,
  annotation: 'b,
};
let term_of: t('a, 'b) => 'a;
