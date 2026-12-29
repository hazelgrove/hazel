module StringKey: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = string;
  type comparator_witness = String.comparator_witness;
  let comparator: Comparator.t(t, comparator_witness);
};
module StringMap: (module type of MapUtil.Make(StringKey));
