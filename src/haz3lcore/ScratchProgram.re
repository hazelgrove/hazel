open Language;

let root = Sort.Mod;

/* The two collections of documentation slides share a directory.
   The reference slides use scratch syntax. B2T2 uses expressions. */
let root_for_file = path =>
  String.equal(Filename.basename(Filename.dirname(path)), "reference")
    ? root : Sort.Exp;

/* The proposed slide result policy. Tests already have their own status
   decorations. Sample each other expression at its own source id. */
let inline_results = root => Sort.equal(root, Sort.Mod);
let shown_inline = (~inline_results, exp) =>
  inline_results && ValueChecker.is_value(exp);
let result_probes = (~root, term: Exp.t) =>
  switch (inline_results(root), term.term) {
  | (true, Module(items)) =>
    List.filter_map(items, ~f=(item: Mod.t) =>
      switch (item.term) {
      | ModExp({ term: Test(_) | HintedTest(_), _ }) => None
      | ModExp(e) => Some(Exp.runtime_id(e))
      | _ => None
      }
    )
  | _ => []
  };
