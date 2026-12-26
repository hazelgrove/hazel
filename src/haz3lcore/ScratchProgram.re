open Language;

let root = Sort.Mod;

/* The proposed slide result policy. Tests already have their own status
   decorations. Sample each other expression at its own source id. */
let inline_results = root => Sort.equal(root, Sort.Mod);
let result_probes = (~root, term: Exp.t) =>
  switch (inline_results(root), term.term) {
  | (true, Module(items)) =>
    List.filter_map(items, ~f=(item: Mod.t) =>
      switch (item.term) {
      | ModExp({ term: Test(_) | HintedTest(_), _ }) => None
      | ModExp(e) => Some(Exp.rep_id(e))
      | _ => None
      }
    )
  | _ => []
  };
