open Language;

let root = Sort.Mod;

/* The two collections of documentation slides share a directory.
   The reference slides use scratch syntax. B2T2 uses expressions. */
let root_for_directory =
  fun
  | "reference" => root
  | _ => Sort.Exp;
let root_for_file = path =>
  root_for_directory(Filename.basename(Filename.dirname(path)));

/* The proposed slide result policy. Tests already have their own status
   decorations. Sample each other expression at its own source id. */
let inline_results = root => Sort.equal(root, Sort.Mod);
let shown_inline = (~inline_results, exp) =>
  inline_results && ValueChecker.is_value(exp);
let result_probes = (~root, term: Exp.t) =>
  if (!inline_results(root)) {
    [];
  } else {
    switch (Exp.module_items(term)) {
    | Some(items) =>
      List.filter_map(items, ~f=(item: Mod.t) =>
        switch (item.term) {
        | ModExp({ term: Test(_) | HintedTest(_), _ }) => None
        | ModExp(e) => Some(Exp.runtime_id(e))
        | Invalid(_)
        | EmptyHole
        | MultiHole(_)
        | ModTheorem(_)
        | ModUse(_)
        | ModFilter(_)
        | ModLet(_)
        | ModType(_)
        | ModuleMod(_)
        | ModRenamed(_)
        | ModVal(_) => None
        }
      )
    | None => []
    };
  };
