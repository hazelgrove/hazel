let root: Language.Sort.t;
let root_for_file: string => Language.Sort.t;
let inline_results: Language.Sort.t => bool;
let result_probes:
  (~root: Language.Sort.t, Language.Exp.t) => list(Language.Id.t);
