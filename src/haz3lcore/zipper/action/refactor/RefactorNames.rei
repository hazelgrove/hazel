/* Syntactic name, mention and binding analysis over Exp/Pat/Typ. */
let var_pat_name: Language.Pat.t => option(string);
let let_head_name: Language.Pat.t => option(string);
let head_var_pat: Language.Pat.t => option(Language.Pat.t);
let collect_exp: (Language.Exp.t => list('a), Language.Exp.t) => list('a);
let collect_pat: (Language.Pat.t => list('a), Language.Pat.t) => list('a);
let pat_var_names: Language.Pat.t => list(string);
let tpat_names: Language.TPat.t => list(string);
let mentions_typ_names: (list(string), Language.Exp.t) => bool;
let binds: (string, Language.Pat.t) => bool;
let children_of: Language.Exp.t => list(Language.Exp.t);
let map_children_in_order:
  (Language.Exp.t => Language.Exp.t, Language.Exp.t) => Language.Exp.t;
let free_in: (string, Language.Exp.t) => bool;
let sugar_fn_name: Language.Pat.t => option(string);
let vars_of: Language.Exp.t => list(string);
let typ_names_mentioned: Language.Exp.t => list(string);
let typ_names_in: Language.Exp.t => list(string);
let mentions: (string, Language.Exp.t) => bool;
let names_mentioned: (list(string), Language.Exp.t) => bool;
let disjoint_names: (list(string), list(string)) => bool;
let var_use_ids: (list(string), Language.Exp.t) => list(Id.t);
let pat_binder_ids: (list(string), Language.Pat.t) => list(Id.t);
let binder_ids_in: (list(string), Language.Exp.t) => list(Id.t);
