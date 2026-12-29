/* Names used in the outline and in binding paths. A pattern binding
   nothing has no name. For a function definition pass its binder
   (SugaredLet.binder), as for Pat.bound_vars. */
let pat: Language.Pat.t => option(string);
let tpat: Language.TPat.t => option(string);
let mpat: Language.MPat.t => option(string);
