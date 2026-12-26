/* A page query source, never a result to send over the wire. A revision
   identifies a check including root, context and settings, not a piece id. */
type t;
let of_cache: CachedStatics.t => t;
/* For standalone, synchronous analyses without a page or problem lists (tools and tests). */
let local: (~elaborated: Language.Exp.t=?, Language.Statics.Map.t) => t;
let empty: t;
/* A deferred check, distinct from a completed check with no entries. */
let pending: t => bool;

/* Current includes the case where the id has no information. Pending names
   the requested revision. No query consults another revision's data. */
type answer('a) =
  | Current(int, 'a)
  | Pending(int);
/* Policies for missing evidence. Omit a detail, draw no items, disable an action. */
let optional: answer(option('a)) => option('a);
let items: answer(list('a)) => list('a);
let enabled: answer(bool) => bool;

/* Small facts for one id. ty is the elaborated expression type, matched
   pattern type or module item type as defined by Statics.Map.ty_of. */
type term = {
  cls: Language.Cls.t,
  sort: Language.Sort.t,
  ty: option(Language.Typ.t),
  error: bool,
  warning: bool,
};
let here: (t, Language.Id.t) => answer(option(term));
/* Local details (including context and user syntax, never wire data), absent also while waiting. Parent skips hidden ancestors. */
let lookup: (Language.Id.t, t) => option(Language.Info.t);
let lookup_exp: (Language.Id.t, t) => option(Language.Info.exp);
let ty_of: (Language.Id.t, t) => option(Language.Typ.t);
let parent: (t, Language.Id.t) => option(Language.Id.t);
let parent_term_of: (t, Language.Id.t) => option(Language.Any.t);
let entry_value: (t, Language.Id.t) => option(Language.Any.t);
/* The checked completion used to find an implied hole. Read separately
   so a view cache need not keep the completed program. */
let completion: t => answer(option(MakeTerm.completion_snapshot));
/* F4 only. Format the whole map locally, and only when current. */
let debug_info_map: t => answer(string);
/* Keep the syntactic sort until statics refines it. */
let refine_sort:
  (~info_map: t, ~id: Language.Id.t, Language.Sort.t) => Language.Sort.t;

/* Resolve a use, including projected members. A jump does not enumerate uses. */
let binding: (t, Language.Id.t) => answer(option(Language.Id.t));
let binding_site_of: (t, Language.Id.t) => option(Language.Id.t);
let enclosing_let_of_binding:
  (~statics: t, ~binding_id: Language.Id.t) => option(Language.Id.t);
/* Other sites to highlight, excluding the indicated reference or binder. */
let sites: (t, Language.Id.t) => answer(list(Language.Id.t));

/* Original ids, in checker order. ErrorSites chooses their visible positions.
   marks hides both lists while waiting. */
type problems = {
  errors: list(Language.Id.t),
  warnings: list(Language.Id.t),
};
let problems: t => answer(problems);
let marks: t => problems;
/* Just the elaborated subexpression requested by a projector. */
let projection: (t, Language.Id.t) => answer(option(Language.Exp.t));
/* Identity for caches of info-dependent views. */
let same: (t, t) => bool;
/* Waiting has zero visible entries. */
let is_empty: t => bool;
let count: t => int;

/* Record the definitions touched by this and preceding deferred edits. */
let touched:
  (~root: Language.Sort.t, Zipper.t, CachedStatics.t) =>
  option(Util.Id.Map.t(unit));
/* Display only. Keep decoration in untouched definitions and preserve
   dimensions and provisional offers throughout the wait. */
type use =
  | Decoration
  | Layout
  | Suggestion;
let display_info: (use, Language.Id.t, t) => option(Language.Info.t);
let display_projection: (t, Language.Id.t) => option(Language.Exp.t);
let display_marks: t => problems;
let display_sites: (t, Language.Id.t) => list(Language.Id.t);
