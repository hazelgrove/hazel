/* A question has not been asked, is waiting for this revision, or
   has an answer for it. Only Current(_, None) is a checked absence. */
type t;
let of_cache: CachedStatics.t => t;
/* For standalone, synchronous analyses without a page or problem lists (tools and tests). */
let local: (~elaborated: Language.Exp.t=?, Language.Statics.Map.t) => t;
let empty: t;
/* A deferred check, distinct from a completed check with no entries. */
let pending: t => bool;
type answer('a) =
  | NotAsked
  | Pending(int)
  | Current(int, 'a);
/* Omit the detail or decline the action while waiting. */
let optional: answer(option('a)) => option('a);
/* Local details including context and user syntax. Parent skips hidden ancestors. */
let lookup: (Language.Id.t, t) => answer(option(Language.Info.t));
let parent_ci_of: (t, Language.Id.t) => answer(option(Language.Info.t));
let lookup_pat: (Language.Id.t, t) => answer(option(Language.Info.pat));
let ctx_of: (Language.Id.t, t) => answer(option(Language.Ctx.t));
let lookup_exp: (Language.Id.t, t) => answer(option(Language.Info.exp));
let ty_of: (Language.Id.t, t) => answer(option(Language.Typ.t));
let parent: (t, Language.Id.t) => answer(option(Language.Id.t));
let parent_term_of: (t, Language.Id.t) => answer(option(Language.Any.t));
let entry_value: (t, Language.Id.t) => answer(option(Language.Any.t));
/* The checked completion used to find an implied hole. */
let completion: t => answer(option(MakeTerm.completion_snapshot));
/* F4 only. Format the whole map locally, and only when current. */
let debug_info_map: t => answer(string);
/* Keep the syntactic sort until statics refines it. */
let refine_sort:
  (~info_map: t, ~id: Language.Id.t, Language.Sort.t) => Language.Sort.t;

/* Resolve a use, including projected members. A jump does not enumerate uses. */
let binding: (t, Language.Id.t) => answer(option(Language.Id.t));
let enclosing_let_of_binding:
  (~statics: t, ~binding_id: Language.Id.t) => answer(option(Language.Id.t));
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
let count: t => int;

let term: t => answer(Language.Exp.t);
/* Only for existing whole-program analyses. Use the individual questions
   above for the editor. */
let elaboration: t => answer(Language.Exp.t);
let analysis: t => answer(Language.Statics.Map.t);
