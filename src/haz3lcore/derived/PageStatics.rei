/* A command gets Current for the requested revision or Pending until it is checked.
   Not_asked means a selected answer did not cover this read.
   Current with no value means the checked program has no information there.
   Only display queries can reuse earlier evidence for layout, provisional
   suggestions and marks. Unchanged pieces keep their marks. A changed
   mark can stay briefly until its answer or the display deadline. */
type t;
let of_cache: CachedStatics.t => t;
/* For standalone, synchronous analyses without a page or problem lists (tools and tests). */
let local: (~elaborated: Language.Exp.t=?, Language.Statics.Map.t) => t;
let empty: t;
/* A deferred check, distinct from a completed check with no entries. */
let pending: t => bool;
/* Display only. Navigation must always consult the current check. */
let problem_display: (t, ~previous: option('a), ~current: unit => 'a) => 'a;
/* Pending text for the inspector and type probe, naming only a class
   available from this revision's syntax. None after the check. */
let checking:
  (~terms: TermMap.t=?, ~id: Language.Id.t=?, t) => option(string);

type answer('a) =
  | Current(int, 'a)
  | Pending(int)
  | Not_asked;
/* Omit the detail or decline the action while waiting or outside the selected sites. */
let optional: answer(option('a)) => option('a);
/* Local details including context and user syntax. Parent skips hidden ancestors. */
/* Secondary notation can borrow a sort and context without requesting
   the term. Such an answer does not cover lookup or ty_of. */
let for_context: (Language.Id.t, t) => answer(option(Language.Info.t));
let lookup: (Language.Id.t, t) => answer(option(Language.Info.t));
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
/* Whole-program commands only. A selected reply never certifies the
   absence of other uses, including links through a signature. */
let symbol: (t, Language.Info.t) => answer(option(Language.Id.t));
let occurrences: (t, Language.Id.t) => answer(Language.Id.Set.t);
let enclosing_let_of_binding:
  (~statics: t, ~binding_id: Language.Id.t) => answer(option(Language.Id.t));
/* Other sites to highlight, excluding the indicated reference or binder. */
let sites: (t, Language.Id.t) => answer(list(Language.Id.t));

/* Original ids, in checker order. ErrorSites chooses their visible positions.
   marks hides both lists while waiting or outside the selected sites. */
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

/* Record the pieces touched by this and preceding deferred edits. */
let touched:
  (~root: Language.Sort.t, Zipper.t, CachedStatics.t) =>
  option(CachedStatics.Touched.t);
/* Display only. Keep decoration in untouched pieces and preserve
   dimensions and provisional offers throughout the wait. */
type use =
  | Decoration
  | Layout
  | Suggestion;
let display_info: (use, Language.Id.t, t) => option(Language.Info.t);
let display_projection: (t, Language.Id.t) => option(Language.Exp.t);
let display_marks: t => problems;
let display_sites: (t, Language.Id.t) => list(Language.Id.t);

let resolve:
  (t, ~local: unit => 'a, ~remote: CachedStatics.relations => 'a) => 'a;
let sort: (t, Language.Id.t) => answer(option(Language.Sort.t));
let display_sort: (t, Language.Id.t) => option(Language.Sort.t);
let definition_body: (t, Language.Id.t) => answer(option(Language.Id.t));
let touched_between:
  (
    ~root: Language.Sort.t,
    ~before: Segment.t,
    ~after: Segment.t,
    option(CachedStatics.Touched.t)
  ) =>
  CachedStatics.Touched.t;
/* Expression leaves awaiting a value. Empty for a check-only question. */
let pending_eval_ids: t => Language.EvalWorklist.t;
