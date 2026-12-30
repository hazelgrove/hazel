/* A message the cursor inspector also shows, as parts: printed to a string
   here, rendered to a view there. */
type part =
  | Text(string)
  | Code(string)
  | Label(string)
  /* the name of a module's member */
  | Member(string)
  | Type(Language.Typ.t);
/* [what] names the sort of member, e.g. "type member". */
let member_not_found_parts:
  (string, Language.Mark.member_not_found) => list(part);
let type_member_mismatch_parts:
  (string, ~expected: Language.Typ.t, ~actual: Language.Typ.t) => list(part);
let module_missing_members_parts: list(string) => list(part);
/* Whether a module of type [syn] fits [ana] once that is written at it, and what
   an error then adds to say so. */
let fits_at_written_signature:
  (Language.Ctx.t, ~ana: Language.Typ.t, ~syn: Language.Typ.t) => bool;
let write_signature: string;
/* A labeled tuple, in a term or a type, lacking the label projected. */
/* The first few of [names], and how many more there are. */
let some_of:
  (~sep: list(part)=?, ~as_part: string => part, list(string)) => list(part);
let label_not_found_parts: (string, list(string)) => list(part);
let dot_requires_module_or_tuple_parts: list(part);
/* `let ^x = def` where def is not a module expression. */
let livelit_not_module_parts: list(part);
let open_livelit_model: string;
let bad_livelit_model: string;
/* `^x` bound but not as a let's whole pattern. */
let livelit_binder_parts: list(part);
/* `let ^x = { ... }` as a module's item. */
let livelit_in_module_parts: list(part);
/* The root of a type path (`N` in `N.T`). */
let free_path_root_parts: string => list(part);
/* For a name no type has: a module's says that it is one. */
let free_type_parts: (~ctx: Language.Ctx.t, string) => option(list(part));
let sig_let_not_a_name: string;
let sig_not_an_item: string;
let want_module_parts: (string, Language.Typ.t) => list(part);
let want_product_parts: Language.Typ.t => list(part);
let module_member_is_type_parts: string => list(part);
let compare_fun_parts: Language.Mark.compare_fun => list(part);
module Print: {
  let seg: (~holes: string, Segment.t) => string;
  let settings: ExpToSegment.Settings.t;
  let term: Language.Any.t => string;
  let typ_among:
    (
      Language.Typ.t =>
      (Language.Typ.t, Language.Id.Map.t(Language.Typ.shown_var)),
      Language.Typ.t
    ) =>
    string;
  let typ: Language.Typ.t => string;
};
let string_of_marks: (Language.Info.t, list(Language.Mark.t)) => string;
let term_string_of: Language.Info.t => string;
let all: Language.Statics.Map.t => list(string);
