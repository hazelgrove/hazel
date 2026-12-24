/* A message the cursor inspector also shows, as parts: printed to a string
   here, rendered to a view there. */
type part =
  | Text(string)
  | Code(string)
  | Label(string)
  | Type(Language.Typ.t);
let string_of_parts: (~ctx: Language.Ctx.t, list(part)) => string;
/* [what] names the sort of member, e.g. "type member". */
let member_not_found_parts:
  (string, Language.Mark.member_not_found) => list(part);
let type_member_mismatch_parts:
  (string, ~expected: Language.Typ.t, ~actual: Language.Typ.t) => list(part);
let module_missing_members_parts: list(string) => list(part);
let module_extra_members_parts: list(string) => list(part);
/* A labeled tuple, in a term or a type, lacking the label projected. */
let label_not_found_parts: (string, list(string)) => list(part);
let dot_requires_module_or_tuple_parts: list(part);
/* The root of a type path (`N` in `N.T`). */
let free_path_root_parts: string => list(part);
let want_module_parts: (string, Language.Typ.t) => list(part);
let want_product_parts: Language.Typ.t => list(part);
let module_member_is_type_parts: string => list(part);
/* Why a type is not shown by a name that the reader may look for. */
let names_disagree_parts: Language.Naming.names_for => list(part);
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
  /* The type as it is called where [ctx] is in scope (see Naming). */
  let typ: (~ctx: Language.Ctx.t, Language.Typ.t) => string;
};
let string_of_marks: (Language.Info.t, list(Language.Mark.t)) => string;
let term_string_of: Language.Info.t => string;
let all: Language.Statics.Map.t => list(string);
