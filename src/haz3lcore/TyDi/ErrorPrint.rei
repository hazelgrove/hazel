let only_itself: string => string;
let comparison_stopped: string;
/* Whether the comparison of two of these types was stopped. */
let is_stopped: (Language.Ctx.t, list(Language.Typ.t)) => bool;
/* What is said of elements that have no common type, as the branches of an `if`
   (Mark.NoMeet). */
type no_meet =
  /* Their types, which do not agree. */
  | Elements(list(Language.Typ.t))
  /* Nothing that such elements make is what is expected: a list of this type is
     written, whatever its elements are, and it is no list that is wanted. */
  | Whole(Language.Typ.t)
  /* Neither was found: comparison_stopped. */
  | Stopped;
let no_meet:
  (
    Language.Ctx.t,
    ~ana: Language.Typ.t,
    Language.Mark.meet_type,
    list(Language.Typ.source)
  ) =>
  no_meet;
let want_path: string;
let constructor_path: string;
type part = Language.Message.part;
/* [what] names the sort of member, e.g. "type member". */
let member_not_found_parts:
  (string, Language.Mark.member_not_found) => list(part);
let type_member_mismatch_parts:
  (
    ~ctx: Language.Ctx.t,
    string,
    ~expected: Language.Typ.t,
    ~actual: Language.Typ.t
  ) =>
  list(part);
let module_self_reference: string => string;
let module_missing_members_parts: list(string) => list(part);
/* How to ascribe a module when the ascription would fix the mismatch. */
let signature_hint:
  (Language.Ctx.t, ~ana: Language.Typ.t, ~syn: Language.Typ.t) =>
  option(string);
let hidden_type: Language.Mark.hidden_error => string;
/* A labeled tuple, in a term or a type, lacking the label projected. */
/* The first few of [names], and how many more there are. */
let some_of:
  (~sep: list(part)=?, ~as_part: string => part, list(string)) => list(part);
let label_not_found_parts: (string, list(string)) => list(part);
let dot_requires_module_or_tuple_parts: list(part);
let defined_later_parts: string => list(part);
/* The root of a type path (`N` in `N.T`). */
let free_path_root_parts: string => list(part);
/* For a name no type has: a module's says that it is one. */
let free_type_parts: (~ctx: Language.Ctx.t, string) => option(list(part));
let sig_mark_string: Language.Mark.t => string;
let dot_on_type_parts:
  (~ctx: Language.Ctx.t, Language.Typ.t, Language.Label.t) => list(part);
let want_module_parts: (string, Language.Typ.t) => list(part);
let want_product_parts: (~projection: bool, Language.Typ.t) => list(part);
let module_member_is_type_parts: string => list(part);
let compare_fun_parts: Language.Mark.compare_fun => list(part);
module Print: {
  let seg: (~holes: string, Segment.t) => string;
  let settings: ExpToSegment.Settings.t;
  let term: Language.Any.t => string;
  /* Whether two of these types, shown together in the ctx, are different but
     would have the same text without the outermost `poly`s that nobody wrote, or
     without any: they take another number of type arguments, or in another order.
     All are shown with their `poly`s then. */
  let reads_alike: (Language.Ctx.t, list(Language.Typ.t)) => bool;
  let typ_among:
    (Language.Ctx.t, list(Language.Typ.t), Language.Typ.t) => string;
  let typ: Language.Typ.t => string;
};
let string_of_parts: (Language.Ctx.t, list(Language.Message.part)) => string;
let string_of_marks: (Language.Info.t, list(Language.Mark.t)) => string;
let term_string_of: Language.Info.t => string;
let all: Language.Statics.Map.t => list(string);
