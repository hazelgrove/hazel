type sem_step =
  | MatchSlot
  | MatchEllipsis
  | MatchFocus
  | MatchKeyword(string)
  | MatchDelimiter(string)
  | MatchName(string)
  | MatchNameIndex(string, int)
  | MatchAtom(string)
  | DescendInto
  | EnterBinderDef(string)
  | ChildIndex(int);
type sem_selector = list(sem_step);
type focus_target =
  | FocusExp(Language.Exp.t)
  | FocusPat(Language.Pat.t)
  | FocusTyp(Language.Typ.t)
  | FocusMod(Language.Mod.t);
type match_result = {
  focused: focus_target,
  focused_id: Util.Id.t,
  breadcrumb: string,
};
let query: (string, Language.Exp.t) => list(match_result);
let query_unique:
  (string, Language.Exp.t) => Core.result(match_result, string);
let print_match: match_result => string;
let canonical_numeric: (Util.Id.t, Language.Exp.t) => option(sem_selector);
let canonical_named: (Util.Id.t, Language.Exp.t) => option(sem_selector);
let deparse: sem_selector => string;
/* Not used elsewhere yet; exported so their unread fields do not count as unused. */
type if_spine = {
  cond: Language.Exp.t,
  then_: Language.Exp.t,
  else_: Language.Exp.t,
  whole: Language.Exp.t,
};
type case_arm = {
  pat: Language.Pat.t,
  body: Language.Exp.t,
};
type fun_spine = {
  pat: Language.Pat.t,
  body: Language.Exp.t,
  whole: Language.Exp.t,
};
