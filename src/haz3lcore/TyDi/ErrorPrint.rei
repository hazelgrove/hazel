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
/* Every error, once each, with the id of the term it is on */
let all_with_ids: Language.Statics.Map.t => list((Util.Id.t, string));
