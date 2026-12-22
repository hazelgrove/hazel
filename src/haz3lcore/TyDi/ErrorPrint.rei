module Print: {
  let seg: (~holes: string, Segment.t) => string;
  let settings: ExpToSegment.Settings.t;
  let term: Language.Any.t => string;
  let typ:
    (
      ~ctx: Language.Ctx.t=?,
      ~together: list(Language.Typ.t)=?,
      Language.Typ.t
    ) =>
    string;
};
let typ_mark_string: (Language.Ctx.t, Language.Mark.t) => string;
let string_of_marks: (Language.Info.t, list(Language.Mark.t)) => string;
let term_string_of: Language.Info.t => string;
let all: Language.Statics.Map.t => list(string);
