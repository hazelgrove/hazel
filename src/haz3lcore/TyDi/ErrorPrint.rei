module Print: {
  let seg: (~holes: string, Segment.t) => string;
  let settings: ExpToSegment.Settings.t;
  let term: Language.Any.t => string;
  let typ_among:
    (Language.Ctx.t, list(Language.Typ.t), Language.Typ.t) =>
    string;
  let typ: Language.Typ.t => string;
};
let string_of_marks: (Language.Info.t, list(Language.Mark.t)) => string;
let term_string_of: Language.Info.t => string;
let all: Language.Statics.Map.t => list(string);
