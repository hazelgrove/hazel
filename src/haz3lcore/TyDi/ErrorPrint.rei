let remove_projectors: Segment.t => Segment.t;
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
let prn: Stdlib.format('a, unit, string) => 'a;
let core_mark_string:
  (Language.Ctx.t, Language.Typ.t, Language.Mark.t) => string;
let drv_error: Language.DrvInfo.error => string;
let exp_mark_to_string:
  (Language.Ctx.t, Language.Typ.t, Language.Mark.t) => string;
let pat_marks_to_string:
  (Language.Ctx.t, Language.Typ.t, list(Language.Mark.t)) => string;
let typ_mark_string: Language.Mark.t => string;
let tpat_mark_string: Language.Mark.t => string;
let string_of_marks: (Language.Info.t, list(Language.Mark.t)) => string;
let format_error: (string, string) => string;
let term_string_of: Language.Info.t => string;
let all: Language.Statics.Map.t => list(string);
