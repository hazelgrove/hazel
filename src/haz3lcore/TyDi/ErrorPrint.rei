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
