open Haz3lcore;
let flatten: Outline.t => Outline.t;
let show: Outline.t => string;
let of_text: (~root: Sort.t=?, string) => Outline.t;
let of_exp: (~root: Sort.t=?, Language.Exp.t) => Segment.t;
/* Check the parse, source order and actual zipper destinations. */
let parsed_items:
  (
    ~term_data: TermData.t=?,
    ~at_expression: Language.Exp.t => unit=?,
    ~at_binding: Language.Pat.t => unit=?,
    Language.Exp.t
  ) =>
  Id.Map.t((Language.Exp.t, option(Language.Exp.t)));
let check_locations: (~root: Sort.t=?, Segment.t) => bool;

/* Erase case and end from a program with the caret after end. */
let without_case: string => Segment.t;
