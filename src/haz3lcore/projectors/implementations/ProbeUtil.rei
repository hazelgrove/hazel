let seg_of_exp: (ProjectorBase.utility, Language.Exp.t) => (Segment.t, int);
/* The abbreviated value, and its length as the abbreviation counts it. Printed
   it may be longer (see TableCore.column_widths). */
let abbreviate: (int, Language.Exp.t) => (Language.Exp.t, int);
/* The abbreviated value printed, and its length in display columns. */
let abbreviated_seg_of:
  (ProjectorBase.utility, int, Language.Exp.t) => (Segment.t, int);
