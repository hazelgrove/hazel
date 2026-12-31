/* A hidden type abstraction's mark goes on its visible body. Syntax folded
   away altogether uses the nearest measured ancestor. Enclosing tuple
   parentheses are drawn alongside the tuple's own mark, and the mark on a
   projection's label is drawn on its projection. */

/* The opening keyword of a case whose rows miss a pattern. */
let case_header:
  (~info_map: Language.Statics.Map.t, ~measured: Measured.t, Language.Id.t) =>
  option(Measured.measurement);

/* Navigation needs the whole term whose inspector supplies the witness.
   For display, underline its pattern when it has one. */
let located:
  (
    ~coverage: bool=?,
    ~info_map: Language.Statics.Map.t,
    ~measured: Measured.t,
    Language.Id.t
  ) =>
  option(Language.Id.t);

/* The parentheses directly around the tuple or tuple type `id`, which are
   part of its syntax as the user sees it, so are drawn as part of its mark. */
let enclosing_parens:
  (~info_map: Language.Statics.Map.t, Language.Id.t) => option(Language.Id.t);

let drawn:
  (
    ~coverage: bool=?,
    ~info_map: Language.Statics.Map.t,
    ~measured: Measured.t,
    list(Language.Id.t)
  ) =>
  list(Language.Id.t);
