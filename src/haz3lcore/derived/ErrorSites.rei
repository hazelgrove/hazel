/* A hidden type abstraction's mark goes on its visible body. Syntax folded
   away altogether uses the nearest measured ancestor. Enclosing tuple
   parentheses are drawn alongside the tuple's own mark, and the mark on a
   projection's label is drawn on its projection. */

/* At the indicated pattern, the coverage mark on its binding form. */
let binder_mark:
  (~info_map: Language.Statics.Map.t, Language.Id.t) =>
  option(Language.Mark.t);

/* A measured term, optionally restricted to its opening keyword. */
type target = (Language.Id.t, option(Measured.measurement));
let target:
  (
    ~coverage: bool,
    ~info_map: Language.Statics.Map.t,
    ~measured: Measured.t,
    Language.Id.t
  ) =>
  option(target);
let targets:
  (
    ~coverage: bool=?,
    ~info_map: Language.Statics.Map.t,
    ~measured: Measured.t,
    list(Language.Id.t)
  ) =>
  list(target);

let located:
  (~info_map: Language.Statics.Map.t, ~measured: Measured.t, Language.Id.t) =>
  option(Language.Id.t);

/* The parentheses directly around the tuple or tuple type `id`, which are
   part of its syntax as the user sees it, so are drawn as part of its mark. */
let enclosing_parens:
  (~info_map: Language.Statics.Map.t, Language.Id.t) => option(Language.Id.t);

let drawn:
  (
    ~info_map: Language.Statics.Map.t,
    ~measured: Measured.t,
    list(Language.Id.t)
  ) =>
  list(Language.Id.t);

/* The marks on `ids` that the projector `id` folds away: shown at it, but
   on syntax it hides. */
let folded_into:
  (
    ~info_map: Language.Statics.Map.t,
    ~measured: Measured.t,
    Language.Id.t,
    list(Language.Id.t)
  ) =>
  list(Language.Id.t);
