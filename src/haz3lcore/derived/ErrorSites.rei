/* Where the editor shows what statics marked: falling back to the nearest
   measured ancestor for projector-folded syntax, and drawing enclosing tuple
   parentheses alongside the tuple's own mark. */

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
