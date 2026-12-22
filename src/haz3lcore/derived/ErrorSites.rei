/* Where the editor shows what statics marked: falling back to the nearest
   measured ancestor for projector-folded syntax, and drawing enclosing tuple
   parentheses alongside the tuple's own mark. */

let located:
  (~info_map: Language.Statics.Map.t, ~measured: Measured.t, Language.Id.t) =>
  option(Language.Id.t);

let drawn:
  (
    ~info_map: Language.Statics.Map.t,
    ~measured: Measured.t,
    list(Language.Id.t)
  ) =>
  list(Language.Id.t);
