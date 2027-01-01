let toggle: (Zipper.t, Language.Statics.Map.t, TermData.t) => Zipper.t;
let hidden: (Zipper.t, Language.Statics.Map.t) => bool;
let after_edit: (Zipper.t, Zipper.t) => Zipper.t;
let refresh: (Zipper.t, Language.Statics.Map.t, ~root: Sort.t) => Zipper.t;
