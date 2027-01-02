/* Rename a binder together with every reference to it. Anything that is not a
   pure rename is refused, with the reason, and changes nothing. */

/* Whether the other programs that contain one of the renamed tiles still mean
   the same, given the edit as it will be installed. */
type check = (Util.Id.Set.t, Zipper.t) => bool;

/* The ids of the occurrences of the name at the caret, and that name, given the
   program's statics, or why it cannot be renamed */
let occurrences:
  (Language.Statics.Map.t, Zipper.t) =>
  result((Util.Id.Set.t, Token.t), string);

/* Whether every distinct stitched program containing a renamed tile keeps its
   bindings and acquires no new static errors. */
let check_programs:
  (Util.Id.Set.t, list((Language.Exp.t, Language.Exp.t))) => bool;

/* The name a rename at the caret would replace, or why there is none */
let current_name: (~root: Sort.t, Zipper.t) => result(Token.t, string);

let go:
  (~check_rename: check=?, ~root: Sort.t, Token.t, Zipper.t) =>
  result(Zipper.t, string);
