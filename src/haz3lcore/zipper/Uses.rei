open Util;

/* A definition's uses, for "Goto first use" and "Goto next use": the
   terms whose binding site (Info.get_binding_site) is that definition,
   in the order they appear in the program. */

/* Each piece's place in the program, in the order the pieces appear */
let order: Zipper.t => Id.Map.t(int);

/* Around the indicated term: [first], its own first use (as a
   definition); [next], the use after it of its definition; [wrap], the
   first use of that definition. */
type around = {
  first: option(Id.t),
  next: option(Id.t),
  wrap: option(Id.t),
};

let around:
  (~order: Id.Map.t(int), Language.Statics.Map.t, Language.Info.t) => around;

/* The first use of the indicated definition */
let first:
  (~order: Id.Map.t(int), Language.Statics.Map.t, Language.Info.t) =>
  option(Id.t);

/* The use after the indicated one, of the same definition: none from
   the last */
let next:
  (~order: Id.Map.t(int), Language.Statics.Map.t, Language.Info.t) =>
  option(Id.t);

/* From a definition, its first use; from a use, the next use of the
   same definition, wrapping from the last back to the first */
let cycle:
  (~order: Id.Map.t(int), Language.Statics.Map.t, Language.Info.t) =>
  option(Id.t);
