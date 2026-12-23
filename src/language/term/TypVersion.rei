/* When one check's type is as good as another's.

   Equality leaves out what a reader of statics can still see: the words of an
   unknown operator or an invalid token, how a number is written, and where a
   type declares its labels, constructors and members, which is where a use of
   one jumps to. An item's check is kept only while the types it read are the
   same in these too (Ctx.entry_equal). All other ids are left out: no reader
   gets to them, and some are new in each check. */

/* Equal, and no reader can tell the two apart. */
let same: (TermBase.Typ.t, TermBase.Typ.t) => bool;

/* What to give each type that a check of [copy], a copy of [ty] with ids of
   its own, has made of it: the same type, declaring its names where [ty]
   does. */
let declared_as:
  (~copy: TermBase.Typ.t, TermBase.Typ.t, TermBase.Typ.t) => TermBase.Typ.t;
