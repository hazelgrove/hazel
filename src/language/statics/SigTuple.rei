/* Signatures as the tuple types that Statics still reads them as.

   For this commit only: the terms have signatures as types of their own, and
   Statics, which gives a module the type of the labeled tuple of its values,
   does not know them yet. So a written type becomes one without signatures
   where it enters Statics, and a module's types are in scope as a type alias
   of the module's name, for the labeled tuple of them. */

/* [ty], a type as written with its names resolved, and each signature in it
   replaced by the tuple type of its values. */
let read: (Ctx.t, Typ.t) => Typ.t;

/* Typ.resolve_vars, then [read]. */
let resolve: (Ctx.t, Typ.t) => Typ.t;

/* TypeDecl.resolve, so replaced in what the alias stands for. */
let declaration: (Ctx.t, TPat.t, Typ.t) => option(TypeDecl.t);

/* ctx where the type member `type tpat = def` of a signature is in scope. */
let bind_item: (Ctx.t, TPat.t, Typ.t) => Ctx.t;

/* ctx, where the module is bound as this value, with its types, and the name
   they are bound as. */
let bind_types: (Ctx.t, Ctx.var_entry, Typ.t) => (Ctx.t, TyVar.t);

/* The types of the module [name], if it is one. */
let lookup_types: (Ctx.t, string) => option(Typ.t);
