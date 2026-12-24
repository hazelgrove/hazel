/* How a type is called where it is shown.

   A type is known by what it is, and shown by a name: the one it has now, or
   one it was written by before it was written out (IdTagged.called). A name is
   shown only where it can be read, and there means that type: `Age` never
   stands for `Size`, though both are `Int`, nor `Stack.T` for a type of another
   `Stack`. */

/* [ty] with the names it has where [ctx] is in scope, so that what is shown,
   read there, is [ty]. Each part of it is, by the first of these there is:
   - a name it was written by, the outermost that can be read there: `T`,
     `M.T`, `Tag(Int)`
   - the name it has, if that can be
   - another name of that name: `B.T` for `A.T` where `module B = A`, `U` where
     `type U = T`, `P.T` where `P` has `type T = A.T`
   - what it is defined as, the names in it as they are there.
   A variable that stands for no type has only its name: Typ.show_vars_in tags
   it where another has that name. In an argument that a type does not depend
   on, a variable that cannot be read there is `?`.

   Every place that shows a type shows it through this function:
   - messages: ErrorPrint.Print
   - the cursor inspector, the context inspector, and what a projector is given
     to show, probes among them: TypToSegment
   - results, the stepper, elaborations and values in probes, by [exp] and
     [any]: ExpToSegment
   Completion shows no types. */
let called_here: (Ctx.t, Typ.t) => Typ.t;

/* The same for a type that is shown by itself, and so with its written type
   functions applied (Typ.apply_written_abs). In an expression they stay as
   written. */
let called_applied: (Ctx.t, Typ.t) => Typ.t;

/* Names that disagree about [ty] or a part of it, where different names for one
   type came together (Typ.shared_names): two or more of them, as they are read
   where [ctx] is in scope, and the part, unless it is all of [ty]. Only of what
   is written out where [ty] is shown there: a part inside a name says nothing. */
type names_for = {
  names: list(Typ.t),
  part: option(Typ.t),
};
let disagreements: (Ctx.t, Typ.t) => list(names_for);

/* [exp], evaluated or elaborated, with each type in it as it is called where
   [ctx], and the type variables bound around it, are in scope. A type as
   written in [exp] stays so. */
let exp: (Ctx.t, TermBase.Exp.t) => TermBase.Exp.t;
let any: (Ctx.t, TermBase.Any.t) => TermBase.Any.t;

/* The ctx for showing what the alias [name] of a ctx is defined as: that is not
   shown as the alias itself, `T` as equal to `T`. */
let defining: (Ctx.t, TyVar.t) => Ctx.t;

/* Typ.show_vars_in, for the types as they are called where [ctx] is in scope:
   how each of [tys], shown together there, shows. */
let show:
  (~ctx: Ctx.t=?, list(Typ.t), Typ.t) =>
  (Typ.t, Util.Id.Map.t(Typ.shown_var));
