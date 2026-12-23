/* Modules in a running program, in the forms a program has.

   Elaboration and evaluation leave three things in a term that no program
   says: a module bound by a `let`, since a module binding is checked and run
   as a value binding (MPat.to_pat); an item with renamed binders
   (ModRenamed); and an evaluated binding, which binds nothing, before an item
   that mentions a variable of its name from outside the module. What is shown
   is this function of the term, so that read again it means the same:
   - `module A = e` binds a module
   - an item binds the member's name. A variable of that name from outside
     that an item after it mentions is bound to another name around the
     module: `let y' = y in { let y = 1; let w = y' }`. Its own binder is not
     renamed instead, as it can have none to rename: it may be unbound, or
     itself a member of a module. */
let exp: Exp.t => Exp.t;
let any: Any.t => Any.t;
