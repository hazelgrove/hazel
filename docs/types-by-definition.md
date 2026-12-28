# Types by definition

Change `let x = 1` to `let x = 2` and `let y = x + 1` keeps its analysis. Change `1` to `true` and it must be checked again.

[DefinitionInputs](../src/language/statics/DefinitionInputs.re) tracks the names a definition uses and what they mean. [DefinitionWalk](../src/language/statics/DefinitionWalk.rei) lets [Statics](../src/language/statics/Statics.re) reuse work across edits, including inside modules, with the same answers as a whole check up to the names of bound type variables. When an expanded type must rename a binder to avoid capture, the binder and its uses keep their source ids.

A module still decides which bindings it exports, how later bindings shadow earlier ones, and how a written signature narrows the result. For example, in `module M : { module N : { let x : Int } } = { module N = { let x = 1; let y = 2 } } in M.N.y`, the outer signature hides `y`.

When a member defines a type differently from its signature, the checker tries the affected bindings against both interpretations. Those decisions extend into nested modules. The trial and any resulting second pass check that part together, without reading or saving individual binding results. In `module M : { type T = Bool; let x : T } = { type T = Float; let x = true } in M.x`, changing `Bool` to `Int` changes whether `x` fits even though the trial gives it the same unknown type.

After checking a module, the walk keeps its previous context if its surroundings and all the entries it adds are unchanged. In a chain where each module defines `type T = M.T` using its predecessor, changing a number leaves the exports intact. The following definitions can then skip tracing their dependencies all the way to the first module.
