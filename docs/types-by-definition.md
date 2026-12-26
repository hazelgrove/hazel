# Types by definition

Change `let x = 1` to `let x = 2` and `let y = x + 1` keeps its analysis. Change `1` to `true` and it must be checked again.

[DefinitionInputs](../src/language/statics/DefinitionInputs.re) tracks the names a definition uses and what they mean. [DefinitionWalk](../src/language/statics/DefinitionWalk.rei) lets [Statics](../src/language/statics/Statics.re) reuse work across edits, including inside modules, with the same answers as a whole check up to the names and ids of bound type variables.
