# Types by definition

After each edit or change of probes, checking just the affected definitions must give the same types, marks, warnings, contexts, elaboration and source ids as checking the whole program again.

```hazel
let x = 1 in
let f = fun n -> n + x in
let y = 3 in
f(y)
```

Change `1` to `2` and only `x` needs a new analysis. Change it to `true` and the checker also revisits `f` and marks the addition. Either way it keeps `y`. Changing `f(y)` to `f(3)` leaves the analysis of `3` in the definition of `y` intact, but now `y` needs an unused warning.

[DefinitionInputs](../src/language/statics/DefinitionInputs.re) tracks the names a definition uses and what they mean. [DefinitionWalk](../src/language/statics/DefinitionWalk.rei) lets [Statics](../src/language/statics/Statics.re) reuse work across edits, including inside modules. Two checks can choose different fresh names for the same bound type variable. When an expanded type must rename a binder to avoid capture, the binder and its uses keep their source ids. Equal arguments written in different places, as in `T(Int) -> T(Int)` with `type T(a) = a`, also need their own ids.

On the way down a chain the checker analyzes each definition. On the way back it finishes the binding using the references in its scope. If the inputs of a definition are unknown, an edit to its context requires checking it again.

A literal module can have parentheses, a projector or a type annotation around it. These leave both the walk and the caret free to reach its members. In `let m = ({let a = 1; let b = 1}) in m.b`, the caret on the second `1` targets that occurrence. On `m` in the binding it targets the whole definition.

A module still decides which bindings it exports, how later bindings shadow earlier ones, and how a written signature narrows the result. For example, in `module M : { module N : { let x : Int } } = { module N = { let x = 1; let y = 2 } } in M.N.y`, the outer signature hides `y`.

When a member defines a type differently from its signature, the checker tries the affected bindings against both interpretations. Those decisions extend into nested modules. The trial and any resulting second pass check that part together, without reading or saving individual binding results. In `module M : { type T = Bool; let x : T } = { type T = Float; let x = true } in M.x`, changing `Bool` to `Int` changes whether `x` fits even though the trial gives it the same unknown type.

After checking a module, the walk keeps its previous context if its surroundings and all the entries it adds are unchanged. In a chain where each module defines `type T = M.T` using its predecessor, changing a number leaves the exports intact. The following definitions can then skip tracing their dependencies all the way to the first module.

The editor keeps a walk for the current check. Undo keeps the answers and drops the walk. The next local check starts cold.

[The comparison](../test/Test_TypesByDefinition.re) reads the semantic input again and runs the same typing rules without the definition walk or the memo for whole programs. It checks links between generated ids consistently throughout the answer. Source addresses and the keys of the answer are fixed. The two paths share the typing rules, so [the tests for warnings and references](../test/Test_UnusedWarnings.re) also predict which binder each generated use belongs to from the source alone. [The scaling tests](../bench/scaling/families.re) count analyses and finishes separately.

The tests also check that work is actually saved. A definition can acquire a different context without losing the analysis of its expression. The tests follow the analysis itself across such edits. The count of new analyses leaves open how much work it takes to assemble a module. Undo history can still hold many answers.
