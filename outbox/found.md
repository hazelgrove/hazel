# Findings from widening the inputs

## Naming a function changes whether a call type checks

With seed 338 the naming law fails in cases 57 and 58. In the generated program, A and the result of F have the abstract signature S below. F returns a freshly sealed module.

```hazel
type S = {type T; let x : T; let read : T -> Int} in
```

The expression `F(A).read((fun (p : S) -> p)((A : ?)).x)` is refused. The call needs `F(A).T` and the projection has a distinct hidden type. Replacing the function with `(let y = (fun (p : S) -> p) in y)` is accepted.

## Additional findings in the tests

The two failures below are in the tests. Both reproduce on `origin/dev` at `e6e514c219`. The development branch renders modules differently. I replayed the reduced inputs directly there and on the merged branch.

### A capital letter outside the test's name pool

The law says a module line reads like the corresponding let line after converting the name. On the first version of the new generator, `QCHECK_SEED=42`, `Statics.ModuleDesign` case 986 failed. Its example had two outer unit fields and an empty implementation of a nested signature with two list fields. The types, faults and duplicate field names can all be dropped.

```hazel
module M = { module N = {} } in M
module M = { let n = {} } in M
```

The first result has field `N`, the second `n`. They print as `{ module N = {} }` and `{ let n = {} }` here, and `(N=())` and `(n=())` on dev. Adding the signature `{ module N : {} }` and its let counterpart gives the same discrepancy. The comparison converts `module` to `let` and lowercases X and Y in the result (only X on dev). The binder transformation lowercases every name. I used `X2`, the existing upper-case name for the third outer item. Both levels still declare `a` and `b`. No comparison was relaxed.

### Printing a two-edit example can hide the failure

The scripted history law reads the program after each edit. Its counterexample printer calls `show_edit` on the original text for every edit. Exercising the printer on every draw produced 107 / 110 / 99 exceptions out of 2,000 per seed. The law itself need not fail for the printer to be broken.

One shortest generated history starts with `let x = x in x`. With seed 1 it is draw 42, counting from one. Replace the x at offset 8 with `1 in 1`. Now wrap the four characters `1 in` at offset 13 in square brackets. The original is 14 bytes long. The printer reports `Invalid_argument "pos + len past end: 13 + 4 > 14"`. Seed 42 draw 27 and seed 338 draw 3 have the same invalid range. The dev printer fails at the same steps.

For the measurement I used `Test_TypingOrder.text_after` to advance the source before printing the next edit. All 6,000 scripted histories then printed. The temporary printer is outside the branch. The existing failure printer still has this fault.
