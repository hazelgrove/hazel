# Findings from widening the inputs

All 22 affected laws ran at seeds 1, 42 and 338 on the merged modules revision. The two red laws below are unchanged. Their full runs still draw the counterexamples. Seed 42 passed all 22.

## Naming a function changes whether a call type checks

The naming law requires the function and the same function bound to a name to give the same verdict. These are the shortest two forms I found that give different verdicts. Try each line separately.

```hazel
(fun a:{type T;let x:T}->a)(?).x+1
let f=fun a:{type T;let x:T}->a in f(?).x+1
```

The merged branch rejects the first addition. It expects Int and gets a hidden T. It accepts the second. With the original parameter annotation and a concrete argument whose type is a hole the same difference remains.

```hazel
(fun(a:{type T;let x:T})->a)((1:?)).x+1
let f=fun(a:{type T;let x:T})->a in f((1:?)).x+1
```

With `{type T=Int;let x=1}` as the argument, both additions were rejected, including when the literal was ascribed to `?`. This comparison concerns static acceptance. I did not test execution of the accepted expression.

`origin/dev` at `e6e514c219` rejected both reduced forms while parsing the abstract type declaration. It never reached the type comparison. The same happened with the original generated clients.

In the generated example, write S for `{type T; let x:T; let read:T -> Int}`. A and F(A) have that abstract signature. Hazel refused `F(A).read((fun (p : S) -> p)((A : ?)).x)` and accepted the version with `(let y = (fun (p : S) -> p) in y)`. The first needed `F(A).T` and got a distinct hidden type. Seed 1 also found the version returning `(p : S)`.

* `QCHECK_SEED=338 bash test/run_node.sh test '^Module equality laws$' 57-58`
* `QCHECK_SEED=1 bash test/run_node.sh test '^Module equality laws$' 59-60`

## Deleting one equals sign leaves stale molds

The one-edit law requires the editor's stored molds to agree with a fresh remolding of the segment. Type `@<{type=` one character at a time and delete the selection [7, 8), the final equals sign. The merged branch reports `Stale_molds`. The same `fault_after` check on dev reports no fault. Deleting the last character of `@<{typex` or `@<{type?` passed here too.

Seed 338, part 46 of 48, originally typed `undefined + {} @< {type ?=??} >` and deleted the suffix `=??} >` at offset 25. That larger input also passed on dev. The paste addition changed the random sequence. The failing action came from the existing deletion generator.

`QCHECK_SEED=338 bash test/run_node.sh test '^Typing Order: Edits$' 327`

## Additional findings in the tests

Both failures below reproduce on `origin/dev` at `e6e514c219`. The development branch renders modules differently. I replayed the reduced inputs directly there and on the merged branch.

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
