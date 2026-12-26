# A reading of "the list, option and pair functions have types"

Read: `git diff ff74b28322..f9cd624752`. "Before" is ff74b28322, "now" is f9cd624752.
I ran 399 programs of my own, 94 generated ones for depth, the 73 slides under `hazel-programs/docs`
and 244 programs from the tutorials (solutions, hints, examples), each on both versions. Values,
types, errors and walks come from a throwaway driver that calls the same functions as
`./hazel analyze` and `./hazel run`. Nothing is repaired.

A name with `u` (`umap`, `ulen`) is a function written in the program with the builtin's type. Where it
fails before this step too, the rule belongs to a step below, and this step only brings it to the builtins.

**In one paragraph.** Annotated code, pipes, `fold` with a tuple or labeled state, late `.a` and tuples
that take their labels from a function are right, and often better than before. The trouble is code
*without* annotations, where a type is `?`: programs that gave a value now get stuck without an error (1),
or are refused (2, 3, 4). No generator draws that shape. Points 1 to 5 should be settled before
the pull request.

## Faults (all reproduced)

### 1. Accepted without an error, and stuck: a builtin given where a `?` is expected

    let apply = fun f -> f([1, 2]) in apply(length)

- **Before:** `2`. **Now:** no error, and the value is the stuck `(typfun a -> fix length -> ...)([1, 2])`.
- **Also:** `apply(head, [1, 2])` with `fun (f, xs) -> f(xs)`; `length |> apply`; `compose(length, reverse)`,
  `twice(tail)` and `flip(append)` without annotations; a student's own `mymap(length, ...)` or
  `myfold(append, [], ...)`; `count(xss, is_empty)` with `fun (xs, p) -> length(filter(xs, p))`;
  `let f : ? = reverse in f([1, 2])`; `H(length)` for `H(?)`; `case Some(length) | Some(f) => f([1]) ...`;
  a list or tuple annotated `[?]` or `(?, ?)`; a function `run` in a module.
- **Design:** "It finds no arguments for a function that is expected where a `?` is". The limit is written
  down, but not that the program is accepted and stops. "The elaboration calls `map@<Int, Int>`" fails here.
- **Place:** Statics.re, `instance` in `add`: `Typ.meet(?, poly ...)` succeeds, so `Inference.instantiate`
  is never asked.
- **Below:** the user's `id` is stuck in the same way before this step. For builtins it is new.
- **Sure:** yes.
- **Repair:** (a) evaluation applies a `typfun` that meets an ordinary argument at `?` first; or
  (b) statics instantiates at `?` where a `?` is expected. (b) breaks `let f : ? = Some in f@<Int>(3)`,
  which page.md lists as a test, so I recommend (a). Until then, at least an error at the use.

### 2. A partial application is refused, for the user's own functions too

    let first3 = take(_, 3) in first3([1, 2, 3, 4])

- **Before:** `[1, 2, 3]`. **Now:** "Type argument a is not determined by this use".
- **Also:** `drop(_, 1)`, `nth(_, 1)`, `zip(_, [1, 2])`, `map(_, fun xs -> length(xs))`,
  `fun n -> take(_, n)`. The user's own `umap(_, fun x -> x)` and `pair(_, 1)` worked before this step
  and are refused now. `let` need not even use the result: `let first3 = take(_, 3) in 1` has the error.
- **Design:** "A deferred argument `_` supplies no type" is this step's sentence. "A given `?` gives `?`"
  was the rule until now. Tutorials 10 and 16 teach partial application; their own example,
  `map(_, fun x -> x * 2)`, still works.
- **Place:** Inference.re, `fits`, the new `Option.is_none(Exp.deferral_number(e))`.
- **Sure:** yes. With only that condition removed, all of these work again except `map(_, length)` and
  `map(_, fst)` bound by `let`. Of the quick cases of `BuiltinInference` and `Inference` one fails, and it
  shows what the condition is for: `[(x=11, y=false)] |> map(_, fst)`.
- **Repair:** a `_` counts last, not never. Give its fact a source of its own, which `Solver` uses only for
  an unknown that would otherwise be `Nothing`.
- **Same family, other cause:** `let on12 = map([1, 2], _) in on12(fun x -> x + 1)` and `map(_, _)` were
  `[2, 3]` and `[2]`, and are refused.

### 3. A builtin as an argument is refused where the element type is `?`

    let sizes = fun xss -> map(xss, length) in sizes([[1], []])

- **Before:** `[1, 0]`. **Now:** "Type argument a is not determined by this use" at `length`.
- **Also:** `map(ps, fst)`, `filter(xss, is_empty)`, `flat_map(xss, reverse)` in a function without
  annotations; `let xs : ? = [[1]] in map(xs, length)`; `map([], length)` and `map([], fst)`;
  `apply(length)` for `fun (f : ? -> ?) -> ...`; `let f : ? -> ? = reverse in ...`.
- **Design:** "An expected `?` says nothing", so the refusal follows the letter. But `fun xss -> map(xss, reverse)`
  written as `fun xss -> map(xss, fun xs -> reverse(xs))` is accepted, as `xs` then *gives* a `?`.
- **Place:** Solver.re: the inner unknown is only expected to be a part of a `?` and ends as `Nothing`.
- **Below:** the same with `umap` and `ulen` before this step.
- **Sure:** yes. **Repair:** when nothing else is left to learn, an unknown that was told `?` becomes `?`
  and is not refused. This and the repair of 2 are one rule: "`?` counts last".

### 4. `assoc`, `unzip` and their family refuse pairs with labels

    let table = [(key="a", value=1)] in assoc(table, "a")

- **Before:** `1`. **Now:** "Type argument b is not determined by this use", which says nothing of labels. With the
  list written in the call it is "Unexpected label key; no labels were expected".
- **Also:** `unzip(rows)`, `split`, `assoc_opt(to_lvs(...), "a")` (this step's own rows of `(label=..., value=...)`),
  and a table of an annotated `type Row = (name=String, age=Int)`.
- **Design:** "`fst` and `snd` read by position ... their labels are open". The bodies of these six read
  by position too: `unzip`, `split`, `assoc`, `assoc_opt`, `mem_assoc`, `remove_assoc`.
- **Place:** BuiltinsList.re, `prod([a, b])` in their `arg`.
- **Sure:** yes; whether it is wanted is for the design, but it is a program that worked.
- **Repair:** the open label slots of `pair_arg` (BuiltinsBase) for the arguments of all but `remove_assoc`.
  That one gives the pairs back: with open slots the labels would be lost from its type. Before, it also
  lost them from the values (`remove_assoc(table, "b")` gave `[("a", 1)]`).

### 5. A shipped slide has an error more than it is meant to, and a test on this branch fails

- **Program:** `hazel-programs/docs/b2t2/errors-using-tables-brownjellybeans.hz`. Before 1 error, now 2:
  "Type argument a would be both row and JellyAnon" at `filter(t, keep)`.
- **Test:** `bash test/run_node.sh test SlideErrors` fails: "1 errors meant, 2 found". The case is `Slow`, so
  the quick tests do not show it.
- **Sure:** yes. The new error is right: `keep` takes a `JellyAnon` and the list holds `row`s.
- **Repair:** the count in Test_SlideErrors.re becomes 2, with a look at whether the slide still says what it means.

### 6. The wrong message where an argument is missing, too many or swapped

| Program | Before | Now |
|---|---|---|
| `map(fun x -> x + 1, [1, 2])` | "Expecting type [?] but got ... ? -> Int", at the argument | "Type argument a is not determined ...; Type argument b is not determined ..." at `map` |
| `fold_left([1, 2], fun (a, b) -> a + b)` | "Expecting a tuple of 3 elements but got 2 elements" | the same two sentences |
| `map([1], fun x -> x, 3)` | "Expecting a tuple of 2 elements but got 3" | the same |
| `length(3)`, `head((1, 2))`, `fst((1, 2, 3))` | "Expecting type [?] but got inconsistent type Int", and so on | "Type argument a is not determined ..." |

- These are the commonest mistakes of a beginner, and the message now names neither the place nor the cause. It
  advises `map@<Int, Int>`, and with that written the old message comes back.
- **Design:** "An argument that nothing says is an error at the use" does not foresee that the argument *disagrees*.
- **Place:** Inference.re, `next`/`learn`. **Below:** the same for `umap` before this step.
- **Sure:** yes. **Repair:** where the argument does not fit the function's type at all (`Typ.meet` is None with every
  unknown a `?`), instantiate at `?` and let the ordinary error stand.

### 7. Walks double with each nested callback that has a `let` in it

    map([(a=1)], fun x0 -> let y0 = map([x0], fun x1 -> let y1 = ... in y1) in y0)

| Depth | 1 | 2 | 4 | 6 | 8 | 10 | 12 |
|---|---|---|---|---|---|---|---|
| Walks before | 2 | 3 | 5 | 7 | 9 | 11 | 13 |
| Walks now | 6 | 14 | 62 | 254 | 1,022 | 4,094 | 16,382 |
| Statics now | | | | | 0.8 s | 2.9 s | 11.5 s |

- **Design:** "one that begins with the same types is walked once". Each inner definition is solved for `x` at an open
  type and again at the found one, and so is everything in it.
- **Without a `let` it is bounded:** nested callbacks 1 to 12 deep take 2 walks, pipes with a late `.a` 4 or 5, a chain
  of late fields 2, `case` in the callback 2. With `fold_left` and a `let` it is quadratic (54 walks at depth 8), with
  a `let` of a function too (88 at depth 8).
- **Below:** `umap` doubles before this step too. This step brings it to `map`.
- **Not seen by a test:** `make ci-test-perf` passes; no family there nests a `let` in callbacks.
- **Sure** of the numbers; of the cause from reading. **Repair:** in step 1. A definition whose variables still have an
  open type is walked for its facts only, and solved once they are known. Add this family to the budgets.

### 8. `to_lvs(row)` in a polymorphic function has an error, and the slide was changed to fit

    let f : [r] -> [r] = fun t -> filter(t, fun row -> any(to_lvs(row), fun e -> e.value == 1)) in f([(a=1, b=2)])

- **Before:** no error. **Now:** "All entries in the argument must have labels, but some were not provided:
  [(label=String, value=?)]". The value is right in both.
- `table-api-missing-values-dropna.hz` had this shape. The step writes `to_lvs(row : ?)` there, with a comment.
- The error is defensible, but the message is not: no entry lacks a label. `select_labels(row, ...)` in the same place
  says "Argument must be a tuple", also for a row that is one.
- **Sure:** yes. **Repair:** a message that says `row` has the type `r`, of which no labels are known.

### 9. The tests can pass without the golden file, and no law draws the shapes of 1 to 4

- **Shard:** run where the table cannot be found, the cases 3 to 60 of `BuiltinInference` end with "Test Successful.
  0 test run", exit 0. Only the case "builtin table" fails. So a shard without that one case passes having read and run
  nothing. All shards together still fail.
- **Laws:** every generated program begins as `map@<...>(...)` with its arguments written, so the laws can only draw
  programs whose arguments can be found. That is why faults 1 to 4 were not seen.
- **Repair:** a missing table fails each case that needs it (it is a declared dependency of the test, so it is
  only missing by mistake). A second law: a program without annotations gives the same value with
  `f` as with `fun x -> f(x)`. It fails on 1 and 3 as they are.

### 10. A bare builtin primitive has another type as a value

- `fst@<Int, Bool>` has the type `(?=Int, ?=Bool) -> Int`. Its value is `fst`, and statics gives that value
  `poly a, b -> (?=a, ?=b) -> a`. The unapplied `fst` evaluates to `typfun a, b -> fst` of type
  `poly a, b -> poly a, b -> ...`.
- **Place:** Statics.re, `BuiltinFun`: it takes the type of the name from the context, which now has the `poly`.
- **Sure:** yes for the types. I found no program whose result is wrong through it. **Repair:** the type of a
  `BuiltinFun` is that of its `typfun`'s body, or `BuiltinFun` carries its type arguments.

## Questions the design leaves open

1. **Is `?` an answer of last resort?** Faults 2 and 3 are one question: may a use whose argument only `?` speaks for
   be `f@<?>`, as it was before? For: gradual programs stay gradual, and teaching code runs. Against: a
   forgotten type is no longer pointed out. I recommend yes.
2. **`None` alone.** `find_map([1, 2], fun x -> None)`, `filter_map(xs, fun x -> None)`, `option_to_list(None)`,
   `option_bind(Some(1), fun x -> None)` and `partition_map(xs, fun x -> L(x))` worked and are refused. In work with
   the constructors; the unfinished program (first branch written, `None`) shows it while one types.
3. **Lists and branches of builtins.** `[length, fun xs -> 0]`, `if c then length else fun xs -> 0`,
   `let pick = if c then fst else snd` had one type and now have an error. The design names the limit; it
   now meets builtins. `[reverse, tail]` and `if c then take_while else drop_while` are fine.
4. **Mixed lists.** `append([1], ["a"])`, `cons("a", [1])`, `map([1, "a"], f)` ran and are now errors. That follows from
   the table. I only note it, as it is the most visible change.
5. **A variable with an unlabeled value.** `let f : (a=Int) -> Int = ... in let xs = [1] in map(xs, f)` gave `[1]` and is
   refused ("both Int and (a=Int)"), while `map([1], f)` is accepted. A variable is not a literal, so
   this may be meant. The same for `umap` before.
6. **`hd`** is a new builtin ("absent" in the table's column Base). Nothing in the design asks for it.

## Small things

- **Shown outside:** a bare `map` shows `typfun a, b -> fix map -> ...` and the body of `mem` shows `any @< a >`; the
  user's `id` shows no `typfun`. `with_stable_ids` gives each node an ordinary id, so the implicit parts are not
  recognized as implicit (read in the code; the display itself is reproduced).
- **`?=` shown outside:** `map(_, fst@<Int, Bool>)` has the type `[(?=Int, ?=Bool)] -> [Int]`. A user who copies that
  annotation gets a written hole, which behaves otherwise: `let f : (?=Int, ?=Bool) -> Int = fst in f((x=1, y=true))`
  is accepted and stuck (before too).
- **Open slots let lists mix labels:** a list typed `[(?=Int, ?=Bool)]` holds `[(x=1, y=true), (u=1, v=true)]` without an
  error. It takes a contrived program.
- **A second error from the first:** `map([(x=1, y=true), (y=false, x=2)], fst)` has the error on the list and now also
  "Type argument b is not determined" at `map`.
- **`filter_map(xs, f)` with the student's own `Just`/`Nothing`** says "Type argument b is not determined" and not that
  an `Option` is expected. Before there was no error, and it was stuck.
- **The column `Base` of builtins.tsv** is read by nothing and tells history. It can go.
- **docs/type-inference.md** links the table twice, "builtin examples" and "examples".
- **BuiltinsADT.re:** the comment above `var_typ` lost its indentation and ends in an empty line.
- **Quick tests:** `BuiltinInference -q` takes about 6.4 s for 186 cases in one process, its start included.

## Of the steps below, shortly

- Stuck without an error where a `?` is expected (1), refused at an element type `?` (3), the message for
  wrong arguments (6), the doubling of walks (7): each with `id`, `umap`, `ulen` before this step.
- `umap([[(10, 3)], [(b=1, a=2)]], fun xs -> umap(xs, sub))` is refused ("both [(Int, Int)] and [(b=Int, a=Int)]"), though
  the flat `[(10, 3), (b=1, a=2)]` takes its labels from `sub`. Now also with `map`.

## A second list beside the table in Builtins

I found none in the sources. Types, parameters and the `typfun` come from `arg` and `ret` alone, and the printer uses
the same `builtin_typ`, whose copy this step removed. The tests take the names from the lists in the code, so a builtin
without a row fails. By hand stand only the signature in tutorial 16 and similar texts, which agree.

## Tried and right

- **Pipes and order:** `xs |> map(_, fun r -> r.a)`, chains of `filter`, `map`, `fold_left`, `concat`, `reverse`; `take(_, 1)`
  in a pipe; `fold_left(_, _, 0)`; the arguments in a variable, `map(args)`.
- **Folds:** a tuple, a labeled tuple, a list pair, an `Option` or `None` as state; `(0, 0)` that takes its labels
  from the step, which was stuck before; `cons`, `append` as the step.
- **Two builtins:** `map(xss, length)` at a known type, `fst(unzip(...))`, `compose(length, reverse)` with an annotation.
- **Empty lists:** `map([], f)`, `fold_left([], ...)`, `reverse([]) == []`, `map([[]], length)`, `length([])`.
- **Builtins as values:** bound with `let` and used at two types, in plain and labeled tuples, in modules, modules in
  modules and `module K = L`, for a `poly` parameter, at an annotation `[a] -> [a]` (an error before), under an
  alias `a` or a user's `Option`. Comparing them is the same error as before.
- **Labels:** late `.a` through `head`, `find`, `let`, nested pipes; permuted rows; a missing label is found now;
  constructors with labeled payloads; `sort` with a labeled comparison, which was stuck before.
- **Types:** recursive and parameterized types, quicksort and tree insertion without annotations, implicit parameters.
- **Holes:** `map(?, f)`, `map(xs, ?)`, `fun x -> `, `x + `, `[1, ?]`.
- **Soundness:** no result of a program without errors had a type inconsistent with the program's, except 10. A `?`
  that holds a `String` where an `Int` is found is now caught by a cast at the element.
- **Slides and tutorials:** all 244 tutorial programs have the same values and errors as before; of the slides only 5.
- **Suites:** `BuiltinInference` with its slow cases, `Inference` (quick), the incremental evaluation suites
  (133 quick cases: evaluate, edit, evaluate) and `make ci-test-perf` pass. `SlideErrors` does not.

## Not tried

- The browser: probes, the inspector, the "Implicit quantifiers" setting. No probe was looked at.
- Edits of my own through the editor; for those I rely on the incremental suites.
- A module as an argument: my programs for it were written with the wrong syntax and show nothing. Members of modules,
  nested modules and second names are covered.
- Other random seeds, and the whole quick or full suite.
- `bench/perf-compare.sh`. A rough look at four table slides, ten runs three times on a busy machine, had the
  evaluation slower in each middle value (22 against 16 ms, 27 against 20, 13 against 11, 98 against 73). The spread
  within one version was as large, so this needs the proper comparison before the pull request.
