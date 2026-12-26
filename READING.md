# Reading of steps 9 (short parameters) and 10 (readonly, private)

Read: `baf590bc6b...a81f77f2cf` ("step 1") and `a81f77f2cf...b9cf5fcfd9` ("step 2"), the design files, and the code around both.
Ran: 231 programs of my own through `hazel analyze` and `hazel run` (173 on the build of step 2, 58 on the build of step 1), and 12 edits key by key in the editor.
Nothing is repaired. **No proposed repair was tried.** Line numbers are those of `b9cf5fcfd9` for step 2 and of `a81f77f2cf` for step 1.

Every fault below was reproduced. "Sure" is about the cause in the code; the behaviour is what the program printed.

| | Fault | Weight |
|---|---|---|
| F1 | Accepted program gets stuck: visible type member that mentions a hidden or readonly sibling | high |
| F2 | A literal cannot implement a signature whose type member mentions a hidden sibling | high |
| F3 | Function parameters of a readonly type are not checked for coverage | high |
| F4 | False "Match is not exhaustive", and stuck programs, through a second type member | high |
| F5 | `==` accepted on a readonly type that contains a function | high |
| F6 | `private` members stay in the module's value | high |
| F7 | The program's own result refused after `;`, `use`, `hide` | middle |
| F8 | A readonly type rebound later shows its sum, and can be made outside | middle |
| F9 | "Type member T is readonly but its signature shows it" where that is not the problem | middle |
| F10 | Reading members of a readonly type costs patterns × members | middle |
| F11 | A test that cannot fail | middle |
| F12 | The printer drops the word before `module` | low |
| S1 | Step 1: `module F() = …` cannot be written | high |

## 1. Faults in step 2

### F1. A program without errors gets stuck

```
module M : { readonly type T = + C(Int); type P = (T, Int); let p : P }
  = { type T = + C(Int); type P = (T, Int); let p = (C(1), 2) } in
let (_, n) = M.p in n
```

- **Now:** no errors; the run stops at `let (_, n) = ({ … }:{ … }).p in n`.
- **Should:** `2`. `piece-7-plan.md`, law 4: "a program accepted with T hidden is accepted with T shown, with the same value and steps." With `type T = Int` visible in the signature, the like program gives 2.
- **Also:** with a plain `type T` in the signature and the module given by a name (`let m = { type T = Int; type P = (T, Int); let n = 2 } in module M : { type T; type P = (T, Int); let n : Int } = m in M.n`). Reading any member is stuck, also one that does not use `P`.
- **Place:** `dynamics/transition/Ascriptions.re`, `seal` (448). `private_cast` (614) replaces the hidden siblings in the types of values (681), but the visible type members are compared without it: `type_member(name, ty)` at 657 and 723. There `ty` still says `T`, which does not meet `+ C(Int)`, so the cast never fits.
- **Sure:** very.
- **Repair:** give `type_member` the definition after `private_cast`, at both places. A generator for signatures where a visible type member mentions a hidden one would have found this; none draws it.

### F2. A literal cannot implement such a signature

```
module M : { type H; readonly type T = + C(H); let mk : Int -> T; let read : H -> Int }
  = { type H = Int; type T = + C(H); let mk(n : Int) = C(n); let read(h) = h + 1 } in
case M.mk(3) | C(h) => M.read(h) end
```

- **Now:** "Type member T is defined as + C(H) but its signature declares + C(H')". The run gives 4. `H'` is a name the reader never wrote.
- **Should:** no error. `docs/modules.md` 85: "An item may mention the types and modules before it." The same module passed by a name is accepted.
- **Also:** `type T = + C(H)`, `type P = (H, H)`, `type V = [H]` as visible members.
- **Place:** `statics/Statics.re`, the case for type items: `differs_from(expected_with(redefined))` (4599) and `differs_from(expected_as_declared)` (4623) are not told what the siblings are. The case for `let` items passes `~by` for this (4312). One rule in two places, and only one has it.
- **Sure:** very.
- **Repair:** one helper that gives the expected signature with the siblings filled in, used by both cases.

### F3. No coverage check for function parameters

```
module Tree = { readonly type T = + Leaf + Node(Int); let e : T = Node(1) } in
let f = fun (Leaf : Tree.T) -> 0 in f(Tree.e)
```

- **Now:** no error; the run is stuck at `(fun (Leaf …) -> 0)(Node(1))`.
- **Should:** "Match is not exhaustive". `private-types.md`, table: "only `Leaf` matched | Match is not exhaustive". `let Leaf = Tree.e in 0` does say it, and so does the same function on a visible type.
- **Also:** `let f(Leaf : Tree.T) = 0`, and inside a tuple parameter.
- **Place:** `Statics.re` 3567–3575. Coverage is checked at `embedded_typ(ctx, p_ty)`, which now ends in `Typ.erase_hidden` (`StaticsBase.re` 1272), so `Tree.T` has become `?`.
- **Sure:** very.
- **Repair:** check coverage at the normalized `p_ty`, and keep the erased type for the elaboration only.

### F4. A readonly type reached through a second type member

```
module M = { readonly type T = + C(Int); type P = (T, T); let p : P = (C(1), C(2)) } in
case M.p | (C(a), C(b)) => a + b end
```

- **Now:** "Match is not exhaustive"; runs to 3.
- **Should:** no error: this is the only constructor. Written without `P` it is accepted.
- **Also:** `Option(T)`, `[T]`, `+ K(T)` as the second member. Two forms also get **stuck**: a parameter `((C(a), b) : M.P)`, and `type Q = M.P in let q : Q = M.p in case q | (C(a), b) => …` stops at `case (C(1):T, 2)`.
- **Place:** `term/Typ.re`, `normalize_term`, the case for projections (4675–4678). It takes the definition from `members_of(ty)`, which leaves a bare `T` that belongs to no module. `project_named` (4300–4304) has the right rule: if the definition mentions a member, read it through the path. One rule in two places.
- **Sure:** quite. The stuck forms fit this cause (the bare `T` survives the erasing and stays as a cast), but I did not trace them.
- **Repair:** one function for "the definition of a member, read through its path", used by both.

### F5. `==` on a readonly type with a function inside

```
module M = { readonly type T = + F(Int -> Int); let a : T = F(fun n -> n) } in M.a == M.a
```

- **Now:** no error; the run is stuck at the comparison.
- **Should:** "Values of type M.T cannot be compared: the function type Int -> Int has no equality", which is what the visible type gives. `private-types.md`, question 1, allows `==` because "a pattern shows as much"; so it is as for the visible type.
- **Also:** a payload of another module's hidden type (`+ C(A.H)`), which should say that A hides what the type is.
- **Place:** `Typ.re`, `fun_in` (5302), the case for `ProdProjection` near 5455: for a readonly path it returns `None` without looking into the definition.
- **Sure:** very.
- **Repair:** visit the definition of a readonly path, with the guard that recursive types already use.

### F6. `private` members stay in the module's value

`private` is only left out of the type. The value keeps the member, and nothing takes it away. One cause, four effects:

| Program | Now | Should |
|---|---|---|
| `module M = { private let h = fun (n : Int) -> n; let x = 1 } in M == M` | no error, stuck | `true` |
| `module A = { private let h = 1; let x = 1 } in module B = { private let h = 2; let x = 1 } in A == B` | `false` | `true` |
| `module M = { private let h = 42; let x = 1 } in let m : ? = M in m.h` | `42` | `m` has no `h` |
| `module M = { private let h = 42; let x = 1 } in M` | shows `let h = 42` | shows only `x` |

- **Should, from the design:** "A module literal with qualified members is that literal ascribed with the signature it synthesizes, so nothing is new in the core: `private let h` is left out". With the signature `{ let x : Int }` written out, I ran the first, third and fourth: `true`, a stuck `{ let x = 1 }.h`, and `{ let x = 1 }`. The sentence in `design.md` that the running program "works with the actual values, and the stepper and probes show them" is about hidden types; there too a written signature takes away the values that it leaves out.
- **Place:** `Statics.re`, the module literal: `private_names` (4205, 4387) goes only into `have_items` (4851) and `as_sig` (4908). The elaborated literal gets no cast.
- **Sure:** very.
- **Repair:** when a literal has private names, elaborate it as `(literal : synthesized signature)`, as the design says.

### F7. The program's own result is refused

```
test true end; module B : { type T; let x : T } = { type T = Int; let x = 1 } in B.x
```

- **Now:** "Type B.T is hidden, and B is not in scope outside; return it in a module together with B".
- **Should:** no error. `piece-7-plan.md`: "The program's own result (32) must stay free of it, or every program that ends in a hidden value has an error." With the module before the `test` it is accepted.
- **Also:** after `use` and after `hide 1 in`. For `if` and `case` see question 1.
- **Place:** `Statics.re`: `~result` is not passed on by `Filter` (2911, 2935), `Seq` (2946) and `Use` (4078). `ModuleNames.result_of` (31) lists the same forms and has all of them. One rule in two places.
- **Sure:** very.
- **Repair:** pass `~result` on in these three.

### F8. A readonly type that is rebound later

```
module M = { readonly type T = + C(Int); let read(c : T) = (case c | C(n) => n end); type T = Bool } in
M.read(C(-5))
```

- **Now:** no error, `-5`. The type of `read` shows the sum, so anyone outside can make a value.
- **Should:** an error. `design.md`: "constructors outside only in patterns". An inner module that is rebound gives the "is hidden, and … is not in scope outside" error already.
- **Place:** `Statics.re` 4222 and `ModuleHelpers.exported_type` (127), which write out a type that is not exported.
- **Sure:** of the behaviour very, of the best place less. Rare.
- **Repair:** report it as an escape, as for the inner module.

### F9. A message that names the wrong problem

```
module M = { readonly type T = + C(Int); let x : T = C(1); let y = 2 } in
module N : { type T = M.T; let y : Bool } = M in N.y
```

- **Now:** "Type member T is readonly but its signature shows it".
- **Should:** say that `y` is `Int` and not `Bool`. `type T = M.T` is the design's own way to view it, and is accepted when `y` is right.
- **Also:** at an unfinished signature: `module M : { type T = ?; let x : T } = { readonly type T = + C(Int); … }` gives the same message, where a hole should give none.
- **Place:** `Statics.re` 791–808 (`exposed`), and the check at the item near 4567–4582 for the hole.
- **Sure:** very for the first, quite for the second.
- **Repair:** give this message only when the visible definition itself does not fit the readonly one.

### F10. Work that grows faster than the program

A `case M.xi | C(k) => …` for each of n members of one module, `hazel analyze`, user time with about 1.8 s of start-up:

| n | readonly | visible |
|---|---|---|
| 100 | 3.9 s | 3.4 s |
| 200 | 6.7 and 5.8 s | 4.2 and 4.5 s |
| 400 | 11.5 and 10.8 s | 7.6 and 6.5 s |

- **Profile at 400:** the statics take 10.6 s against 5.5 s; `sig_members` 8.1 s against 2.4 s.
- **Place:** `Typ.readonly_definition` (5049): each reading rewrites the whole signature (`sig_members(~self=path, s)`) to get one member. So patterns × members. The base has some of this too; readonly about doubles it.
- **Sure:** of the profile yes. The times are one or two runs each on a shared machine. At 800 both variants ran into my limit of 55 s, so I can say nothing there.
- **Repair:** read only the wanted member, or keep the result per path.

### F11. A test that cannot fail

- **Place:** `test/statics/Test_PrivateTypesDesign.re`. `stands_for` is described as the program that "is to give the same" (line 10). The only use (669) checks that it can be **read**; what it gives is never compared.
- **Should:** compare value and errors of the two programs. A row that returns or compares the module itself would then have found F6.
- **Sure:** very.

### F12. The printer drops the word before `module`

- **Program:** `module M = { private module P = { let x = 1 }; let y = P.x } in (M.y, M.P.x)`
- **Now:** the right error ("private can only precede let"), but also "SLOW PARSE … segment has 'module', source has 'private'".
- **Place:** `haz3lcore/pretty/ExpToSegment.re` 1446: `ModuleMod(_, mp, e) => ModuleMod(Plain, …)`.
- **Sure:** very. Low weight: only programs with that error. `hazel format` kept the word.
- **Repair:** keep the word.

## 2. Fault in step 1

### S1. `module F() = …` cannot be written

```
module F() = { let x = 1 } in F().x
```

- **Now:** "Broken expression" at `F()`, "Constructor is not defined" at `F`. The definition alone is enough (`… in 5`); also as an item of a module, and `F@<a>()`.
- **Should:** `1`. `let f() = 1 in f()` works, and so does `module F(u : ()) = … in F()`. Step 1 itself adds the empty form for module names (`Form.re`, `MakeTerm.re` 1998).
- **Place:** `haz3lcore/FastParse.re` 328, a line that step 1 did not touch. It turns `F(())` back into `F()` and picks the sort `Pat` or `Exp`, never `MPat`. The slow parser is right: the same definition has no error as soon as something else in the program forces it, for example a call written `F( )`.
- **Sure:** quite, from reading that line and from fast against slow.
- **Repair:** take the sort from the application's own tile. And let the generators for the parser laws draw an empty parameter list for `module`; none does.

## 3. Questions the design leaves open

1. **Results of `if` and `case`.** `if true then (module B : { type T; let x : T } = … in B.x) else ?` gives the error of F7. The sentence there covers it, but two branches can have two different hidden types. I would allow it when the branches agree.
2. **`@<…>` and implicit type variables.** `let f@<a>(x : a, y : b)` says "Type variable b is not bound", while `let f(x : b)@<a>(y : a)` still quantifies `b` (one of the step's tests says so). If a written `@<…>` is to switch this off, the message should say to add `b` there.
3. **Module parameters of `let` and `fun`.** `module F(X : S)` binds a module `X`; `let f(X : S) = X.x` and `fun (X : S) -> X.x` say "Constructor is not defined".
4. **A constructor as a parameter of `module`.** With `type O = + N + S(Int)`, `module F(N : O)` silently binds a new name `N` and accepts `F(S(3))`. `S(n)` stays a constructor. (`MPat.parameter`)
5. **`readonly type T = U` where `U` is a sum.** Now "Expected a sum type after readonly". Should it look through the name?
6. **`let h = 1; private let h = 2`.** The last one wins, so the public `h` disappears without a word, and `M.h` says "private to M".

## 4. Small things

- **An internal number in a message:** with two modules named `M`, "Expecting type M.T but got inconsistent type M~571.T".
- **`private let x = 1 in x` in a program:** "Variable private is not bound" and "Broken expression". It could say that the word goes before an item of a module. The same for `readonly type`.
- **`private 3;` as an item:** no error at all.
- **A constructor of a readonly type in a nested module:** only "Constructor is not defined", without the hint that one level gives. If several modules have it, the hint names the last.
- **Step 1, `type S = { let f@<a>(x : a) : a }`:** beside the right message also "Expected a constructor" and twice "Type variable a is not bound". `let (f@<a>(x : a), y) = …` gives only the last two kinds, and no message that says what is wrong.
- **`Abbreviate.re`** does not count the width of `private ` and `readonly `.
- **`Statics.re` 4199, `expected_with(~by)`** builds the whole expected signature again for each `let` item when the signature hides types. That is n² by reading; at 400 members I could not measure it.
- **Catch-alls that the steps add.** The guidance asks for each to be listed; I did not judge each one. Some are on pairs and options, not on variants.
  - Step 2: TyDi 160, 162; TyDiCtx 139; MakeTerm 1886, 1888, 1963, 1965; Segment 366; Insert 151, 156, 170; Ascriptions 38, 699; ConstructorStaticsHelpers 465, 486, 491, 500, 511, 525, 531, 551; ModuleHelpers 434; ModuleNames 44, 86, 255, 272; Statics 803, 819, 2976, 4197, 4219, 4319, 4338, 4384, 4386, 4396, 4419, 4673, 4891, 4901, 4903, 4906, 7860; Mod 304, 337; Naming 291; Sig 127, 133, 140, 376; Typ 1054, 1521, 4118, 4305, 5046, 5242, 5260, 7177; CursorInspector 1955.
  - Step 1: Exp 1054; MPat 108 (this one is behind question 4).

## 5. What I tried that was right

Step 2, readonly:
- constructing outside is refused, also through a second type name, in a functor and through a module parameter; a second name in the module keeps the type
- the path is kept through `if`, lists, tuples, functor results and second module names; inner modules, also two deep
- two and more type parameters, polymorphic functions, implicit type variables, labeled payloads
- recursive and nested coverage in `case`, redundant rules, a wrong constructor
- readonly types that mention another readonly or visible type
- sums that do not match the signature are refused; sealing again through `if`, parentheses and blocks
- a list with values of two modules' types is refused; a mix of readonly and visible is refused
- holes in the definition, in the items and in the signature; views `type T = M.T`
- a rebound or unnamed module and an escape out of a function are refused with a fitting message

Step 2, private:
- second names, nested modules, tuples, functions, recursion, functors
- a private value used inside, and a type that goes through a private module
- "is private to M", and the messages for `private type`, `readonly let` and `private module`
- `==` with the signature written out

Step 1:
- the design's `module M@<a>(X : Ord(a)) : Set(a)`; a functor used at two types and twice; a second name for it
- only type parameters, several groups, the order of `@<b, a>`, recursion, a polymorphic argument
- duplicate names are refused; `Int` as a type parameter is refused; shadowing; no capture in evaluation
- labeled parameters, two module parameters, one without a type, holes and unfinished bodies, printing inside a function

Editing, step 2: 12 edits typed and deleted key by key, with evaluation after every key. They add and drop `readonly` and `private`, change a private value, a payload, a payload's type, a definition, a second name, add items, and put `readonly` in a signature. After every key the incremental value was that of a fresh evaluation, and at the end errors and value were those of the plain text.

## 6. What I did not try

- **Both steps together.** Step 1 is not an ancestor of step 2; both leave from `6e610fea09`, and merging them conflicts in Substitution, Statics, Equality, Mod, Sig, TermBase and two tests. So `private let f@<a>(x : a) = …` was never run. This needs its own reading after the merge.
- The steps' own suites, the quick and the full suite, formatting, CI and perf-compare: not run, as no source changed.
- The browser: completion, inspector and the other panels were only read. The edits ran in the editor's code without a browser.
- Editing in step 1.
- The edits ran with one seed.
