# The laws of the coming modules

*Work in progress: finished files are entered as they are read.* Branch `try/modules-joined`, read at cbbb62736a against 055f818112. Steps: 1 = 819d335080, 2 = e6a344ad58, 3 = 974a787e3d, 4 = de0d8ca87d, 5 = f3b6806d21, 6 = cbbb62736a.

## 1. Printing and reading back

### printed paths read back in both parsers (test/statics/Test_ModuleCallsDesign.re:917)
### both parsers read the printed client (test/statics/Test_PrivateTypesDesign.re:942)
**Step.** New in 6.
**Statement.** For every path of a type such as `M@<Int>(3).T`: both of its prints read back as the same type, and `x : path` is read alike by the Menhir parser and the editor's. For every client of a readonly sum, or a module with `private module` or `readonly module` in it: its print is read as the same term by both parsers.
**Inputs.** Paths of a call, an instantiation or both, six kinds of argument; the clients of the private design; quick 8 and 1, full 100 and 80.
**Exceptions.** Second law: parentheses and projectors.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no. Both are the general law "Menhir and maketerm are equivalent" on other programs; since step 6 its generator draws such paths and modifiers too, so both could go if that law is run on enough of them.

## 2. Names and scope

### a type written out is shown as it was written, where it was (test/statics/Test_Statics_Naming.re:1240)
**Step.** New in 3; the programs got second names for modules and left-out members in 4.
**Statement.** For every type A written in a `let it : A` and used at once: A as statics has it, and A with every alias written out, are both shown as the type was written.
**Inputs.** Up to 5 bindings of types, families, modules (some at a signature, some second names), then a pair of types of depth 2; quick 3, full 300.
**Exceptions.** Parentheses. Programs may have errors; nobody looks.
**For us.** Readable now: yes | claims more than it checks: yes: "as written" is the type of `it` from statics printed by the same printer with an empty context, not the source text | weak or wrong: a fault of the printer that does not depend on the context is not noticed.

### what is shown, read where it is shown, is the type (test/statics/Test_Statics_Naming.re:1269)
### A type that is shown reads as it is, or has a tag (test/evaluator/Test_Evaluator_ModuleLaws.re:1847)
### a type in a message, read where the error is, is that type (test/statics/Test_Statics_Naming.re:1551)
**Step.** The second in 1 (in 5: short quick programs, and only draws with a comparison count); the first and third in 3, with wider programs in 4.
**Statement.** For every type A shown at a place of a program: if no name in the text has a tag (`T~1`), the text, read as a type at that place, equals A up to aliases. The first law says it of the printer, also for A written out in full; the third of the types in the texts of seven kinds of error; the second of the type in one "inconsistent type" error, seen through the checker.
**Inputs.** First: the generator of the law above, with up to 3 more bindings after `it` that hide names; quick 3, full 600. Second: two groups of declarations of `M`, `A`, `B`, the second hiding the first; quick 1, full 100 (at least 50 comparisons). Third: a program with six errors at once, also type variables without a definition; quick 2, full 120.
**Exceptions.** A text with a tag is not read back. The first asks only that each tagged name is one of a recursive type in scope, the third that the tag is needed, the second that the text without the tag has an error. The first two of Naming treat `(?)` and `?` as one. The third gives names to the variables of hidden quantifiers first, and passes over every message that has not the expected wording; only the full run asks that all 7 kinds were seen.
**For us.** Readable now: the first two yes, the third no: the property is lost among message forms | claims more than it checks: the first and third yes, as their names do not say that tagged types are left out; the second no | weak or wrong: the second tests only that the text is accepted for the value, so a type shown as `?` would pass. **It could go**: the first covers the printer with equality, the third the messages; keep its rule about tags.

### what is shown where nothing is in scope has no name in it (test/statics/Test_Statics_Naming.re:1276)
**Step.** New in 3, wider programs in 4.
**Statement.** For every type A written out in full: shown with an empty context it has no tag, and it reads back in the empty context as A.
**Inputs.** As the first law above; quick 3, full 300.
**Exceptions.** `(?)` and `?` are one.
**For us.** Readable now: yes | claims more than it checks: no: a name left in would read as an unbound one | weak or wrong: no. It is the law above at the empty context and could be one with it.

### names change no comparison (test/statics/Test_Statics_Naming.re:1286)
**Step.** New in 3, wider programs in 4.
**Statement.** For every pair of types A, B: with the remembered names and without them, the pair is equal, and consistency, equality up to aliases and the meet of A and B come out the same.
**Inputs.** The two types of the first law; quick 3, full 300.
**Exceptions.** none.
**For us.** Readable now: yes | claims more than it checks: slightly: these four functions, not every comparison (precision, matching and joins are not tried) | weak or wrong: A and B are drawn apart, so most pairs are inconsistent and have no meet; nothing counts them.

### names change no result (test/statics/Test_Statics_Naming.re:1311)
**Step.** New in 3, wider programs in 4.
**Statement.** For every type A of such a program: `(v : ?) : A` evaluates to the same with the remembered names in the elaborated program as without them, for v = 1, [true], (1, true), fun x -> x.
**Inputs.** As above; quick 3, full 200.
**Exceptions.** Names themselves are not compared.
**For us.** Readable now: yes | claims more than it checks: yes: "result" is that of casts of four values | weak or wrong: no.

### the order in which types come together does not decide the name (test/statics/Test_Statics_Naming.re:1832)
**Step.** New in 5.
**Statement.** For every 2 to 4 holes at types of one shape, put into one list in six ways (literal, `::`, `@`, `if`, `case`, shuffled): the list's type is shown the same each time, with the same note about names that disagree.
**Inputs.** Up to 7 aliases, families, recursive types and module types of parts of the shape; no unknown parts; quick 2, full 300.
**Exceptions.** Types with `?` in them; parentheses.
**For us.** Readable now: yes, but the name should say "without unknown parts" | claims more than it checks: that exception is not in the name | weak or wrong: it does not ask that the type or the name is right, only that it is the same.

### names that are shared change no type (test/statics/Test_Statics_Naming.re:1838)
**Step.** New in 5.
**Statement.** For every two types A, B of one shape: A renamed after B (`called_as`) is A, and their meet with the names that both share is their meet, where "is" means each is as precise as the other.
**Inputs.** As above, with unknown parts; quick 7, full 300.
**Exceptions.** No meet: the second half says nothing.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no. It belongs beside "names change no comparison".

## 3. Types: equality, meets, normal forms

## 4. The type checker

## 5. Elaboration

## 6. Evaluation

## 7. Modules and signatures

### A path means the same in a program, a module, a signature and a type's expression (test/evaluator/Test_Evaluator_ModuleLaws.re:1831)
**Step.** New in 1.
**Statement.** For every list of declarations of modules and types and a path p into it (`M.T` or `B.T`): the set of five test types whose value is accepted at p is the same when the declarations stand in a program, in a module, in a signature, or in the expression of a `proof_of` type.
**Inputs.** 2 to 5 declarations of `M`, `A`, `B`, among them `M = M`, `M = A`, families, sums, with an outer `M`; quick 1, full 100 (at least 20 where p is one of the types).
**Exceptions.** The signature is tried only if no two declarations have one name.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: where p is no type (as for most draws) it only checks that it is none everywhere; the reason may differ.

### A type declaration is reported the same in a program, a module and a signature (test/evaluator/Test_Evaluator_ModuleLaws.re:1839)
**Step.** New in 1.
**Statement.** For every list of declarations, right or wrong: the sorted texts of all errors and of the warnings about types are the same in a program, in a module and in a signature. The signature, as shown, never names a member before it declares it.
**Inputs.** As above, also with a base type redeclared, wrong arity, a parameter twice, unbound names; quick 10, full 1000 (at least 500 with something to report).
**Exceptions.** Warnings about value names; signatures with a name declared twice.
**For us.** Readable now: yes, but the clause about the shown signature is another law and is not in the name | claims more than it checks: no | weak or wrong: texts are compared, not the places they stand at.

### What a name stands for is what it is bound to (test/statics/Test_Statics_ModuleNames.re:403)
**Step.** New in 4.
**Statement.** For every binding of a pattern to a tuple with modules in it, without errors: a name x whose type is a signature is noted to stand for a path p only if x is the very module p at run time; and if nothing is noted, x is none of the three named modules. Each module has its own `id` value by which this is seen.
**Inputs.** Tuples nested once, labels left out, added or reordered, bound by `let`, `case` or an item; quick 3, full 300 (at least 30 with a name to check).
**Exceptions.** Bindings with errors; names that are no modules.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.

### A type of a module from a tuple is never taken for another (test/statics/Test_Statics_ModuleNames.re:449)
**Step.** New in 4.
**Statement.** For every such binding and each name x of it: a program that gives 1 or "hi" the type x.T and then uses it as a number or as a string either has an error or evaluates to a literal.
**Inputs.** As above, four programs for each name; quick 2, full 100 (at least 30 without error).
**Exceptions.** Programs with an error pass.
**For us.** Readable now: yes | claims more than it checks: no, it is soundness for this shape | weak or wrong: a checker that refuses too much passes, but for the minimum of 30.

### A module checked at a signature and at a name for it is the same (test/statics/Test_ModuleDesign.re:2590)
**Step.** Older; in 1 widened: also at a use of the module and at two paths of the signature, and a right module must have no error; in 4 and 6 only set-up and counts.
**Statement.** For every signature S and module m (right or faulty): the program gives the same value and the same errors, by term and kind, whether S is written out, is `S`, an alias of S, `P.S` or `P.Q.R`. If m has no fault, there is no error.
**Inputs.** 1 to 4 members (values, types, modules, nested once), six kinds of fault, the module's items in another order, bound by `module`, `let` or a parameter, nested or not; quick 2, full 1000.
**Exceptions.** Types defined by themselves are thrown away; messages are not compared, only their kinds.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.

### Each fault of a module is one error, at the member, in any order (test/statics/Test_ModuleDesign.re:3114)
**Step.** Older; changed in 1 (unknown types, types declared twice set aside) and in 2 (extra members are no error any more, faults that are only possible); in 5 and 6 only set-up.
**Statement.** For every signature and faulty module: the errors at terms are exactly one `ExpectationMismatch` at each value or module of the wrong type and one `ModuleMissingMembers` at each module that lacks members; items may stand in any order.
**Inputs.** As above; quick 20, full 1000.
**Exceptions.** All errors on types; `ModuleTypeMemberNotFound`; types declared twice or by themselves. Where the module defines a type as String against the signature, the errors that follow may all be there or all be missing. Members without a type in the signature, extra ones and those with an unknown type give none.
**For us.** Readable now: no: the model `errors_of_faults` is 100 lines long and is the property | claims more than it checks: **yes**: a type member of the wrong type or kind is a fault that the generator draws, but its error is on a type and is dropped, so nothing asks that it is there | weak or wrong: would not notice that a wrong type member is no longer reported; the comment says that these types "are not compared yet", which is no longer so (`ModuleTypeMemberMismatch`).

### A module in a recursive function has the type and errors it has alone (test/statics/Test_ModuleDesign.re:3159)
**Step.** Older; in 1 and 6 only the set-up.
**Statement.** For every such program p: in `let k = fun n : Int -> if n < 1 then p else k(n - 1) in k(1)` the type and the errors at terms are those of p alone.
**Inputs.** As above; quick 7, full 1000.
**Exceptions.** Errors on types and `ModuleTypeMemberNotFound` are not compared.
**For us.** Readable now: yes | claims more than it checks: slightly, "errors" are only those at terms | weak or wrong: an error on a type that is lost or doubled is not noticed; there is no reason given for leaving it out here.

### A `module` line is read as the `let` line of its name and type (test/statics/Test_ModuleDesign.re:2853)
**Step.** Older; widened with the generator in 1, fewer quick cases in 6.
**Statement.** For every signature and module: writing `module x` for `let x` in the items changes neither the value nor the errors, by term and kind.
**Inputs.** As above; quick 8, full 1000.
**Exceptions.** Before comparing, both texts are changed: `module ` to `let `, X and Y to small letters, `poly a -> a -> a` to `a -> a`.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.

### A module by a second name is the same module (test/statics/Test_ModuleDesign.re:2813)
### Replacing a module alias preserves the type and value (test/statics/Test_HiddenTypesDesign.re:1019)
### A second name inside a call preserves the type and result (test/statics/Test_ModuleCallsDesign.re:1191)
**Step.** The first in 4, in 6 with names that leave their scope together or pass through a module; the others in 6.
**Statement.** For every module A, B = A (and C = B): a value of the module by one name, used at a type by another, gives the same as with one name for both. First law: all nine pairs of three names, visible types, same value and same kinds of error; and the error at a value of A or of B, once B's name is hidden, is the same. Second: the type of A hidden, same type and value. Third: the module as argument of a call with a hidden result, `f(A)` and `f(B)`, type Int and the value that the model says.
**Inputs.** First: right modules of the generator above, five places of use; quick 1, full 1000. Second: a hidden type, Int or Bool, in a list or not; quick 2, full 100. Third: makers that are functions, `let` or `module` headers, polymorphic or not, a narrowed argument; quick 1, full 40.
**Exceptions.** First: modules whose types are declared twice or by themselves.
**For us.** Readable now: the last two yes, the first has two laws in one | claims more than it checks: no | weak or wrong: no. They double each other in idea, not in programs; the second could go into the first if its generator drew hidden types.

## 8. Modules as they run

### A module's members are what a model says, at each step (test/evaluator/Test_Evaluator_ModuleLaws.re:1791)
**Step.** New in 1; in 6 only the sizes moved from the run mode into the generator.
**Statement.** For every drawn program `outer in module Q = { items } in (the value members of Q)`: it has no static error, it evaluates to the tuple that a small model of scoping predicts, it steps to the same tuple, and no term on the way has a static error.
**Inputs.** Lets, pairs, functions `fun () -> e`, types, nested modules, over four value names and three type names that shadow each other and a builtin; up to 2 items (quick, 1 case) or 5 (full, 100).
**Exceptions.** The one intended error, a free `x`, is ignored wherever it occurs; more than 500 steps fail.
**For us.** Readable now: yes, but the model (`leaves_in`, `types_in`) must be read with it | claims more than it checks: slightly: "at each step" is only "no new error at each step"; the values are compared at the end | weak or wrong: no.

### A module's value reads back as it is printed (test/evaluator/Test_Evaluator_ModuleLaws.re:1799)
**Step.** New in 1; sizes only in 6.
**Statement.** For every drawn module: the text printed of its value, put in the module's place, has no error and gives the same value members.
**Inputs.** As the law above, with the free variable set to 5; quick 2, full 100.
**Exceptions.** Values whose print contains `let (`, that is, with a renamed member, are thrown away.
**For us.** Readable now: yes | claims more than it checks: yes: only the value members are compared, not the type members, and renamed members, the hard case, are left out | weak or wrong: would not notice a type member printed wrongly unless a value in it then has an error.

### A module cast through ? goes through where it fits (test/evaluator/Test_Evaluator_ModuleLaws.re:1807)
**Step.** New in 1.
**Statement.** For every module m and signature S: `(m : ?) : S` gives the module of S's members if each value member of S is in m (after m's hole item, if it has one) and each type member of S is the same type in m; otherwise the cast stays, as written. Each `.x` of it does the same, and evaluating and stepping agree. A member of another type fits; its own cast then fails inside.
**Inputs.** Up to 3 value members and 2 type members, a hole item at any place, a signature of some of them in another order; Int and Bool only; quick 5, full 200.
**Exceptions.** Static errors are not looked at. The comparison with labeled tuples is made only without types and hole, and only if the members are the same or the cast does not fit.
**For us.** Readable now: no, the condition stands in the middle of a 90-line check; it should be a definition `fits` | claims more than it checks: no | weak or wrong: no.

### What a program gives around a hole item, it gives with any item there (test/evaluator/Test_Evaluator_ModuleLaws.re:1815)
**Step.** New in 1; in 5 and 6 only the generator was split.
**Statement.** For every program P[?] with a hole item in a module: if P[?] has no error and its result waits for nothing, then for each of 8 items i, if P[i] has no error, P[i] gives the same result. Each evaluates as it steps.
**Inputs.** Up to 2 literal items before and after the hole, 23 ways through `?` and 5 without, 9 questions to the module; quick 5, full 300 (at least 100 comparisons).
**Exceptions.** Results that contain `?`, `:` or `.` count as waiting; P[i] with an error is skipped; without a way through `?`, only items with a new name are tried.
**For us.** Readable now: yes | claims more than it checks: "any item" is 8 fixed ones | weak or wrong: "waits" is decided by characters of the print, so a result with a needless leftover cast is skipped, not reported.

### A program gives around a hole that an item binds what it gives around a hole item, or waits (test/evaluator/Test_Evaluator_ModuleLaws.re:1878)
**Step.** New in 1; in 5 the quick run got smaller programs and draws without a comparison no longer count.
**Statement.** For every P[?] as above: `type (?) = Int` in the hole's place gives exactly what `?` gives. `let ? = 20`, `let (?, _) = …` and `module ? = …` have errors just when `?` has, and give the same if they give a finished result. `type ?(a) = Int`, which is itself marked, gives the same if P[?] has no error.
**Inputs.** The generator above; quick 1 (short programs), full 100 (at least 100 comparisons).
**Exceptions.** For the three `let`/`module` items a result that waits is accepted whatever it is.
**For us.** Readable now: no, three laws in one, told apart by a tag | claims more than it checks: no, "or waits" says it | weak or wrong: a `let ? = …` that always waited would pass.

### A module without a hole gives through ? what it gives directly (test/evaluator/Test_Evaluator_ModuleLaws.re:1870)
**Step.** New in 1.
**Statement.** For every module m without a hole item, question q and way w through `?`: if `let m = … in q` has no error, then q asked after w has no error and gives the same result.
**Inputs.** The generator above with the hole taken out; quick 5, full 300 (at least 40 comparisons).
**Exceptions.** Questions that are wrong when asked directly are skipped.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no; only 40 comparisons in 300 cases are asked for.

### A module that gets stuck evaluates as it steps (test/evaluator/Test_Evaluator_ModuleLaws.re:1823)
**Step.** New in 1.
**Statement.** For every program with a module of holes, literal patterns that wait, proofs and nested modules: if it has no static error, evaluation and stepping print the same result.
**Inputs.** 1 to 5 items with names `x`, `y` that are also bound outside, in 7 surroundings; quick 5, full 300 (at least 100 comparisons).
**Exceptions.** Programs with a static error are skipped.
**For us.** Readable now: yes | claims more than it checks: yes: nothing asks that the module got stuck, and the count includes programs that finish | weak or wrong: a fault that both evaluators share is not noticed.

### Members that a signature leaves out change nothing, and are an error where it is not written (test/evaluator/Test_Evaluator_ModuleLaws.re:1856)
**Step.** New in 2.
**Statement.** Let `wide` be a module with members that S does not list and `exact` the one with only those listed. Where wide is written out, or S is written at it, the program gives what it gives with `exact`. Where wide only flows to S without S being written there, there is an error.
**Inputs.** Modules of 1 to 5 items, nested once, members used by each other; S written out or by a name; 10 + 10 places where it goes, 6 where it does not; quick 1, full 150 (at least 300 comparisons).
**Exceptions.** In results, a module's types are moved before its values, and a cast on a hole is removed.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: the last part accepts any error anywhere, not only the one about the left-out members.

## 9. Hidden types, private members, calls in paths

### Changing a private representation preserves outside errors (test/statics/Test_HiddenTypesDesign.re:955)
**Step.** New in 6.
**Statement.** For every module with a hidden type T, once defined as Int and once as Bool: a client that misuses a value of T (`+ 1`), or one that mixes two sealings of it, has errors, and the same ones, word for word, with either.
**Inputs.** Module by up to two names, T perhaps in a list, an extra type `U = [T]`; quick 1, full 100.
**Exceptions.** none.
**For us.** Readable now: yes | claims more than it checks: two wrong clients only, not "outside errors" at large | weak or wrong: that right clients stay right is nowhere asked with Bool: the option `~other` is used only here.

### Showing a hidden definition preserves the result (test/statics/Test_HiddenTypesDesign.re:1013)
### Exposing the representation preserves an accepted call (test/statics/Test_ModuleCallsDesign.re:1260)
**Step.** New in 6.
**Statement.** For every accepted program with `type T` hidden in a signature: with `type T = …` there instead it is accepted and gives the same value; in the second law, where the module is the result of a call, also the type Int.
**Inputs.** The generators of the two laws on second names above; quick 2 and 1, full 100 and 40.
**Exceptions.** none.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no. The half `gives(hidden, Alias)` of the second repeats the law on second names in a call.

### Every use of a module without holes has a known type (test/statics/Test_HiddenTypesDesign.re:978)
**Step.** New in 6.
**Statement.** For every such program: there is no error, and no variable, constructor or projection has a type with `?` in it. And: a value of a module that a second one of the same name hides gives exactly one error, "I is not in scope outside".
**Inputs.** As above; quick 2, full 100.
**Exceptions.** Expressions of other forms are not looked at.
**For us.** Readable now: no, two unrelated laws under one name | claims more than it checks: no | weak or wrong: no; the second half should be a law of its own.

### A hidden type requires the declared number of parameters (test/statics/Test_HiddenTypesDesign.re:1072)
### A hidden member is checked in either declaration order (test/statics/Test_HiddenTypesDesign.re:1077)
**Step.** New in 6.
**Statement.** For every module `{ type T(…) = Int }` with n parameters at a signature that declares m ≠ n: exactly one error. For `type T = Int; let x = true` and `type T = Bool; let x = 1`, in either order, at `{ type T; let x : T }`: exactly one error.
**Inputs.** Drawn, but there are only 12 different programs for the first and 4 for the second; quick 6, full 100.
**Exceptions.** none.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: **weak**: any one error will do, so the wrong one passes; and random draws from 4 programs should be a table of cases that names the expected error.

### Different argument modules give distinct hidden types (test/statics/Test_ModuleCallsDesign.re:1196)
**Step.** New in 6.
**Statement.** For every maker f and modules A, D of one signature and equal value: `s = f(A)`, `t = f(D)` have different types: `s.read(t.v)` has exactly the error "Expecting type s.T but got inconsistent type t.T". With A twice it runs.
**Inputs.** As for second names in a call; quick 1, full 40.
**Exceptions.** none.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.

### Every accepted call path has the type recorded by statics (test/statics/Test_ModuleCallsDesign.re:1208)
**Step.** New in 6.
**Statement.** For every program with calls of makers, without error: each path in it that is a value call, in an expression or in a type, has by `Typ.value_path_type` the type that statics recorded there, up to aliases; and there is such a path in an expression.
**Inputs.** As above; quick 4, full 40.
**Exceptions.** Terms with a mark and terms that are no path.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.

### removing readonly preserves the client value (test/statics/Test_PrivateTypesDesign.re:919)
### making private lets public preserves the client value and type (test/statics/Test_PrivateTypesDesign.re:921)
**Step.** New in 6.
**Statement.** For every accepted client of a module with a readonly sum T and a private helper: with the word `readonly` (or `private`) taken out it is accepted and gives the same value; for `private` also the same type.
**Inputs.** T with or without a parameter, sealed or inferred, module or maker, by an alias or not, read by `case` or `let`; quick 2, full 80.
**Exceptions.** none; every client drawn must be accepted.
**For us.** Readable now: yes, they are erasure laws | claims more than it checks: no | weak or wrong: no.

### a visible pair can name its readonly sibling (test/statics/Test_PrivateTypesDesign.re:784)
### a second member preserves constructor coverage (test/statics/Test_PrivateTypesDesign.re:810)
**Step.** New in 6.
**Statement.** For every module with a readonly sum T: a member of type `P`, where `type P = (T, Int)` stands beside T, gives a client the same value as a member of type `(T, Int)`.
**Inputs.** Constructor name, digit and alias or not: 60 programs in all; the first with a signature and a `let`, the second without one and a `case`; quick 1, full 40.
**Exceptions.** none.
**For us.** Readable now: yes | claims more than it checks: "coverage" is only seen because the client must be accepted | weak or wrong: no. One law twice; one could go.

### constructor parameters require the same coverage (test/statics/Test_PrivateTypesDesign.re:832)
**Step.** New in 6.
**Statement.** A function with the parameter pattern `Empty`, for a sum `Empty + C(Int)`, has exactly one error, "not exhaustive", whether the sum is readonly or visible.
**Inputs.** As above; quick 1, full 40.
**Exceptions.** none.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: one program with other names; a case table would do.

### an integer payload permits equality on a value / its module / a containing module (test/statics/Test_PrivateTypesDesign.re:875, 3 laws)
### functions in a payload preclude equality on a value / its module / a containing module (test/statics/Test_PrivateTypesDesign.re:880, 3 laws)
**Step.** New in 6.
**Statement.** For a sum T with payload Int, readonly or visible, `x == x` is accepted in both cases and gives the same; with payload `Int -> Int` both have exactly one error, "has no equality". Likewise for the module and for a module around it.
**Inputs.** As above; quick 1, full 40 each.
**Exceptions.** none.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: **weak**: nobody asks that `x == x` is true; both false would pass.

### an inferred interface omits both modules' helpers (test/statics/Test_PrivateTypesDesign.re:887)
**Step.** New in 6.
**Statement.** `A == B`, for two modules that differ only in a private member, gives the same as when both are sealed with `{ let x : Int }`.
**Inputs.** Digit, alias; quick 1, full 40.
**Exceptions.** none.
**For us.** Readable now: yes | claims more than it checks: yes: "omits" would mean that the answer is true, and it is only compared | weak or wrong: **weak**: an equality that is always false passes.

## 10. Incremental work and the editor

## 11. Laws that the steps only touch

