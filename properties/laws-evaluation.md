# The laws of evaluation, as the code has them

- **79 laws** in 16 files, read at 4c98986b4b. A law that has a quick and a slow run is counted once. **31 can be read in a minute, 48 cannot.**
- They make 52 entries here: 8 laws are one statement on 8 kinds of programs, 9 are another, 4 a third, and nine pairs stand together.
- The three worst:
  1. **"Preservation of types"** (Test_Evaluator_Properties.re:711) never runs, and is known not to hold.
  2. **"Map annotation to something and back"** (Test_Grammar.re:3) does not go back: it never compares with the term it began with. A map that loses a part of the term passes (tried).
  3. **The laws of casts on lists** (Test_Evaluator_ListTypes.re:1049-1122): of the 11 names only one (:1056) says what holds, and the comment above them says of all what is so for three.
- "Seen" gives counts of the slow run with seed 42, from counters that I put in and took out again. "Tried" means that I planted the mistake and ran the law.

What holds for all of them:

- A law made with `QuickAndSlow.law` (QuickAndSlow.re:43) runs on a few cases in the quick tests and on many in the full ones. **Only the full run checks that enough cases reached what the law is about.** The number "tried" that it prints includes the cases that were dropped.
- "The same" for two results mostly means: up to the names of bound variables and type variables, parentheses, projectors, names of functions, the type that a list carries, and which kind of hole it is (`Equality.semantic`). Where a law says it differently, it is under Exceptions.
- No law of Test_LabelSoundness, Test_LabeledLiteral, Test_Evaluator_ListTypes or Test_Evaluator_Casts limits the evaluation, but for the two on programs without labels. A program that does not end stops the test run instead of failing the law.

Contents: 1 Numbers · 2 Terms · 3 The random programs · 4 Evaluator and stepper · 5 `let` and ascription · 6 Casts · 7 Labels of tuples · 8 `case` · 9 Partial application · 10 Evaluating again after an edit · 11 Probes and copies

---

## 1 Numbers

### Any finite float prints as a decimal that reads back as it (Test_Atom.re:93)
**Statement.** For every finite float: its text has a decimal point and no `e`, and read as a number it is the same float, with 0.0 and -0.0 told apart.
**Inputs.** 1000 floats: half any 64 bits, half short decimals between 1e-35 and 1e36.
**Exceptions.** NaN and the infinities are set aside.
**For us.** readable: yes | claims more: no | weak: no. It is tested with OCaml's reader of numbers, not Hazel's.

### No finite float prints more digits than it needs (Test_Atom.re:109)
**Statement.** For every finite float: rounded to one significant digit fewer than its text has, it would be another float.
**Inputs.** As above.
**Exceptions.** NaN and the infinities. A float whose text has one significant digit passes. Zeros at both ends of the text are not counted as digits.
**For us.** readable: yes | claims more: slightly: `0.1000` has more digits than it needs, and passes (Test_Atom.re:39) | weak: no. Three zeros put at the end of every float pass this law and the one above (tried), but the test "The least float prints one significant digit" (Test_Atom.re:119) fails.

### string_of_float is a finite float's text in a result, and float_of_string reads it back (Test_Builtins_Float.re:463)
**Statement.** For every float: the builtin `string_of_float` gives the text that a result shows, and the builtin `float_of_string` makes the same float of it.
**Inputs.** 1000 times any 64 bits.
**Exceptions.** For the infinities the text is not compared with the one that a result shows. NaN has to come back as some NaN.
**For us.** readable: yes | claims more: no, it checks more than its name | weak: no. Its second half is the reading back of the first law, through Hazel's builtins. Neither can go: here nothing is asked of the form of the text.

### Floats are equal exactly when they print alike (Test_Atom.re:130)
**Statement.** For any two of the floats below: Hazel takes them for equal exactly if their texts are the same.
**Inputs.** 1000 times nine pairs: a random float with itself, its two neighbours and its negative; 0.0 and -0.0; three pairs that are nearly equal; and a sum, with itself read back and with the same sum made in decimals.
**Exceptions.** Pairs with an infinity.
**For us.** readable: yes | claims more: no | weak: no.

### Checking a term again changes no literal and no operator (Test_Evaluator_Properties.re:822; the same "in deeper programs", :830)
### Checking a term again after each step changes no literal and no operator (Test_Evaluator_Properties.re:839)
**Statement.** For every program: elaborating its elaboration again leaves the literals and the operators in it as they are, in the same order, each of the same kind of number. So it is after the first step (first law), and after each of the first twelve (second law).
**Inputs.** Random expressions of all forms, in which every variable is replaced by one `n` and the type Int by Float. `n` is 1 in the first law, and `1.5 : ?` in the second. 40 small and 500 larger ones; 500 for the second.
**Exceptions.** Always the first step that is offered. Literals in types and inside derivation terms are not looked at. A program that takes no step is checked once.
**For us.** readable: no, the program that is run is not the one drawn, and the property is inside its construction | claims more: no | weak: no. The second does what the first does, with another `n` and more steps: one law with `n` drawn would do, and the first could go.

---

## 2 Terms

### Map annotation to something and back (Test_Grammar.re:3)
**Statement.** For every expression: replacing each annotation in it by itself gives the same expression, annotations included.
**Inputs.** 100 random expressions of all forms that the Menhir parser knows, each after its annotations were replaced by new ids.
**Exceptions.** none.
**For us.** readable: yes | **claims more: yes.** By the name the way to other annotations and back is checked. That first way (line 10) is only used to make the input, and nothing is compared with the expression as it was | **weak: yes.** A case of `map_exp_annotation` that forgets a wrapper around a part, or one of two parts. Tried: `e1; e2` mapped to `e2`. All of the suite "Grammar" passes, as the part is already gone when the comparison begins. A second part that is a copy of the first is noticed (tried, for `hint`).

### Remembering comparisons does not change an answer (Test_Evaluator_Incremental.re:2504)
**Statement.** For every program and each of up to 13 versions of it: the comparison of terms that remembers its earlier answers says the same as the one that does not, for the two programs and for every two expressions or types in them with one id, both ways round.
**Inputs.** 200 or 2000 small expressions ascribed with a random type. The versions: a copy; one expression replaced by a hole, or put in parentheses; a plus put before a sum; and, for each of nine sorts of term, one term spelled in another way.
**Exceptions.** Patterns, rules and definitions are only compared as parts of expressions.
**For us.** readable: no, 60 lines make the versions, and the comparison is in the last ten | claims more: no | weak: no.

### nth_exp finds the term exp_idx counted to (Test_ProofHacks.re:39)
**Statement.** For every expression and every part of it: among the parts that are equal to this one but for ascriptions, count to it; then the part found at that number is this one.
**Inputs.** 1000 random expressions, mostly ill typed.
**Exceptions.** none.
**For us.** readable: yes | claims more: no | weak: in one point. The stepper keeps the number to find the place again in an expression made anew (EvaluatorStep.re:495). The law counts and looks up in one and the same expression. A count that depends on ids would pass, and be wrong in a copy with new ones (not tried).

---

## 3 The random programs

### Random programs are well typed and end (Test_Programs.re:10)
**Statement.** Every program that the generator `Programs` draws has no static error, and evaluation ends within 100,000 units of work.
**Inputs.** 2 or 500 programs, with names that hide each other.
**Exceptions.** Not drawn: types taken out of a module, members with the name of their value's only label, and parts that never get a value (holes, failing casts). A unit is a turn of the evaluator, of which a step takes a hundred or so.
**For us.** readable: yes | claims more: no, the comment names what is left out | weak: no. But the laws of section 10 draw all three of the forms left out, and nobody checks the promise for them. Seen: 489 of 500 took more than 20 steps.

---

## 4 Evaluator and stepper

### Evaluator does not crash (Test_Evaluator_Properties.re:9)
**Statement.** For every expression, well typed or not: evaluation comes to a result or to its limit, and raises no exception.
**Inputs.** 10,000 random expressions of size 50.
**Exceptions.** If elaboration raises, whatever it is, the case passes. Two exceptions of the evaluator pass, "type application in dynamics" and "Type meet of ap" (lines 32-37). The limit is 10,000 units of work.
**For us.** readable: yes | claims more: no | weak: no. A crash of elaboration, which it lets pass, makes "Pattern equivalence" (section 5) and "any expressions" below fail. Seen: 9,922 ended, 78 came to the limit, and no exception was let pass. **The two messages are nowhere in src/ any more, so this exception can go**, here and in line 919.

### Preservation of types (Test_Evaluator_Properties.re:711)
**Statement.** For every expression that takes a step: its type after the first step says at least as much as before.
**Inputs.** 10,000 random expressions of size 10, if it ran.
**Exceptions.** It passes if the expression takes no step, at a stack overflow, and at the error `List.fold_left2` (#1673).
**For us.** readable: yes | claims more: **it never runs.** The test skips itself before it (line 1406); the name of the test says "disabled" | wrong: yes, by the comment there it does not hold. It is no protection until somebody says for which programs it should hold.

### Evaluator and stepper are consistent (Test_Evaluator_Properties.re:332 "programs that run", :339 "any expressions")
**Statement.** For every program: taking the first step that is offered until there is none ends in the result that the evaluator gives; and if one of the two does not end, neither does the other. For the programs that run: also, no application of a type function is left in the result.
**Inputs.** 1 or 600 random programs that are well typed; 30 or 10,000 random expressions, mostly ill typed.
**Exceptions.** Programs for which the evaluator needs more than 300 steps are not compared. Casts that are left in either result are run before the comparison. Not drawn: a member with the name of its value's only label (pinned as known faults, line 350). Only the results are compared, not the reports of tests.
**For us.** readable: no. The property is in three functions with five limits, of units, steps and size (`evaluated_and_stepped`, line 88) | claims more: no | weak: no. Seen: 553 of 600 and 9,996 of 10,000 compared.

### Whichever offered step is taken, the result is the evaluator's (Test_Evaluator_Properties.re:340 "programs that run", :347 "any expressions")
**Statement.** For every program: taking steps at random among those that are offered, until there is none, ends in the evaluator's result, apart from the parts that are not run.
**Inputs.** As above, with a random number for the choice of steps.
**Exceptions.** Not compared: the bodies of functions, type functions and fixpoints, the branches of an undecided `if` or `case`, the body of a `let` that is stuck, and the right side of an undecided `&&` or `||`. If the stepper does not end the case passes.
**For us.** readable: no, for the same reason, and what is left out of the comparison is a function of 50 lines | claims more: no, the comment says it | weak: yes, in one point. A definition unfolded early into the body of a function where another variable has a name of its own, and is captured: if the function is the result, its body is not looked at here, and the law above unfolds nothing early (not tried). Seen: among "any expressions" only 348 of 10,000 cases ever took a step other than the first.

### No step of a well-typed program is marked (Test_Stepper_TypeNames.re:418)
**Statement.** For every program: it has no static error, and neither has any of the terms that the stepper goes through, taking the first step that is offered each time.
**Inputs.** 4 or 200 programs with polymorphic functions over a list type of their own, in which every type variable and alias is called `a` or `b`.
**Exceptions.** More than 1000 steps is a failure.
**For us.** readable: yes, but for the generator (350 lines) | claims more: no | weak: in one point. The message "no value after … steps" suggests that a value is asked for. It is not: a stepper that offers nothing in the middle of a program passes (tried, with one that never offers any). "Evaluator and stepper are consistent" finds that, for other programs.

---

## 5 `let` and ascription

### Pattern equivalence (Test_Evaluator_Properties.re:493)
**Statement.** For every expression e and type T: `e : T` and `let x : T = e in x` give the same value, ascriptions left out, or both do not end. The `let` needs at most 100 units of work more.
**Inputs.** 1000 pairs of a random expression, mostly ill typed, and a random type.
**Exceptions.** Types in which `let` puts a quantifier are set aside. x is a name that e does not have. Every cast left in the results is ignored. The limit is 10,000 units.
**For us.** readable: no, the two forms are 100 lines away, under three limits, and the name does not say what is equivalent to what | claims more: no | weak: no. That one form shows a failed cast and the other none is not noticed; the comment says that they differ in casts. Seen: 812 compared, 7 of them with other casts. Tried: a binder that forgets its cast is found.

### A branch cast to a type alias gives the branch's value (Test_Evaluator_Properties.re:660)
**Statement.** For every value v of a type T, where T may be written with aliases, also one from a module: `if true then unknown else known`, with `unknown : ? = v` and `known : T`, gives v.
**Inputs.** 10 or 300 values with their types.
**Exceptions.** Values with a cast in them would be left out. The types that constructors carry are not compared.
**For us.** readable: no, the program is made of five strings from the generator | claims more: no | weak: no. Seen: 300 of 300 compared, 230 with an alias.

---

## 6 Casts

### a value cast from type to type (Test_Evaluator_Casts.re:687)
**Statement.** For every value v and every row of types that it is sent through:
1. if v is of each of these types, and they all agree but for `?`, it comes out as v;
2. otherwise a cast shows that it failed, or what comes out is of the last type;
3. each constructor in what comes out carries at least what the types on its way say.
**Inputs.** 8 or 3000 programs with parameterized and recursive types, and one to three steps of ten kinds: an annotation, a way through `?`, two branches, a polymorphic function, a constructor made again, and others. What is of a type, and what types agree, is decided by a model of its own (Test_Statics_TypeEquality).
**Exceptions.** Programs with a static error, or where a quantifier is put in, are dropped. Two functions always count as the same. The first part is not asked with a hole for a label, nor where a type function of one type is cast to one of two.
**For us.** readable: the header is, the code is not (430 lines, one function decides all three) | claims more: no; the name says only what is done, not what holds | weak: no. Seen: the first part was asked of 1,474 of 3,000.

### a random list (Test_Evaluator_ListTypes.re:1122)
**Statement.** For every program without a static error that makes a list: every element of a list in its value, and every argument of a constructor, is as a cast to the type that is carried for it would leave it; no list is without a type; and the value's type says at least what the program's does.
**Inputs.** 25 or 2000 programs that build lists by literals, `::`, `@`, builtins, projection and `case`, with parts of their types hidden behind `?`.
**Exceptions.** Programs with a static error are dropped. If the result is a `::` or `@` that is stuck, only the first two parts are asked. Functions are not looked into.
**For us.** readable: no, neither the name nor the three helpers that decide say it in one place | claims more: no | weak: no. Seen: 550 of 2,550 programs dropped.

### a random list, step by step (Test_Evaluator_ListTypes.re:1115), random constructors, step by step (:1098)
**Statement.** For every program without a static error: the first of the three parts above holds in the program, after each of its first 60 steps, and in its value.
**Inputs.** 15 or 300 programs of the law above; 8 or 500 values of sum types sent through casts.
**Exceptions.** Programs with a static error are dropped, and nothing is asked between step 60 and the value.
**For us.** readable: no | claims more: no | weak: no. A cast is judged by the cast itself, so one that lets a wrong element through passes; "a random list" finds that by the type. Seen: 84 of 384 and 28 of 528 dropped.

### random steps (Test_Evaluator_ListTypes.re:1106)
**Statement.** For every value v and lists vs and us, made at any types, and every type T: `v :: vs` and `vs @ us`, told to be of type [T], give a list that carries just T, with elements that are as a cast to T leaves them.
**Inputs.** 25 or 2000 times three small programs and a type.
**Exceptions.** v is cast to T beforehand. That no element is lost, or is another, is not asked.
**For us.** readable: no; "random steps" sounds like the stepper, and there is none in it | claims more: no | weak: no. That elements are lost is found by the unit tests of `::` and `@`, not by this law.

### random casts in a row (Test_Evaluator_ListTypes.re:1049)
**Statement.** For every value sent through any number of casts: the casts that are left on it hold each type once, and no two neighbours agree. On a hole each type may be left twice.
**Inputs.** 25 or 2000 values or holes sent through up to eight casts to up to three types.
**Exceptions.** That two neighbours on a hole may agree (the second giving a list less) is let pass always, without a look at whether it is so (line 855).
**For us.** readable: no, the name does not say that it is about how many are left | claims more: no | weak: no. That a cast is dropped which should stay is found by the next law.

### casts in a row are the casts one by one (Test_Evaluator_ListTypes.re:1056)
**Statement.** For every value and row of types: casting it at once through the row, as ascriptions or by a function that is cast, gives what one `let` after the other gives.
**Inputs.** 30 or 2000 values with four to six casts, to two or three types by turns, some of which put the value into a tuple of one label.
**Exceptions.** Functions in the values are not compared, and all `?` are the same.
**For us.** readable: no, the two programs are put together from strings | claims more: no | weak: no.

### casts of random constructors (Test_Evaluator_ListTypes.re:1091)
**Statement.** For every value of a sum type and each of three such types: the evaluator's cast, which skips parts that need none, gives what casting every part gives.
**Inputs.** 12 or 2000 values, sent through up to four casts before.
**Exceptions.** The types that constructors and lists carry are not compared.
**For us.** readable: no, the name says nothing of a shortcut | claims more: no | weak: no.

### casts to a type variable (Test_Evaluator_ListTypes.re:1084)
**Statement.** For every value and two types with a variable in them: a type function that is cast from the one type to the other and applied to T gives what the casts give with T written for the variable.
**Inputs.** 40 or 2000 programs.
**Exceptions.** Functions are not compared, and all `?` are the same.
**For us.** readable: no, the two programs are strings with places to fill | claims more: no | weak: no.

### a value that may be lifted, in a constructor (Test_Evaluator_ListTypes.re:1070)
**Statement.** For every value and row of types, each a recursive tuple of one label, its unrolling, or a type that holds one: sent through sums that hold these types, inside a constructor, the value is in the end what it is if sent through them by itself.
**Inputs.** 25 or 1000 programs.
**Exceptions.** Compared as text, in which the one recursive type of these programs is put for its unrolling. The types that lists carry are not shown.
**For us.** readable: no, neither "lifted" nor the replacement in the text (line 826) explains itself | claims more: no | weak: no.

### a value beside one that may be lifted (Test_Evaluator_ListTypes.re:1077)
**Statement.** For every value of a sum type, sent through others: it makes no difference what a variant holds that the value is not of, a recursive tuple of one label or an Int.
**Inputs.** 25 or 1000 pairs of programs.
**Exceptions.** Compared as text. If a cast has failed around the whole, the types of the casts there are not compared.
**For us.** readable: no, the name does not say what is the same | claims more: no | weak: no.

### casts to recursive types whose argument grows (Test_Evaluator_ListTypes.re:1063)
**Statement.** For every value sent through casts to recursive types that grow each time they are unrolled: checking and evaluating the program ends.
**Inputs.** 25 or 1000 programs with a hole, a function or a constructor.
**Exceptions.** none. What comes out is not looked at.
**For us.** readable: no: the name does not say what holds, only the name of the function does (`comes_to_an_end`) | claims more: no | weak: no, but it has no limit. A fault shows as a test run that hangs, without the program that did it.

**On the comment above these eleven laws** (Test_Evaluator_ListTypes.re:1-7). **It claims more:** "Each has no static error. Every element in its value agrees with the type its list carries, and the value's type says no less than the program's." The first is made sure of in three laws ("a random list" and the two "step by step"), the last in one. The laws with two programs do not ask for errors. Seen: 69 of 1,000 pairs of "a value beside one that may be lifted" and 89 of 2,000 of "casts to a type variable" had some.

### A cast after another gives no value of another type (Test_LabelSoundness.re:2654)
**Statement.** For every program without errors that casts a value from type to type, some of them recursive: no part of its result is a number, a boolean or a tuple where its type says another of these.
**Inputs.** 3 or 400 programs: a value, two to four casts, and a part taken out.
**Exceptions.** A part that shows a cast, a hole, or anything else than these three forms, passes.
**For us.** readable: yes | claims more: no | weak: no. It asks less than 2 of "a value cast from type to type", of types which that law draws too (recursive, with one label). It could go if that generator had a tuple of one label around the value.

---

## 7 Labels of tuples

### Soundness: a value of its type, or a reason
**Statement.** For every program without any mark: its result is of its type, or shows why not. At type `?` the result has to be some finished value, or be stuck because a value of type `?` has not got what is asked of it.

"Shows why not" means: somewhere outside of functions there is a cast, a label that is a hole, or a `case` that waits.

| Law | Test_LabelSoundness.re | Inputs (slow run) |
|---|---|---|
| A program without marks gives a value of its type or shows why not | :2517 | 400 programs that bind, pass, extend, project and match a tuple |
| A value put where a labeled tuple is expected has its type or shows why not | :2525 | 400: a value under one label, in each way there is |
| And a value of its type, or a reason | :2578 | 120: a function in the place of a tuple of one label |
| A partial application of a builtin gives a value | :2596 | 60: `omit_labels` and `omit_all_labels` with `_` |
| A tuple taken apart gives a value, or stops at a pattern | :2604 | 400: by `let`, a function or a `case` |
| What a builtin on labels returns has its type or shows why not | :2621 | 400: `project_labels`, `select_labels`, `omit_labels`, `omit_all_labels`, `group_by_label` |
| A polymorphic function on tuples gives a value of its type, or a reason | :2671 | 160 |
| And a value of their type, or a reason | :2808 | 160: two branches that write their labels differently |

**Exceptions.** Programs with a mark are not looked at, "Redundant" included. In :2604, :2621 and :2671 a finished value that no pattern matches counts as a reason (stated at the head of the file, line 37). A constructor mapped over tuples without labels is an exception there too (line 40), and is not drawn.
**For us.** readable: no. The statement at the head of the file is, but what counts as a reason is in three functions of 40 lines each | claims more: ":2596 … gives a value": it may also be stuck with a reason; and the name of :2621 does not say that it may stop at a pattern, as that of :2604 does | weak: in one point. A reason anywhere excuses everything: with a cast left on one entry, a value of the wrong type in another is not noticed (by reading). Seen: in :2517 179 of 400 were without marks, 32 of these with a reason; in :2525 249, 49 of them with one.
**Doubling.** One statement eight times, on eight generators. One law that draws from all eight would do, with a count for each. The names "And …" cannot be read alone in a list of failures.

### Precision: the same with some types unknown
**Statement.** For every program without errors that gives a finished value: with `?` in the place of some of its types it has no errors either, and gives the same value or shows why not.

| Law | Test_LabelSoundness.re | Inputs (slow run) |
|---|---|---|
| A program gives the same with some of its types unknown | :2533 | 320 programs of the first kind above |
| And where such a type gave a tuple its labels, with these written | :2542 | 160: the type names the entries, or has them in another order |
| A value put where a labeled tuple is expected gives the same with types unknown | :2551 | 400 |
| A function put where a labeled tuple is expected gives the same with types unknown | :2569 | 200 |
| A partial application gives the same with the function's type unknown | :2586 | 120 |
| And gives the same with its type unknown | :2612 | 320: a tuple taken apart |
| And is the same with the tuple's type unknown | :2629 | 320: builtins on labels |
| And gives the same with types unknown | :2679 | 160: polymorphic functions |
| Branches that write their labels differently give the same with types unknown | :2799 | 160 |

**Exceptions.** Programs with errors or without a finished value are not looked at. If the types gave the tuple labels or another order, the second program has the tuple written so (stated at the head of the file, lines 44-52). A program whose last type the parser does not read is set aside. In :2586, :2612, :2629 and :2679 stopping at a pattern counts as a reason.
**For us.** readable: no. The types to hide are in braces in the text of the program, and the reasons are those of soundness | claims more: the names say "gives the same", and only the head of the file adds "or shows why not" | weak: in one point. A cast that fails though the value fits counts as a reason, here and in soundness. For tuples "A cast of a value of unknown type fails where …" below finds it. Few cases say something: 72 of 320 in :2533, and for :2679 only 3 of 160 are asked for.
**Doubling.** One statement nine times, as above.

### A tuple gives the same with its type unknown (Test_LabelSoundness.re:2769)
**Statement.** For every program that gives a finished value with a tuple in it written `(…) : ?`: it gives the same value without the `: ?`.
**Inputs.** 320 programs of the first kind above.
**Exceptions.** If the second program has errors, nothing is said.
**For us.** readable: yes | claims more: the name says the reverse of what is checked. It starts from the program with `?`; that the one with the type known gives something, and the one with `?` is stuck, passes | weak: no, precision covers that direction.

### A program gives the same whatever its label holes are filled with (Test_LabelSoundness.re:2780); Nor what those in a sum type are filled with, which its values may not show (:2789)
**Statement.** For every program that has holes for labels, and gives a finished value: with each hole filled by `a`, `b`, `c` or `_` it gives the same value, but for the label filled in.
**Inputs.** 240 programs of the first kind above, with one or two such holes; 400 that cast or compare sums with a hole in their type.
**Exceptions.** A filled program with errors is not looked at. If the holes of a sum are one, they are filled alike. Two known faults are let pass: a fixpoint whose pattern has a label, if the filled program shows any reason, and `==` on a sum's payload that is left undecided (`known_filling_fault`, line 639; both pinned as tests).
**For us.** readable: no, the holes are found in the text of the program, and so are the two known faults | claims more: no, the head of the file names both | weak: a program with a `fix` that gets stuck for a new reason passes, as the exception asks only for `fix (` in the text and any reason (by reading). Seen: 219 of 400 of the second say something; of the first only 8 of 240 are asked for.

### A program gives the same with its types parameterized (Test_LabelSoundness.re:2663)
**Statement.** For every program: with its tuple types written as uses of type functions, `F(Int)` for `(a=Int, b=Int)`, it has errors exactly if it had some before, and gives the same value, or none if it gave none.
**Inputs.** 320 programs of six of the kinds above.
**Exceptions.** Programs whose last type the parser does not read. If both give no finished value, how they are stuck is not compared.
**For us.** readable: yes, but for the 60 lines that rewrite the types as text | claims more: no | weak: no.

### A constructor gives the same where its type is expected and where a label is around it (Test_LabelSoundness.re:2560)
**Statement.** For every constructor, or application of one, with a `case` on it: the program where its type is expected, and the one where a tuple with that type under its only label is expected, both have errors or neither; they have the same type and, without errors, the same finished value, or both none.
**Inputs.** 8 or 800 pairs.
**Exceptions.** If both have errors only the types are compared.
**For us.** readable: yes | claims more: no | weak: no. The count "said something" is always full, as it includes the pairs with errors. Seen: 622 with one value, 178 with errors in both.

### A literal is refused exactly if its labels do not fit (Test_LabeledLiteral.re:395); So is a pattern (:399)
**Statement.** For every tuple literal of one to three entries where a tuple of one label is expected: it has just the errors that its labels call for, none if it is that one entry or has no names; and if it is not that entry, it runs as if the label were written around it. The second law says the same of a pattern for a function's parameter.
**Inputs.** 75 or 300 literals, in eight kinds of places.
**Exceptions.** If the literal is the entry expected, its result is not compared (line 181).
**For us.** readable: no, which errors are due is a function of 35 lines with the texts of the messages | claims more: no | weak: no. Results that the law leaves out are covered by "A value put where a labeled tuple is expected …".

### The same value with a name is accepted (Test_LabeledLiteral.re:444)
**Statement.** For every such literal: bound to a variable first, it has no errors in that place, whatever its labels, and gives the literal with the label around it.
**Inputs.** As above.
**Exceptions.** A literal that is the one entry expected.
**For us.** readable: yes | claims more: no | weak: no.

### A cast of a value of unknown type fails where a variable of its type has errors (Test_LabelSoundness.re:2816)
**Statement.** For every tuple v and type T: if `v : T` is an error with v's type known, then with v of type `?` a cast shows that it failed; if it is none, both give the same value.
**Inputs.** 600 finished tuples of one to three entries with a type near theirs, in four ways to cast.
**Exceptions.** If the names are those of the type in another order, the program with the type known has them in the type's order (stated at the head of the file, line 53).
**For us.** readable: no, the exception is hidden in the generator | claims more: no | weak: no.

### Its type leaves no label open that is known (Test_LabelSoundness.re:2638)
**Statement.** For every call of a builtin that takes labels out of a tuple: no entry of the call's type leaves open whether it has a label.
**Inputs.** 200 calls of `project_labels`, `select_labels` and `omit_all_labels`.
**Exceptions.** `omit_labels` is drawn, and nothing is said of it. Programs with errors.
**For us.** readable: yes, but the name does not say whose type | claims more: no | weak: no.

### A row that group_by_label leaves is what omit_labels leaves of it (Test_LabelSoundness.re:2646)
**Statement.** For every tuple with a label k, and use of it: if the row that `group_by_label` gives for k leads to a finished value, `omit_labels` for k in its place leads to the same.
**Inputs.** 200 programs with a single row.
**Exceptions.** If either has errors nothing is said.
**For us.** readable: yes | claims more: no | weak: no.

### A program without labels shows none (Test_LabelSoundness.re:2832); Nor does any program of the generator the properties share (:2840)
**Statement.** For every program that has no label in its text: no label, and no `_=` or `?=`, is in the text of its result, of its first 30 steps, or of what probes on all its parts show.
**Inputs.** 160 programs over tuples whose types become `?`; 120 random expressions.
**Exceptions.** Programs that do not end within 10,000 units. In the second also those with a module or a quoted label.
**For us.** readable: yes | claims more: no | weak: no. Seen: 80 of 120 of the second say something. The two differ only in the generator: one law could draw from both.

---

## 8 `case`

### An arm marked Redundant never runs (Test_LabelSoundness.re:2724); Nor does one for a list of tuples (:2739)
**Statement.** For every `case` on a tuple, or on a list of two: if an arm is marked Redundant, the program does not take it.
**Inputs.** 200 and 300: two or three random arms and `_`, and a value passed through `?`.
**Exceptions.** Programs with other errors.
**For us.** readable: yes | claims more: the count does. "Said something" includes programs in which no arm is marked. Seen: 76 of 115, and 93 of 119, had a marked arm | weak: no. Tried: if statics never marks an arm both pass, with their minimum of cases reached; the tests of the mark in Test_Coverage.re exclude that. The two differ only in the generator.

### A case takes the first rule with the labels of its value (Test_LabelSoundness.re:2754)
**Statement.** For every value with one or two labels, and every `case` with one to three rules and `_`: the first rule with just the value's labels is taken, or `_` if there is none; and no arm that is marked Redundant is taken.
**Inputs.** 200 values by themselves, in a list or in a tuple, of a type that is known or not.
**Exceptions.** If the program has errors the second part is not asked, and the case still counts.
**For us.** readable: yes | claims more: no | weak: no.

### A pattern that has errors on a variable does not match one of unknown type (Test_LabelSoundness.re:2824)
**Statement.** For every tuple and pattern: if the checker refuses the pattern for a variable of the tuple's type, then with the type `?` it does not match; if not, both give the same. In either case the match may also wait.
**Inputs.** 600 pairs.
**Exceptions.** Every match that waits passes. Patterns with an error of their own.
**For us.** readable: yes | claims more: no | weak: no. Tried: a matcher that always waits passes, but half of the laws of section 7 fail. Seen: 224 of 525 waited, 127 were refused by the checker.

---

## 9 Partial application

### In part and then to the rest is at once (Test_LabelSoundness.re:2688)
**Statement.** For every function of one to four arguments, some with labels: applied to some of them, with `_` for the others, and then to the rest, it is the same as applied to all at once. "The same" is that of "A constructor gives the same …" in section 7.
**Inputs.** 600 pairs. The function's type is known or `?`.
**Exceptions.** The generator leaves out labels that come twice, and those that would go elsewhere (the second is stated at the head of the file, line 66). If both have errors only the types are compared.
**For us.** readable: the check is, but which arguments are drawn is not (200 lines) | claims more: no | weak: no. Seen: 367 with one value, 180 without a value in both, 53 with errors in both.

### It is the same applied where it is written and by a name (Test_LabelSoundness.re:2696)
**Statement.** For every such partial application, and a rest with any labels in any order: applied where it is written, and by a variable for it, it is the same.
**Inputs.** 600 pairs of the same generator.
**Exceptions.** If both have errors only the types are compared.
**For us.** readable: yes; "It" is the partial application | claims more: no | weak: no. Seen: 304 with one value, 175 without, 121 with errors.

### And gives the same, or shows why not, where its type is unknown (Test_LabelSoundness.re:2704)
**Statement.** For every such partial application: through a variable of type `?` it gives the same value or shows why not.
**Inputs.** 600 pairs of the same generator.
**Exceptions.** If either has errors nothing is said. If the first gives no finished value, the second may give none for any reason.
**For us.** readable: yes | claims more: no | weak: no.

### And gives the same where its arguments are expected without labels (Test_LabelSoundness.re:2714)
**Statement.** For every such partial application: where a function of arguments without labels is expected, it gives the same finished value, or none if it gave none.
**Inputs.** Those of the same 600 whose rest has no labels.
**Exceptions.** If either has errors nothing is said.
**For us.** readable: yes | claims more: no | weak: no.

---

## 10 Evaluating again after an edit

### Incremental eval agrees with fresh eval after each of a few edits (Test_Evaluator_IncrTypes.re:442 "programs that run", :456 "with shadowing and stuck parts", :469 "with types of modules", :481 "any expressions")
**Statement.** For every program and one to four edits of it, one after the other: evaluating the edited program with what was kept from the run before gives what evaluating it from scratch gives: the same result, finished or not; the same reports of its tests, in the same order; and the same samples at its probes.
**Inputs.** 1 or 400 programs for each of the first three; 10 or 2000 random expressions, mostly ill typed. The edits (`ProgramEdits`) change types, labels, numbers and names, and add, delete or swap definitions. Probes are on all, some or no parts, and may change after the first run.
**Exceptions.**
- If the first program does not end within 100,000 units another is drawn; if an edited one ends neither way, the later edits are left out.
- For "any expressions" only: a program that statics raises an exception on is not compared.
- Two messages of the evaluator would be let pass, as in "Evaluator does not crash", and are gone from src/ too.
- In a sample, times and numbers of steps are not compared, nor ids that the program does not have.
- In a full run each program is also checked for the law of entries below, but not in "with types of modules" (known fault).

**For us.** readable: no. The names say it well, but the property is in five functions of three files (`check_incremental_runs`, `SameResults.difference`, `check_same_samples`, `value_comparison`, `testable_as_shown`) | claims more: no | weak: no. The full run asks only that 1 case in 400, or 2000, reused anything. Seen: 731 of 802, 727 of 800, 693 of 755 and 3,398 of 3,954 comparisons had a reuse, so the minimum could be far higher. `perf_incr --compare` and Test_Evaluator_IncrCorpus say the same of the slides.
**Doubling.** One statement on four kinds of programs, told apart by name. "Programs that run" draws a part of what "with types of modules" does, and could go once the known fault is repaired.

### An entry is of the program's expression (Test_Evaluator_ProgramEntries.re:35 "random programs", :48 "random expressions")
**Statement.** For every program, and every expression that is evaluated in it and has an entry in what statics tells the evaluator: the entry is of just this expression; it names at least the variables that the expression, or a probe in it, reads; and it has at least the probes inside the expression.
**Inputs.** 3 or 500 random programs, and 60 or 1000 random expressions, with a probe on every part.
**Exceptions.** Expressions without an entry. Those in patterns and types, which are not run. Types taken out of a module (known fault, pinned).
**For us.** readable: yes, by the comment at the head of ProgramEntries.re, which says just this; the 150 lines below it are not | claims more: no | weak: no. A form that statics makes no entry for is not noticed (tried, with none at all), as the law says; it would only cost time, and if nothing is reused the law above fails.

### append gives the tests that adding them one by one gives (Test_Evaluator_Incremental.re:285)
**Statement.** For any three lists of test reports: joining their maps, whichever two first, gives the tests in the order in which each was last run, each with its reports in their order. So does adding the reports one by one, and so does the map after it is written out and read.
**Inputs.** 50 or 500 times three lists, of eight tests.
**Exceptions.** Only the hint of a report is compared, not its status or its expression.
**For us.** readable: yes | claims more: no, the comment says that the hint stands for the report | weak: no.

---

## 11 Probes and copies

### only value probes choose the selected call (Test_Evaluator_ProbeFocus.re:428)
**Statement.** For every row of clicks, pins, switches of a probe's kind and typed spaces, after each of them:
1. a click on a type probe has not changed which call is selected;
2. a click on a value probe with samples has selected a call of it;
3. no step has moved the selection to a sample of another kind of probe;
4. without a value probe no call is selected;
5. the selected call shows at a value probe, if one has samples and no call is pinned.
**Inputs.** 40 or 400 rows of one to eight steps, on three fixed programs with random probes.
**Exceptions.** With probes that are put everywhere by themselves, 2 asks only for some call. The programs are evaluated once and never edited but for spaces.
**For us.** readable: yes, by the comment above it, which lists the five; the code is 150 lines | claims more: no | weak: no.

### a copy: same text, fresh ids, same probes, no completion (Test_Derivation.re:727)
**Statement.** For every text in an editor, with some probes, and perhaps a selection or a completion that is not accepted: its copy has the same text, without the completion; no piece of it has an id of the original; and it has the same probes on the same pieces, and no other.
**Inputs.** 300 rows of random tokens, most of them no program, as an expression or a derivation term.
**Exceptions.** Only probes that were put there by hand. Where the caret goes is not asked.
**For us.** readable: no, 60 lines of set-up are in one function with the four checks | claims more: no | weak: no.

---

## What would make the others readable

Names and structure only, one line for each group:

- **Checking a term again** (Properties:822, :830, :839): `with_one_number(body)`, then `same_kinds(term, checked_again(term))`, then `after_each_step(~at_most, …)`.
- **Remembering comparisons** (Incremental:2504): `versions_of(program, n)`; the law is `for every pair with one id: remembers(x, y) == lists(x, y)`.
- **Evaluator and stepper** (Properties:332, :339): `runs(program): Value(v) | Runs_on | Too_long`, with all limits in it; `same_outcome(by_steps, evaluated)`; name "Taking the first step each time gives the evaluator's result".
- **Whichever step** (Properties:340, :347): the same two, and `without_what_is_not_run(result)`; name with "apart from what is not run".
- **Pattern equivalence** (Properties:493): `ascribed(e, t)`, `bound(e, t)`, `same_value_or_both_run_on`; name "`e : T` and `let x : T = e in x` give the same value".
- **Cast to an alias** (Properties:660): `cast_in_a_branch(typed)`, `value_alone(typed)`, then `same_value`.
- **A value cast from type to type** (Casts:687): three functions for the three sentences of the header, `comes_out_as_it_went_in`, `fails_or_is_of_the_last_type`, `constructors_keep_their_types`, and `fits_every_type(p)`.
- **a random list** (ListTypes:1122): `elements_fit_their_lists(value)`, `says_no_less(value, program_type)`; name "The value of a list program is of the program's type".
- **Step by step** (ListTypes:1115, :1098): `elements_fit_their_lists` at `every_step(~at_most=60, program)`.
- **random steps** (ListTypes:1106): name "`::` and `@` give a list of the type they are told"; `gives_list_of(ty, e)`.
- **random casts in a row** (ListTypes:1049): name "However often a value is cast, each type is left on it once"; `each_type_once(row)`, `each_type_twice(row)` for holes.
- **casts in a row** (:1056), **to a type variable** (:1084), **lifted, in a constructor** (:1070), **beside** (:1077): a record of two programs with names in the place of a pair (`at_once`/`one_by_one`, `by_variable`/`written_out`, `in_constructor`/`alone`, `beside_tuple`/`beside_int`), and names that say what is the same.
- **casts of random constructors** (:1091): name "A cast that skips parts gives what casting each part gives"; `cast`, `cast_each_part`.
- **argument grows** (:1063): name "Casts to types that grow as they are unrolled come to an end"; `ends_within(limit, program)`.
- **The eight of soundness** (LabelSoundness:2517, :2525, :2578, :2596, :2604, :2621, :2671, :2808): `type reason = Failed_cast | Label_hole | Waiting_match | Lacks_what_is_asked | Stops_at_a_pattern`; `is_of_type_or_says(~reasons, program)`; one law with a list of generators.
- **The nine of precision** (:2533, :2542, :2551, :2569, :2586, :2612, :2629, :2679, :2799): a record `{ known, unknown }` in the place of braces in a text; `same_value_or_says(~reasons, …)`; one law with a list of generators.
- **Label holes** (:2780, :2789): `fills(program)`, `is_known_fault(program, filled)` with a name for each fault, `same_but_for_the_label`.
- **A cast of a value of unknown type** (:2816): `in_order_of(type, tuple)` in the check, not in the generator; `refused_by_checker`, `cast_failed`.
- **A literal, a pattern** (LabeledLiteral:395, :399): `is_the_entry_expected(literal)`, `errors_due(literal)`, `runs_as_if_labeled(literal)`.
- **Incremental** (IncrTypes:442, :456, :469, :481): one record `observed = { result, tests, samples }`, `from_scratch(program)`, `with_cache(before, program)`; the law is `same(from_scratch, with_cache)` after each edit.
- **A copy** (Derivation:727): `editor_with(tokens, probes, source)`, then `same_text`, `no_shared_ids`, `same_probes`.

## What I did not follow to its end

- The generators `Programs`, `ProgramEdits` and `AST.arb_exp`: I read `Programs` in full, of `ProgramEdits` the interface and some edits, and of the last only what it leaves out.
- `Test_Statics_TypeEquality`, the model for the law of casts: I read how types are unrolled and compared, not how they are drawn. `is_meet` I did not read to its end.
- `Test_Statics_ElabTypes.differing`, which "a random list" also uses to find casts that are missing in the elaboration: read only in part.
- The evaluator, statics and the parser, but for the places named here.
- Seeds other than 42. Where it says "by reading" or "not tried", no mistake was planted.
- No laws, and not counted: the coverage tests of the generators in Test_Grammar.re (a fixed seed), Test_Evaluator_IncrCorpus.re (random edits of the slides, by a loop of its own; it says what section 10 says), and Test_ObsTraceShadow.re, Test_LabeledFamilies.re and Test_StepProvenance.re (examples). The other files of evaluator/ have only examples.
