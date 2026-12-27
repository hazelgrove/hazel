# The laws of types and statics

**Counts.** 108 laws under 78 headings, from 23 files: 70 on random programs or types, 21 on one sample of each form, 12 on all cases of a small list, 5 on the shipped programs. A law that runs in the quick and in the full run counts once.
**Readable now.** 78 of 108. The other 30 are marked, each with what would make it readable.
**The three worst.** (1) Thirteen laws on consistency (part 4) are one law whose names say only which types are drawn. (2) "an elaboration has its type" (part 9) rests on 1,300 lines of a second type finder. (3) "hiding what quantification inserted gives back the program" (part 10) looks at each `let` alone, with steps that the test calls itself.
**Claim more than they check (6).** Test_TypForms.re:395, Test_Statics_Properties.re:453 with Test_Statics_TypeBinders.re:230, Test_ImplicitQuantificationLaws.re:1516 and :1547, Test_ModuleDesign.re:1538.
**Weak or wrong.** None wrong. No mistake was found that passes every test; thirteen were tried (end of the file). Two laws are switched off and never run: Test_Statics_Properties.re:210 and :289.
**Could go.** One of the two reference implementations of part 4, Test_Statics_Properties.re:4 (part 8), Test_Elaboration.re:1795 (part 9), and the two that are switched off.

## How to read this

Read at 4c98986b4b, from the code and not from names or comments. File names without a folder in the summary are under test/ or test/statics/; `:123` alone is a line of the file named before it.

- **Quick / full**: the number of cases in the quick and in the full test run. One number: the same in both, unless it says "full run only". The random numbers start from a fixed seed (42), so every run tries the same cases.
- **`?`**: a part of a program or type that is not known. **Alias**: a name for a type. **`poly`**: a type with type variables; **`typfun`**: a value of such a type. **Form**: a kind of syntax, such as list or function type. **Sum**: a type given by its constructors. **Elaboration**: the program with all types and casts filled in by the checker. **Cast**: a value given a type while the program runs. **Signature**: the type of a module.
- **Weak or wrong** names a mistake only if it would pass this law; "tried" means that the mistake was made in the code and the tests were run.
- Laws under one heading say the same.

## 1. Names of type variables

### equal variables hash alike (test/Test_TyVar.re:38)
### compare is 0 just for equal variables, and its sign turns with them (test/Test_TyVar.re:44)
### compare is transitive (test/Test_TyVar.re:77)
**Statement.** For all type variables x, y and z: if x and y are equal, they have the same hash; comparing them gives 0 exactly if they are equal; comparing them the other way round gives the opposite sign; and if x is not after y and y is not after z, then x is not after z.
**Inputs.** Two or three random variables from a small pool of names, some renamed, some tied to a place in the program; 2000 each, also in the quick run.
**Exceptions.** none.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.

### written_apart gives distinct variables distinct names, and a variable that shares its name with none that name (test/Test_TyVar.re:56)
**Statement.** For every list of type variables: written out together, different variables get different names, and a variable whose name no other one has keeps that name.
**Inputs.** Up to six random variables; 2000.
**Exceptions.** none.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.

### printed apart, every name refers to what it did, and one bound outside keeps its name (test/Test_Typ.re:1782)
**Statement.** For every type: after its names are changed for printing so that they do not clash, each name, read as text, still means the binder it meant before, and a name that nothing in the type binds stays as it was written.
**Inputs.** Types of functions, `poly` and `rec` whose binders often share a name; 5000, full run only.
**Exceptions.** No other form of type is generated.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.

### a name is tagged exactly where, read as written, it would mean another binding (test/Test_Typ.re:1859)
**Statement.** For every type shown where some type names are in scope: a name carries a tag if and only if, without the tag, a reader would take it for a different binding.
**Inputs.** As in the law before; 2000, full run only.
**Exceptions.** none.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.

### beside a copy of the type, names tagged alike under one written name are one binding (test/Test_Typ.re:1868)
**Statement.** For every type T, shown as `T -> T`: two tagged names that are written alike have the same tag if and only if they mean the same binding.
**Inputs.** As above, each type beside itself; 2000, full run only.
**Exceptions.** Names without a tag are not compared.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.

## 2. One law for every form of type

These laws take one sample of each of the about forty forms of type (test/Test_TypForms.re:39), not random types. They run in full in every quick run unless said otherwise.

### each form equals, meets and differs from itself not at all (test/Test_TypForms.re:314)
**Statement.** For every form of type: the sample is equal to itself, also through an alias for it, is consistent with itself, has a common type with itself, and shows no difference to itself.
**Inputs.** The samples.
**Exceptions.** none.
**For us.** Readable now: yes, but the name should be "each form is equal to itself, and consistent with itself" | claims more than it checks: no | weak or wrong: no.

### a form with one part changed is told apart (test/Test_TypForms.re:341)
**Statement.** For every form that has parts: the sample is not equal to the same type with one part changed, in either order, one of them seen through an alias.
**Inputs.** 33 hand-written pairs.
**Exceptions.** For a signature only its `let` lines count; for a projection and an extension only what they result in.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.

### substituting an absent variable changes nothing (test/Test_TypForms.re:371)
**Statement.** For every form of type: putting a type in for a variable that does not occur in it leaves it as it is.
**Inputs.** The samples; one variable, `zz`.
**Exceptions.** Three further substitutions are only asked not to crash.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.

### a synswitch is filled by any form (test/Test_TypForms.re:366)
**Statement.** For every form of type: where the checker expects nothing in particular, filling in the type gives that type.
**Inputs.** The samples.
**Exceptions.** none.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.

### binding names and resolving them leaves closed forms (test/Test_TypForms.re:383)
**Statement.** For every form of type: when each name that nothing binds is replaced by `?`, no free name is left, and looking up the names of the result changes nothing.
**Inputs.** The samples.
**Exceptions.** Two further operations are only asked not to crash.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.

### printing and copying keep the form (test/Test_TypForms.re:395)
**Statement.** For every form of type: giving it new ids, making its ids temporary and back, renaming it for printing, and saving and loading it each give an equal type.
**Inputs.** The samples.
**Exceptions.** The printed text itself is not compared with anything; printing must only not crash.
**For us.** Readable now: yes | claims more than it checks: yes, "printing" is only run: the text could be wrong and this law would pass | weak or wrong: no, the printed text has its own laws and examples.

### equal forms hash alike (test/Test_TypForms.re:410)
**Statement.** For every form of type: a copy with other ids has the same hash.
**Inputs.** The samples.
**Exceptions.** none.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no. That different types hash differently is part 3's census.

### a type that is its own head has nothing to unfold (test/Test_TypForms.re:420)
**Statement.** For every form of type that the code calls already reduced: reducing it and unrolling its recursion both give it back unchanged, and it is not recursive at its top.
**Inputs.** The samples.
**Exceptions.** Forms not called reduced are passed over; how many are left is not asked.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.

### reducing is stable on its own result (test/Test_TypForms.re:432)
**Statement.** For every form of type: reducing its top a second time changes nothing, and neither does normalizing it a second time.
**Inputs.** The samples.
**Exceptions.** Nine further operations are only asked not to crash.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.

### every form inside every type former (test/Test_TypForms.re:452)
### every form applies, and is applied, without expanding (test/Test_TypForms.re:1426)
**Statement.** For every form of type T and every way to build a larger type around it (list, function, tuple, record, sum, `rec`, `poly`, type function, application and so on): the larger type with T is equal to the one with an alias for T, and is not equal to the one with an unrelated type in the place of T.
**Inputs.** All samples in 15 surroundings, and in three applications.
**Exceptions.** For a projection, an extension and a type line of a signature only the first half is asked. A bare `_` as an argument is left out, as an alias of it does not defer.
**For us.** Readable now: no, the names say what is tried and not what must hold, and some ten calls that are only asked not to crash stand between | claims more than it checks: no | weak or wrong: no.
To make it readable: `equal_through_an_alias(former, T)`, `told_from_another(former, T)`, and the no-crash calls in a test of their own.

### every form has a class with a name (test/Test_TypForms.re:300)
**Statement.** For every form of type: the name that the editor shows for this kind of type is not empty.
**Inputs.** The samples.
**Exceptions.** none.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.

### matched shapes of every form (test/Test_TypForms.re:707)
**Statement.** For every form of type: asking whether it can serve as a function, a list, a `poly`, a tuple or a sum does not crash, and the tuple answer has as many types as entries.
**Inputs.** The samples.
**Exceptions.** The answers themselves are not looked at.
**For us.** Readable now: no, the name gives no property; "asking a type for its shape never crashes" would | claims more than it checks: no | weak or wrong: no, the answers are checked by the programs of the other suites.

### deferred slots make a type function (test/Test_TypForms.re:730)
**Statement.** For every form of type T: `F(T)` becomes a type function exactly if T has a `_` in it, and `F(T, _)` and `F(_, T, _)` always do.
**Inputs.** The samples.
**Exceptions.** What the type function is, is not looked at here.
**For us.** Readable now: no, the "exactly if" is a line in the middle of a list of calls | claims more than it checks: no | weak or wrong: no, test/statics/Test_Statics_DeferredTypAp.re has the results.
To make it readable: a law of its own, `is_type_function(F(T)) == has_deferral(T)`.

### a constructor takes one type argument per parameter, whatever is expected (inside "a constructor takes its type arguments from the expected type", test/Test_TypForms.re:632)
**Statement.** For every form of type that may be expected: `Some` gets one type argument and a constructor of a two-parameter type gets two.
**Inputs.** The samples as the expected type.
**Exceptions.** If a `poly` is expected there are none, as the constructor stays polymorphic.
**For us.** Readable now: no, it is hidden in a long example test and has no name of its own | claims more than it checks: no | weak or wrong: no.

### kinds print and compare by shape (test/Test_TypForms.re:808)
**Statement.** For any two of five kinds: they are consistent exactly if they are equal or one of them is unknown; and each is itself again after saving and loading.
**Inputs.** All 25 pairs; three printed kinds are given as examples.
**Exceptions.** none. No kind with an unknown part inside is among the five.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.

## 3. Equality of types, and their hash

### Two types that are equal as written are equal up to aliases, and then have a common type ("equal as written, equal up to aliases, and with a meet", test/statics/Test_Statics_TypeEquality.re:2126, full run :2127)
**Statement.** For any two types: if they are equal as written, they are equal when aliases are looked through; and if they are equal in that way, they are consistent.
**Inputs.** The random recursive definitions of part 4, one side also written again with other names, and each type also reduced and normalized; 20, full 1000.
**Exceptions.** none.
**For us.** Readable now: no, the name lists three notions and not that each implies the next | claims more than it checks: no | weak or wrong: no. If aliases were never looked through it would still pass (tried), but Typ.up_to_aliases and the two laws of part 2 on formers fail.
To make it readable: name it "equal as written implies equal up to aliases, which implies consistent".

### diff identity (test/Test_Typ.re:1891)
**Statement.** For every type: compared with itself, no part is reported as different.
**Inputs.** Random types of size 7; 1000, full run only.
**Exceptions.** none.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.

### the corpus: one hash, one type (test/Test_TypHash.re:265)
**Statement.** For all types that the checker gives to any term of the shipped programs: two that have the same hash are equal up to ids and to where a `?` comes from.
**Inputs.** All programs in hazel-programs, full run only; there must be more than 1000 types.
**Exceptions.** Types too large to be hashed are passed over.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.

### the remembered consistency answer is the direct one, both ways (test/Test_TypHash.re:172)
**Statement.** For any two types: the answer that evaluation remembers under their hashes (does a value of the one type fit the other) is the answer computed afresh, in both orders, and also when it is asked again of copies.
**Inputs.** Pairs of random types of size 5; 500, also in the quick run.
**Exceptions.** none.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no. Two independent random types are hardly ever alike but for one detail: with `Int` and `Bool` given one hash this law still passed (tried), but the law before and nine examples of the same file fail.

## 4. Consistency: when two types can stand for each other

"Consistent" is: equal, but for parts that one of them leaves open as `?`. The "meet" of two consistent types is the type that knows all that either knows.

### a recursion and its unrollings (test/statics/Test_Statics_TypReference.re:225)
### a recursion and its unrolling, with holes (test/statics/Test_Statics_TypReference.re:243)
### calls that permute two and three parameters (test/statics/Test_Statics_TypReference.re:256)
### two recursions (test/statics/Test_Statics_TypReference.re:350)
### one type function, two arguments (test/statics/Test_Statics_TypeEquality.re:1624, full run :2132)
### one type written twice (:1973, full run :2139)
### one type written twice, and changed (:1978, full run :2146)
### two definitions with holes (:1982, full run :2098)
### two tuples that say more or less of labels (:1983, full run :1988)
### two definitions with entries (:2064, full run :2070)
### a type written through others (:2083, full run :2104)
### two definitions with holes in closed parts (:2089, full run :2112)
### two definitions with holes, written through others (:2095, full run :2119)
**Statement.** For any two recursive types: the checker says that they are consistent exactly if a second, simple implementation says so, which unrolls both and compares them step by step; and the type that it gives as their meet is their meet. In the last nine the answer is also the same in both orders. In the first four one is called more precise than the other exactly if the second implementation says so, and the answer takes at most 60,000 steps.
**Inputs.** The first four: all pairs of small lists of recursive definitions, a quick run taking one in 5 to 29. The other nine: random recursive definitions, 4 to 21 in the quick run, 1000 to 5000 in the full one.
**Exceptions.** The second implementation gives up after 200 pairs (first four) or 2000 pairs (the others) or on large types. Then any answer passes, but for "one type function, two arguments", "a type written through others" and "holes in closed parts", where the types must be consistent. In the full run it never gave up on the tuples with labels, and on the other eight in 7 to 19 of 100 cases. In "two definitions with entries" two equal types may be called different (3 of 2000). "More precise" is checked in the last nine only if the two are the same, and in most only when the checker says yes. The check of the meet looks at 60 parts (quick) or 300 (full) and leaves out types with more than 100 parts.
**For us.** Readable now: no, thirteen names say which types are drawn and none says what must hold | claims more than it checks: no | weak or wrong: no.
To make it readable: one law "consistency is what unrolling says" with the thirteen as its named inputs, and three definitions `same_by_unrolling`, `is_the_meet`, `gave_up`. Could go: one of the two reference implementations, `TypeEquality.reference` (:301) or `TypReference.compare` (test/statics/TypReference.re:140); they answer the same question.

### a part that is not known (test/statics/Test_Statics_TypeEquality.re:2077, full run :2078)
**Statement.** For any two consistent types: if a part of one of them is replaced by `?`, they are still consistent.
**Inputs.** Random recursive definitions with one part replaced; 12, full 2000.
**Exceptions.** Pairs that were not consistent before are passed over (192 of 2000). A no is accepted where the second implementation gives up as well.
**For us.** Readable now: no, the name should be "knowing less keeps two types consistent" | claims more than it checks: no | weak or wrong: no. Calling everything consistent passes (tried), but fourteen examples of the same file fail.

### consistency is symmetric (test/statics/Test_Statics_TypeLoops.re:318)
### meet is defined the same way round for every pair (test/Test_TypForms.re:351)
**Statement.** For any two types a and b: a is consistent with b exactly if b is with a. In the second law also: equal types are consistent.
**Inputs.** Random chains of aliases with two parameters, 30, full 500; and all pairs of the forty samples of part 2.
**Exceptions.** none.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no. The nine random laws at the top of this part also ask it of recursive types.

### consistency agrees with normal forms (test/statics/Test_Statics_TypeLoops.re:324)
**Statement.** For any two types: they are consistent exactly if they are so after all aliases and applications in them are worked out.
**Inputs.** The random chains of aliases, each against another and against `Int`, `Bool` and `String`; 30, full 500.
**Exceptions.** none.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.

### a type without holes is consistent with at most one base type (test/statics/Test_Statics_TypeLoops.re:304)
**Statement.** For every type without `?`: it is consistent with at most one of `Int`, `Bool` and `String`, so that an annotation cannot turn a number into a truth value.
**Inputs.** The random chains of aliases, of which some are loops; 30, full 500.
**Exceptions.** none.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no. Calling no two types consistent passes this law and the two before it (tried), but three examples of the file fail.

## 5. Recursive types

### a loop has no unrolling, and any other type has one (test/statics/Test_Statics_TypeLoops.re:310)
**Statement.** For every type: it can be unrolled to a type with a visible shape exactly if it is not a loop such as `type T = T`.
**Inputs.** The random chains of aliases; 30, full 500.
**Exceptions.** none. What a loop is, is asked of the code and not of a second definition.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no. With `type T = [T]` wrongly called a loop it fails (tried).

### a type seen through recursion is not recursive, and is reduced (test/statics/Test_Statics_TypeLoops.re:174)
**Statement.** For every type that is not a loop: unrolled, it shows its shape at once; it is not again a recursion, an application, a projection or an extension, and the checker sees the same shape when it asks for one.
**Inputs.** Random chains of aliases that take their arguments together, one by one or partly, with labeled tuples; 30, full 500.
**Exceptions.** Loops, for which it must say that they are loops.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.

## 6. Kinds: which types take arguments

### A type made for a kind has it, and no kind error (test/statics/Test_Statics_Kinds.re:538)
**Statement.** For every program whose type declarations were each built to take a known number and kind of arguments: the checker records just that kind for each of them, and reports no kind error.
**Inputs.** Random aliases, modules and annotations; 50, full 500.
**Exceptions.** The kinds of the names of `rec` types are not compared.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.

### One kind error gives one mark, and leaves the others as they are (test/statics/Test_Statics_Kinds.re:619)
**Statement.** For every such program with one mistake put in (an argument too many or too few, an argument to a type that takes none, a type function where a type belongs): there is exactly one kind error, and all other errors are those from before.
**Inputs.** As above, with one of all possible mistakes; 30, full 500.
**Exceptions.** Programs with no place for a mistake are thrown away. Marks shown on parentheses are left out, as they repeat those inside. An error is known by its name and the sort of its term, not by its place.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.

### The recorded kind of a type is that it has in its scope, and what is marked is erased (test/statics/Test_Statics_Kinds.re:693)
**Statement.** For every type in a program, well kinded or not: (1) the kind recorded for it is the one computed afresh where it stands; (2) replacing its ill-kinded parts by `?` gives the same with and without the recorded kinds; (3) such a `?` appears in a whole type exactly if a kind error is marked in it.
**Inputs.** Random declarations with any mistakes; 50, full 500.
**Exceptions.** In (3), marks under an application whose own kind is unknown need not lead to a `?`.
**For us.** Readable now: no, it is three laws in one | claims more than it checks: no | weak or wrong: no. (1) asks the same function twice, so a wrong rule for a kind passes; with lists given an unknown kind it passed (tried), and the two laws above fail.
To make it readable: three laws, `recorded_kind_is_kind_in_scope`, `erasure_ignores_the_record`, `erased_iff_marked`.

### What is taken from a parameter is one error, however the parameter is written (test/statics/Test_Statics_Kinds.re:773)
**Statement.** For every type that takes a field from a type parameter or extends one, written in any roundabout way: the program has exactly one error, that a tuple type is wanted, and checking it ends within 20,000 steps.
**Inputs.** Up to six ways of writing the parameter, in four programs; 40, full 1000.
**Exceptions.** Marks shown on parentheses are left out. Folds are not generated; an example has them.
**For us.** Readable now: yes, but the limit on the work is not in the name | claims more than it checks: no | weak or wrong: no.

## 7. Names and scopes in the checker

### Statics resolves every type to the bindings it names (test/statics/Test_Statics_Properties.re:453, full run :460)
### Types that shadow each other are resolved to the bindings they name (test/statics/Test_Statics_TypeBinders.re:230)
**Statement.** For every program: in each type that the checker records for a term, every type name is bound where that term stands; none is left over, as a left-over name would silently count as unknown.
**Inputs.** First: any expression under two aliases, 30, full 3000. Second: `poly`, `typfun`, `type` and `rec` that reuse few names, 100, full 2000.
**Exceptions.** Names that a value or module of the program also has, and types with a name that is marked as unbound. The first passes if the checker runs out of stack. That a name goes to the right one of two bindings is not asked, only that it goes to one.
**For us.** Readable now: yes | claims more than it checks: yes, "to the bindings they name" reads as the right binding, and only a missing one is found | weak or wrong: no; a wrong binding changes the errors or types in the laws on renaming below. One law with two generators would do.

### A name in a proposition means there what statics finds it to mean (test/statics/Test_Statics_TypeBinders.re:238)
**Statement.** For every annotation `let p : proof_of ... end`: each type name in the proposition is resolved to the binding that the checker finds for it at that place, or stays as written if the proposition itself binds it.
**Inputs.** The programs with reused names; 150, full 2000 (4477 names compared in a full run).
**Exceptions.** Only propositions in annotations of a `let`; no others are generated.
**For us.** Readable now: no, the law is in how the expected name is computed (:159) | claims more than it checks: no | weak or wrong: no.
To make it readable: `name_found_by_checker(x)` and `name_in_resolved_type(x)`, and the law says they are equal.

### A type declared above a program renames nothing in it (test/statics/Test_Statics_TypeBinders.re:246)
**Statement.** For every program and every type name: with `type N = Int in` put in front, all types that the checker records in the program, and its elaboration, stay the same to the letter.
**Inputs.** The programs with reused names, and five names, three of them also used in the program; 50, full 2000.
**Exceptions.** Terms that have another id each time (the tuple that closes a module) are passed over. Errors are not compared.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.

### A `typfun` in a copy of itself binds a type of its own (test/statics/Test_Statics_TypeBinders.re:260)
**Statement.** For every program with copies of a `typfun` inside itself: the errors are the same, term by term, as when each copy has an identity of its own.
**Inputs.** The programs with reused names, with copies; 100, full 2000.
**Exceptions.** Only the name of an error is compared, not the types in its message.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.

### Renaming binders through their uses keeps static errors (test/statics/Test_Statics_AlphaRenaming.re:558)
**Statement.** For every program: if its variables and type variables get other names, each together with its uses, the program has the same errors.
**Inputs.** Random programs whose binders each have two names, drawn so that they shadow each other; 8000, full run only.
**Exceptions.** An error is its name and the sort of its term; its place and the types in its message are not compared. No modules, sums, constructors or patterns other than names.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.

### Programs that differ in their binders' names are equal (test/statics/Test_Statics_AlphaRenaming.re:573)
**Statement.** For every closed program: it is equal to the same program with other names for its binders, in both orders.
**Inputs.** As above, without free names; 1000, full 4000.
**Exceptions.** As above.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no. That unlike programs are told apart is left to other tests.

### function sugar binds as the fun it stands for (test/statics/Test_Statics_FunctionSugar.re:183)
**Statement.** For every program with `let f(x) = ...`: it has the same free variables as the program with `let f = fun x -> ...`, is equal to it, and is still so after values are put in for `f` and `x`.
**Inputs.** Random pairs of the two texts; 25, full 100.
**Exceptions.** none.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.

### lookups in a ctx made in any way are scans of its entries (test/Test_CtxIndex.re:422)
**Statement.** For every scope (the list of names that can be used at a place) that is built by any sequence of the operations on scopes: it holds the entries expected, and looking a name up by the index gives just what a search through the list gives.
**Inputs.** One to eight random operations, from an empty scope or, one time in ten, the built-in one; 100, full 1000. The same is asked of the scopes of two slides and one example (:563 to :596).
**Exceptions.** For the two filters, which entries they keep is not checked.
**For us.** Readable now: yes, once "ctx" and "scan" are explained | claims more than it checks: no | weak or wrong: no. If changing types in a scope lost its last entry this law would pass (tried), but "Typ.extend_alias keeps an earlier alias's forward reference unbound" fails. A comparison of the two lengths in "retype" would close it here.

## 8. What the checker says of a program

### Statics does not crash (test/statics/Test_Statics_Properties.re:4)
### Elaboration does not crash (test/Test_Elaboration.re:1221)
### Elaboration does not crash on any form (test/Test_Elaboration.re:1226)
**Statement.** For every expression, however ill typed: checking and elaborating it ends without an exception.
**Inputs.** Random expressions of size 50, 10,000 in each of the first two; 1000 of every syntactic form. Full run only.
**Exceptions.** In the first, running out of stack passes, with a note (issue 1622); it did not happen in 10,000 cases. In the other two it fails.
**For us.** Readable now: yes | claims more than it checks: no; the first checks more: that no type name is left over, as in part 7 | weak or wrong: no. The first two run the same function on the same kind of programs, so the first could go once its second half is in the laws of part 7.

### Every constructor that nothing declares is marked where it stands (test/statics/Test_Statics_Properties.re:423)
**Statement.** For every program: a constructor that no sum in the program declares, and that is not built in, has the error "not found" at its place.
**Inputs.** Random expressions; 1000, full run only (1618 such constructors in a run).
**Exceptions.** A constructor that is declared anywhere in the program counts as declared everywhere. Running out of stack passes.
**For us.** Readable now: yes | claims more than it checks: no, the comment states the exception | weak or wrong: no known; not tried: `(type T = + A in 1, A)`, where A is used outside of its scope, is not asked for by this law.

### every use of a variable has the type its binder records (test/statics/Test_Statics_Let.re:159)
**Statement.** For every program of nested recursive `let`s: each use of a variable has the type that is recorded for the variable where it is bound.
**Inputs.** One to four nested definitions; 30, full 100.
**Exceptions.** Variables that are not found, and built-in ones, are passed over.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.

### a pass for the type alone gives the full pass's type (test/statics/Test_Statics_Let.re:418)
**Statement.** For every expression in a program: the quick check, which finds only the type, gives the same types as the full check, both with what is expected at that place and with nothing expected.
**Inputs.** Random programs with labels, calls, modules and recursion, many ill typed; 25, full 100. The same is asked of fixed programs (:262).
**Exceptions.** Expressions inside types are left out. Errors are not compared.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.

### Sub-expression synthesis agrees with a fresh run (disabled) (test/statics/Test_Statics_Properties.re:210)
**Statement.** For every expression in a program: the type recorded for it is the one that it gets when it is checked again on its own.
**Inputs.** Random expressions; none, as the law is switched off (:231). Six fixed programs are asked the same (:474).
**Exceptions.** It is known to be false: `() : (poly x -> x)` breaks it.
**For us.** Readable now: yes | claims more than it checks: no, "disabled" is in the name | weak or wrong: it never runs. The laws "an elaboration has its type" of part 9 cover the elaborated half. State when it holds, or let it go.

## 9. Elaboration: the program with its types and casts filled in

### an elaboration has its type (test/statics/Test_Statics_ElabTypes.re:1531, full run :1536)
### the elaborations of the documentation have their types (:1525; one slide in the quick run, :1520)
**Statement.** For every expression in a program: the type that the checker records for its elaboration is the type that a second type finder reads off the elaborated term alone. In the random programs also: when the program has run, each argument held by a constructor in the result fits the type it was declared with, or is under a failed cast.
**Inputs.** Random programs of recursive and polymorphic types; 5, full 3000. And all slides of the documentation.
**Exceptions.** Where the second type finder has no answer: some built-ins on labels, tuple extension, free names, livelits, derivations and proofs, some partial applications (14,711 of 710,050 expressions in a full run). Terms where a written cast took the place of another (9,258). In the documentation the term may know more than is recorded.
**For us.** Readable now: no, the law is short but rests on 1,300 lines of a second type finder, and the half about the result is not in the name | claims more than it checks: no, the head of the file lists what is not looked at | weak or wrong: no. An elaboration that is only `?` passes the random law (tried), as then nothing is compared, but an example of the file fails. A least number of comparisons would close it.
To make it readable: `type_read_off(e)`, `recorded_type(e)`, a table of the forms without an answer, and the half about the result as a law of its own.

### Elaboration preserves type: programs that run (test/statics/Test_Statics_Properties.re:118)
### Elaboration preserves type: any expressions (test/statics/Test_Statics_Properties.re:128)
**Statement.** For every program: when its elaboration is checked as a program of its own, its type is consistent with the type of the program.
**Inputs.** Random programs that run, 2, full 1000; any expressions, 30, full 1000.
**Exceptions.** Only consistent and not equal: either may say `?` where the other knows. About 180 of 2000 had another type in a full run. If one has no type nothing is compared; at least 10 in 1000 must be.
**For us.** Readable now: yes, but "preserves" should be "keeps, up to `?`" | claims more than it checks: no, the comment says so with three examples | weak or wrong: no. An elaboration that is only `?` passes both (tried), but four of the examples beside them fail.

### No type in an elaborated term names an alias (test/Test_Elaboration.re:1795)
### No type in an elaborated term names an alias, of every form (test/Test_Elaboration.re:1801)
### the documentation's programs (test/statics/Test_Statics_EmbeddedTypes.re:99)
**Statement.** For every program: no type in its elaboration has a name that nothing in the elaboration binds. The program runs without its type declarations, so such a name would mean nothing.
**Inputs.** Random expressions with number and truth types written by aliases, 50 in the quick run; every form, 500 in the full run; all shipped programs, full run.
**Exceptions.** Names inside a proposition and inside a hole. In the random ones every constructor is replaced by `Yes`.
**For us.** Readable now: yes, but the third needs a name that says it | claims more than it checks: no | weak or wrong: no. The second could stand for the first, had it a small quick run.

### Every elab_term is rooted at a user-term id (disabled) (test/statics/Test_Statics_Properties.re:289)
**Statement.** For every expression: the top of its elaboration has the id of some expression that the user wrote, so that evaluation can keep its result.
**Inputs.** Random expressions; none, as the law is switched off (:308).
**Exceptions.** It is known to be false for about 30 of 100 programs, the smallest being `{}`.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: it never runs. It could go, or say for which forms it holds.

## 10. Quantifiers that are left out

Each random program is written twice: once without its `poly` and `typfun`, once with all of them. The generator does not use the code under test. Recursive types and calls are not generated. All five run 1000 programs in the full run.

### a program means what it does with its quantifiers written out (test/Test_ImplicitQuantificationLaws.re:1492)
**Statement.** For every well-typed program: with its quantifiers left out it has no error, the same type at each use of a name, and the same result as with them written out.
**Inputs.** 3 in the quick run.
**Exceptions.** Numbers that tell names apart are taken off the types; results are compared without parentheses and without the names and types on functions.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.

### an ill-typed program has the errors it has with its quantifiers written out (:1505)
**Statement.** For every program with a mistake: it has the same errors and the same result, with its quantifiers left out as with them written out.
**Inputs.** 4 in the quick run.
**Exceptions.** An error is its name and the sort of its term. That there is an error at all is not asked.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.

### quantifiers are inserted only where they are left out (:1516)
**Statement.** For every well-typed program: with its quantifiers left out, the checker inserts at least one; with all written out, it inserts none.
**Inputs.** 4 in the quick run.
**Exceptions.** none stated.
**For us.** Readable now: yes | claims more than it checks: yes, "only where" is not looked at: in the first program an insertion at any place will do | weak or wrong: no, one at a wrong place changes the types that the first law of this part compares.
An honest name: "quantifiers are inserted if they are left out, and not if they are written".

### a type shown without its poly reads back as itself (:1524)
**Statement.** For every type that the editor shows with its `poly` left out: the text, read as an annotation at the same place, gives the same type again.
**Inputs.** 4 programs in the quick run, all types of their terms and variables.
**Exceptions.** Types whose text is the same with the `poly` shown (4007 of 8521 in a full run), and those with a name that needs a tag (230).
**For us.** Readable now: no, the two ways out are in one long `||` with the law | claims more than it checks: no | weak or wrong: no.
To make it readable: `hides_a_poly(ty)`, `needs_a_tag(ty)`, `read_back(shown(ty)) == ty`, and a count of what is left.

### hiding what quantification inserted gives back the program (:1547)
**Statement.** For every `let` in a program: after quantifiers are inserted in its pattern and around its definition, taking them out gives both back exactly, ids and all; and inserting in the pattern a second time changes nothing.
**Inputs.** 12 programs in the quick run.
**Exceptions.** A definition around which nothing is inserted passes.
**For us.** Readable now: no, the test repeats by hand how the checker prepares a definition | claims more than it checks: yes, not the program: each `let` alone, with steps that the test calls itself and not those that the checker took | weak or wrong: no known; not tried: a mistake in how the checker calls these steps would not show here.
To make it readable: `insert(let)` and `take_out(let)` as two definitions, and the name "of each let".

## 11. Modules, labels, matches, and types on the screen

### A module checked at a signature and at a name for it is the same (test/statics/Test_ModuleDesign.re:1281)
**Statement.** For every module and signature: it has the same value and the same errors whether the signature is written out, or named by an alias, or by an alias of that alias.
**Inputs.** Random signatures of one to four members, some with a fault, the module's members in any order, alone or inside another module; 20, full 1000.
**Exceptions.** An error is the text of its term and its name.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.

### A `module` line is read as the `let` line of its name and type (test/statics/Test_ModuleDesign.re:1331)
**Statement.** For every module with a signature: written with `module X = ...` lines or with `let x = ...` lines, it has the same value and the same errors.
**Inputs.** As above; 20, full 1000.
**Exceptions.** Before the comparison "module " becomes "let ", X becomes x, and one written-out `poly` is dropped, in the texts.
**For us.** Readable now: no, the replacements in the printed text hide what is equal | claims more than it checks: no | weak or wrong: no.
To make it readable: a definition `as_let(module)` on the program, and a comparison that ignores the case of names.

### Each fault of a module is one error, at the member, in any order (test/statics/Test_ModuleDesign.re:1504)
**Statement.** For every module with faults against its signature: the errors are one at the name of each member too many, one at each definition of a wrong type, and one at the module if members are missing; and no others, whatever the order of the members.
**Inputs.** As above; 20, full 1000.
**Exceptions.** Several missing members are one error together. Members without a type cannot be wrong. Errors on types are left out. Modules with a type that names itself are thrown away.
**For us.** Readable now: yes, with the comment at errors_of_faults (:1422) | claims more than it checks: no, that comment says it | weak or wrong: no.

### A module in a recursive function has the type and errors it has alone (test/statics/Test_ModuleDesign.re:1538)
**Statement.** For every module with a signature: inside a function that calls itself, the program has the same type and the same errors as alone.
**Inputs.** As above; 20, full 1000.
**Exceptions.** Errors on types are left out.
**For us.** Readable now: yes | claims more than it checks: yes, "errors" are not all: an error on a type that is lost or doubled inside the function would pass, and nothing at this law says so | weak or wrong: no known; not tried whether another test finds that.

### the meet's entry is closed if either type's is (test/Test_Typ.re:592)
### filling in what is not known opens no entry (test/Test_Typ.re:600)
**Statement.** An entry of a tuple type is open if a label may still be found for it, and closed if it is known to have none. For any two tuple types: in the type that knows all that both know, the first entry is closed exactly if it is closed in one of the two, and open exactly if it is open in both; and where `?` in one is filled in from the other, an entry closed in either does not become open.
**Inputs.** All 225 pairs of 15 types of two entries, also in the quick run.
**Exceptions.** For the first, pairs that are not consistent.
**For us.** Readable now: yes, once "open" and "closed" are explained | claims more than it checks: no | weak or wrong: no.

### types that count as equal cast every value alike (test/Test_Typ.re:606)
**Statement.** For any two types that are equal, as written or through aliases: a cast to the one makes of each value what a cast to the other makes, or both stop it.
**Inputs.** The same 225 pairs, and five tuples as values.
**Exceptions.** none.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.

### Entries fit as arranged if they do in any order (test/Test_LabeledTuple.re:358, first)
**Statement.** For every small tuple type and every small tuple: putting the entries in their places loses none, leaves them alone if they may fit as they are, and gives an order that may fit if there is one.
**Inputs.** All tuples of up to three entries over six labels; the quick run takes one in 11.
**Exceptions.** none.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.

### Arranging gives a place that fits to as many entries as any order (:358, second)
**Statement.** For every small tuple type and tuple: no other order puts more entries at a place that they fit.
**Inputs.** The same; one in 23.
**Exceptions.** none.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.

### Entries arranged stay as they are: all small tuples (:358, third)
### Entries arranged stay as they are (:506)
**Statement.** For every tuple type and tuple: arranging what was arranged changes nothing, also when entries have taken the labels of their places; and where evaluation orders by names, it gives the same order.
**Inputs.** All small tuples, one in 17 in the quick run; and 20,000 random ones of up to nine entries, full run only.
**Exceptions.** none.
**For us.** Readable now: yes, but the half about evaluation is not in the name | claims more than it checks: no | weak or wrong: no.

### Whether entries fit does not change as their label holes are filled (:358, fourth)
### Nor where two holes at one place are one hole (:358, fifth)
**Statement.** For every small tuple type and tuple with labels still to be written: if the checker says that they fit, or that they do not, this stays so whatever labels are filled in; and it says "not known yet" only if some labels fit and some do not. In the second law a hole at one place in both is one hole and gets one label.
**Inputs.** All small tuples; the quick run takes one in 11 and one in 23.
**Exceptions.** none.
**For us.** Readable now: no, the second name is no sentence without the first, and "only if" is in neither | claims more than it checks: no | weak or wrong: no.
To make it readable: "not known yet means that it depends on the labels", once for separate and once for shared holes.

### A match called complete has an arm for every value (test/Test_CoverageLaws.re:308)
**Statement.** For every match that the checker calls complete: each value of the type is matched by some arm.
**Inputs.** Random small types and one to six random arms; 500, full 3000. A matcher written in the test decides. All laws on matches use these.
**Exceptions.** Of numbers, strings and lists a few values each. Guards are not generated.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.

### A missing-case example stands for a value without an arm (:318)
**Statement.** For every match called incomplete: the missing case that is shown stands for at least one value that no arm matches.
**Inputs.** The same.
**Exceptions.** Types with an empty part (about 7 in 100 of the incomplete ones).
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.

### A missing-case example has the labels known of its type (:332)
**Statement.** For every match called incomplete: the tuples in the missing case that is shown have the labels of the type.
**Inputs.** The same.
**Exceptions.** Labels that the type does not know.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.

### Every value of an arm marked redundant has an earlier arm (:340)
**Statement.** For every arm that is marked as never reached: each value that it matches is matched by an arm before it.
**Inputs.** The same.
**Exceptions.** As in the first of these laws.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.

### An arm that repeats an earlier one is marked redundant (:354)
**Statement.** For every match: an arm that is the same as an earlier one is marked as never reached.
**Inputs.** The same.
**Exceptions.** An arm that is never reached for another reason, as `true` after `_`, is not asked for.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no. If only repeated arms were marked, all five laws would pass (tried), but seven examples of Pattern Coverage Checker fail.

### A type shown is the type down to each `…`, short, cut once, and no different from itself (test/Test_NestedTypes.re:731)
**Statement.** For every type, however large: what is shown of it has at most 1000 parts, is the type itself except where it has a `…`, does not change when it is shortened again, and is shown without differences beside a copy of the type.
**Inputs.** Types whose parts are shared, so that a few dozen objects stand for up to a billion parts; 50, full 1000.
**Exceptions.** none. How soon it is cut is not asked.
**For us.** Readable now: no, four laws in one name | claims more than it checks: no | weak or wrong: no. Showing `…` for every type with parts passes (tried), but four examples of the file fail.
To make it readable: four laws, `is_short`, `agrees_down_to_cuts`, `cutting_twice_is_cutting_once`, `no_difference_to_itself`.

### every tag of the shipped programs is found (test/Test_NestedTypes.re:802; seven small expressions in the quick run, :820)
**Statement.** For every shipped program and its elaboration: the walk that visits the ids of an expression finds each that the walk that rebuilds the expression finds.
**Inputs.** All programs in hazel-programs, full run only; there must be more than 10,000 ids.
**Exceptions.** Ids found too many are not reported.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.

### no type object is in two places of a shipped program (test/Test_NestedTypes.re:862)
**Statement.** For every shipped program as it is read: no two places share one type in memory, so that what is recorded for a type is recorded for one place.
**Inputs.** All programs in hazel-programs, full run only.
**Exceptions.** The one type that every list has until the checker settles it.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.

### a sum named through a chain gives the errors of naming it directly (test/statics/Test_Statics_AliasConstructors.re:278)
### an application on a chain gives the errors of naming no sum (:284)
**Statement.** For every type that is reached by a path of aliases, modules, fields and parentheses: the program has the same error messages as with the type written out. In the second law the path has an application in it, and the messages are those for a type without constructors (`Int`).
**Inputs.** Paths of up to eight steps to one sum or one family of sums; 8, full 30.
**Exceptions.** none.
**For us.** Readable now: yes, if "chain" becomes "path of names" | claims more than it checks: no | weak or wrong: no.

### With room enough, a type is kept as it is (test/Test_TypForms.re:984)
### an ample budget keeps a signature ending in any term whole (test/Test_TypForms.re:971)
**Statement.** For every type: given more columns than it needs, its shortened text is its full text.
**Inputs.** Random types of size 12, 250, full 1000; and one signature for each of 35 ends.
**Exceptions.** none.
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.

### each type form fits its budget, alone and as an operand (test/Test_TypForms.re:950)
### signatures of each item abbreviate at every budget (test/Test_TypForms.re:1548)
### projections and module items of each shape abbreviate (test/Test_TypForms.re:1534)
**Statement.** For every form of type and every number of columns: the shortened text is at most two columns wider than that, and if anything is left out it has a `…` or a `?`. For the signatures only the width is asked, and that something is shown. For the projections and module items of expressions: something is shown, and with 200 columns all of it.
**Inputs.** The samples of part 2, alone and in four surroundings; 37 signature items; 29 shapes of expression. The quick run takes one width in three.
**Exceptions.** A folded type. Two columns are allowed over. A `?` that was in the type before also counts as a mark that something was cut.
**For us.** Readable now: yes, but the third should say "is never empty" | claims more than it checks: no, the comments give the exceptions | weak or wrong: no.

## What was tried

Each mistake was made in a throwaway change and undone. "Law" is the law that one would expect to find it. For aliases, repeated arms and scopes the whole quick run was made (9773 tests), for the others only the test files named in the row, quick and full.

| Mistake | Law | Found by the law | Found by |
|---|---|---|---|
| what is shown of a type is `…` if it has parts | Test_NestedTypes.re:731 | no | 4 examples of that file |
| no difference is ever reported between types | Test_Typ.re:1891 | no | 15 examples of Typ.diff |
| any two types are consistent | Test_Statics_TypeEquality.re:2077 | no | 14 examples of that file |
| no two types are consistent | Test_Statics_TypeLoops.re:304, :318, :324 | no | 3 examples of that file |
| `type T = [T]` is a loop | Test_Statics_TypeLoops.re:310 | yes | |
| aliases are not looked through for equality | Test_Statics_TypeEquality.re:2126 | no | Typ.up_to_aliases, TypForms |
| the elaboration is only `?` | Test_Statics_Properties.re:118, :128, Test_Statics_ElabTypes.re:1531 | no | examples in both files, Test_Elaboration.re |
| a list type has an unknown kind | Test_Statics_Kinds.re:693 | no | the laws :538 and :619 |
| only repeated arms are redundant | Test_CoverageLaws.re:340, :354 | no | 7 examples of Pattern Coverage Checker, and two more |
| changing the types of a scope loses its last entry | Test_CtxIndex.re:422 | no | one example of Typ alias cycles |
| `Int` and `Bool` have one hash | Test_TypHash.re:172 | no | the law :265 and 9 examples |
| all labels have one hash | Test_TypHash.re:172 | no | the law :265 and one example |
| any two expressions are equal | Test_Statics_AlphaRenaming.re:573, Test_Statics_FunctionSugar.re:183 | no | one example of FunctionSugar |

## Not counted, and not followed to the end

- Tests that a check does work in proportion to the program (Test_TypWalk.at_once, in Test_Statics_Let.re, TypeLoops, RecursiveLabels and ImplicitQuantification, and `nested_in_modules` in Test_ModuleDesign.re) are not counted: each is one program at two sizes.
- The files under test/statics/ that are not named here have examples only.
- "Weak: no" means that no such mistake was found by reading. Where it does not say "tried", nothing was run for it.
- The generators were read for what they make, not proved to make it. How often a rare form is drawn was counted only where a number is given.
- The second type finder of Test_Statics_ElabTypes.re and the reference implementations of part 4 were read, but not checked rule by rule.
