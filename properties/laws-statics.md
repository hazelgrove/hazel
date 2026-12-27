# The laws of types and statics

Read at 4c98986b4b. Being written: parts 1 to 5 of 11 are done.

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
**For us.** Readable now: no, the name should be "knowing less keeps two types consistent" | claims more than it checks: no | weak or wrong: no. Calling everything consistent passes, but the laws above fail (tried).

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
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.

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
