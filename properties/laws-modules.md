# The laws of the coming modules

**Counts.** 255 laws stand in the files that the steps change: 58 are new, 50 older ones changed in their programs, exceptions or statement (these 108 have an entry), and 147 are only touched (tables in part 11).  
**Claim more than they check (6).** Each fault of a module is one error (test/statics/Test_ModuleDesign.re:3114) and A module in a recursive function (:3159): both drop all errors on types, for a reason that is no longer true. Names change no result (test/statics/Test_Statics_Naming.re:1311): only casts of four values. The order in which types come together (:1832): no types with `?`. Quantifiers are inserted only where they are left out (test/Test_ImplicitQuantificationLaws.re:1645): not where. A module's members, at each step (test/evaluator/Test_Evaluator_ModuleLaws.re:1791): only at the end.  
**Weak (2).** Test_ModuleDesign.re:3159 would pass if the error of a wrong type member got lost inside a recursive function. A hidden type requires the declared number of parameters (test/statics/Test_HiddenTypesDesign.re:1072) takes any one error.  
**Wrong.** None found. This is a reading: no law was run or broken on purpose.  
**Could go (6).** The three laws that prints read back in both parsers (part 1), Test_Evaluator_ModuleLaws.re:1847 (part 2), one of Test_PrivateTypesDesign.re:784 and :810 (part 9), and the switched-off law test/statics/Test_Statics_Properties.re:372 (part 4).  

## How to read this

Read at cbbb62736a against 055f818112. The steps are 1 = 819d335080, 2 = e6a344ad58, 3 = 974a787e3d, 4 = de0d8ca87d, 5 = f3b6806d21, 6 = cbbb62736a.

- **quick / full**: the number of random cases in the quick and in the full test run. "At least 100 compared" is asked only in the full run.
- **Weak** means: a mistake that somebody could really make would pass, and I found no other test that stops it.
- **Hole**: a missing part of a program, written `?`. **Cast**: a value given a type while the program runs, `e : T`. **Signature**: the type of a module. **Hidden type**: a type that a signature names without saying what it is. **Elaboration**: the program with all types and casts filled in by the checker.
- **Shared generators.** Many laws draw from test/Programs.re (running programs), test/ProgramEdits.re (edits) and the Menhir grammar (any program). Step 1 gave the first two modules with signatures and an edit that breaks a signature; step 6 gave all three private, readonly and hidden parts and definitions with parameters after the name. An older law that uses them therefore says it of more programs.

## 1. Printing and reading back

### a displayed elaboration reads back (test/Test_ReadBack.re:1353)
**Step.** Older; in 1 the programs got modules with signatures, in 3 the programs of the naming laws, in 4 second names for modules, in 5 types that come together in several ways.  
**Statement.** For every program without errors: when the program with all its casts and types filled in is printed, the editor, the Menhir parser and the fast parser each read the text as that program again, and printing what was read gives the same text.  
**Inputs.** Twelve kinds of programs, among them those of the module, naming and label laws, each with casts, fixpoints and inserted quantifiers shown or not; quick 16, full 200.  
**Exceptions.** Programs with errors are thrown away. A few forms are rewritten before the comparison, as the text cannot show them. Menhir may decline a text only if it has a quotation; the full run asks that Menhir and the fast parser each decline at most 15 in 100.  
**For us.** Readable now: yes, but the list of rewritten forms must be read with it | claims more than it checks: no | weak or wrong: no.  

### ReadBack: typed invalid input prints stably and reads back (test/Test_ReadBack.re:125)
**Step.** Older; in 6 a second way out was added for pieces that change their place.  
**Statement.** For every text with typing mistakes: the checker does not crash on it, what the editor made of it prints the same each time, and the print is read as the same program, where a hole counts as the text in it.  
**Inputs.** The text of any expression, mistyped at random; quick 3 (short), full 200.  
**Exceptions.** If a piece was regrouped or split by the reading, only the typed characters must survive. If the reading depends on the line breaks, the case is only counted.  
**For us.** Readable now: no, the ways out are longer than the law | claims more than it checks: no, the comments name the ways out | weak or wrong: no.  

### deleting a semicolon preserves every module definition (test/Test_ReadBack.re:1437)
**Step.** Older; in 6 also private and readonly items and items with parameters.  
**Statement.** For every module of 2 to 5 items: with one of its semicolons deleted it is still read as the same items.  
**Inputs.** Nine kinds of items, a space or a new line where the semicolon was; quick 3, full 150.  
**Exceptions.** none.  
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.  

### printed parameter lists read back in both parsers (test/statics/Test_Statics_FunctionSugar.re:286)
### printed paths read back in both parsers (test/statics/Test_ModuleCallsDesign.re:917)
### both parsers read the printed client (test/statics/Test_PrivateTypesDesign.re:942)
**Step.** New in 6.  
**Statement.** For every program of the three generators (definitions with parameters after the name, types reached through a call such as `M(3).T`, users of a module with private or readonly parts): the text is read alike by Menhir and by the editor, and its print is read as the same program by both.  
**Inputs.** First: a `let` or `module` with value and type parameters, and the same with nested functions; quick 3, full 60. Second: paths with a call, a type argument or both; quick 8, full 100. Third: users of a readonly sum; quick 1, full 80.  
**Exceptions.** Parentheses.  
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no. One law three times, and all are the older "Menhir and maketerm are equivalent" (test/Test_Menhir.re:359) on chosen programs. Since step 6 its generator draws all these forms, so **all three could go** if that law is run on enough programs.  

### the form of a term is a normal form (test/Test_Printed.re:93)
### the form of a type with shadowing is a normal form (test/Test_Printed.re:101)
**Step.** Older; in 6 smaller programs in the quick run (45 in place of 300).  
**Statement.** Two programs count as printed alike if they have the same simplified form. For every program: it is printed like its simplified form, and simplifying twice gives what simplifying once gives.  
**Inputs.** First: any expression, also with its type names replaced by a few that hide each other; quick 45, full 300. Second: types with such names; quick 300, full 1000.  
**Exceptions.** none.  
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.  

### a type with shadowing equals its print read back (test/Test_Printed.re:124)
**Step.** Older; in 6 split into a quick and a full run.  
**Statement.** For every type in which names hide each other: its print is read as that type.  
**Inputs.** The types of the law above, in `1 : type`; quick 70, full 300.  
**Exceptions.** Parentheses and what a print cannot show.  
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.  

### equal exactly when the prints read back are (test/Test_Printed.re:687)
**Step.** Older; in 6 it compares a program also with its own print read back, and that one with a second reading.  
**Statement.** For every two programs, broken ones too: they count as printed alike exactly when their prints are read as the same program.  
**Inputs.** Up to 8 random words, and the same with up to two changes; quick 2, full 500.  
**Exceptions.** Doubled parentheses count as one; broken types are left out or replaced; an application and two terms side by side are compared only if the editor reads them differently.  
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.  

### a type shown without its poly reads back as itself (test/Test_ImplicitQuantificationLaws.re:1654)
**Step.** Older; the programs changed with the shared generator in 1; smaller quick programs in 6.  
**Statement.** Where a type variable is left without a `poly`, Hazel adds it. For every type of such a program: shown without the added `poly`, the text is read as the same type.  
**Inputs.** Random well-typed programs with quantifiers left out; quick 2, full 1000.  
**Exceptions.** Types whose text is the same with and without `poly`, and those where a name needs a tag (`a~1`) to be told from another.  
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.  

### Floats are equal exactly when they print alike (test/Test_Atom.re:131)
**Step.** Older; in 6 split into a quick and a full run.  
**Statement.** For every two floats: they are the same number exactly when they print the same.  
**Inputs.** Any two floats, and floats close to each other; quick 200, full 1000.  
**Exceptions.** Infinities.  
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.  

## 2. Names and scope

### Types that shadow each other are resolved to the bindings they name (test/statics/Test_Statics_TypeBinders.re:258)
### A name in a proposition means there what statics finds it to mean (test/statics/Test_Statics_TypeBinders.re:266)
**Step.** Older; the second in 1 also for the module at the start of a path, `M` in `M.T`; in 6 programs with a type parameter inside one of the same name, and fewer quick cases.  
**Statement.** For every program in which type names hide each other: after checking, each type name stands for the declaration that is in scope at its place. The second law says it of the names inside the statement of a proof type, which are resolved by other code.  
**Inputs.** Programs of `type`, `poly`, `rec`, `typfun` and proof types over a few names; quick 24 and 35, full 2000 each.  
**Exceptions.** Second: a name that the statement itself declares must stay as written.  
**For us.** Readable now: the first yes, the second only with its 40-line check | claims more than it checks: no | weak or wrong: no.  

### A type declared above a program renames nothing in it (test/statics/Test_Statics_TypeBinders.re:274)
### A `typfun` in a copy of itself binds a type of its own (test/statics/Test_Statics_TypeBinders.re:288)
**Step.** Older; in 6 the programs of the law above, fewer quick cases.  
**Statement.** First: for every program and every type declared above it, the types inside keep the names they had. Second: for every program in which a type function stands inside a copy of itself, the errors are those of the program in which each copy has its own identity.  
**Inputs.** As above; quick 14 and 20, full 2000 each.  
**Exceptions.** none.  
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.  

### Renaming binders through their uses keeps static errors (test/statics/Test_Statics_AlphaRenaming.re:1049)
### Programs that differ in their binders' names are equal (test/statics/Test_Statics_AlphaRenaming.re:1066)
**Step.** Older; the generator grew much in 1 (modules, paths, sums, signatures, second names of modules); in 6 a name that is unbound as a type is so as a value too.  
**Statement.** For every program, written twice with different names for the same variables and types: both have the same errors. If the program has no unbound names, the two count as equal programs.  
**Inputs.** Programs drawn as pairs, two of three names from a small pool so that they hide each other; first 8000 in every run, second quick 1000, full 4000.  
**Exceptions.** Names of constructors and of module members are not changed. The second law has no modules.  
**For us.** Readable now: yes, the laws are one line each; the generator is 900 lines | claims more than it checks: no | weak or wrong: no. The first compares the kind of error and of term, not the place.  

### function sugar binds as the fun it stands for (test/statics/Test_Statics_FunctionSugar.re:307)
**Step.** Older; in 6 also type parameters and definitions inside modules.  
**Statement.** For every definition `let f(x) = e` and the same written `let f = fun x -> e`: both have the same free variables, count as equal, and stay equal when `f` and `x` are replaced by other expressions.  
**Inputs.** Nested definitions over three names; quick 10, full 100.  
**Exceptions.** none.  
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.  

### lookups in a ctx made in any way are scans of its entries (test/Test_CtxIndex.re:436)
**Step.** Older; in 1 names carry their place and entries may be modules; new fields in 4 and 6; quick 8 in place of 100 in 6.  
**Statement.** The list of names in scope has an index for speed. For every such list, built in any way: looking a name up through the index gives what going through the list from the front gives.  
**Inputs.** 1 to 8 steps that add, replace, restrict or filter entries; quick 8, full 1000.  
**Exceptions.** For the filters it is not asked that they keep the right entries, as the comment says.  
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.  

### what mentions a module refers to its name, and it is unused if nothing does (test/Test_UnusedWarnings.re:288)
**Step.** New in 1.  
**Statement.** For every program with four modules: each module's name is referred to from exactly as many places as mention it in the text, and exactly those that nothing mentions are called unused.  
**Inputs.** Modules `A`, `B`, `m` that hide each other, mentioned in 13 forms of types and 19 of expressions; the generator counts the mentions as it writes; quick 4, full 500.  
**Exceptions.** none.  
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.  

### displayed variables are distinct and links lead to the written name (test/Test_ImplicitQuantificationLaws.re:1677)
**Step.** New in 1; smaller quick programs in 6.  
**Statement.** For every place of a program: two different type variables shown there never have the same text, and a link on a shown variable leads to a name of that spelling in the program.  
**Inputs.** Random well-typed programs with quantifiers left out; quick 1, full 1000.  
**Exceptions.** A module's name before a dot may look like a type's. A variable without a link is accepted, as inserted ones have none.  
**For us.** Readable now: no, 60 lines; the two halves would be clearer as two laws | claims more than it checks: no | weak or wrong: no: that a written variable has a link at all is asked by cases in test/Test_Typ.re (1433 to 1516).  

### resolve_vars is idempotent, including signature member sites (test/Test_Typ.re:4872)
### show_vars_in preserves every binding, including repeated type instances (test/Test_Typ.re:4878)
**Step.** New in 1; other set-up in 6.  
**Statement.** First: for every type, finding what its names stand for a second time changes nothing. Second: for every type, written twice side by side, choosing the names to show leaves each variable with the binder it had.  
**Inputs.** Types up to size 9 over three names, with signatures that have type members, modules and holes; 2000 in every run.  
**Exceptions.** Of a path into a module only the module's name is compared, as the comment says.  
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.  

### a type written out is shown as it was written, where it was (test/statics/Test_Statics_Naming.re:1240)
**Step.** New in 3; in 4 the programs got second names for modules and left-out members.  
**Statement.** For every type written in a program: also after every alias in it has been replaced by its definition, it is shown at its place by the names it was written with.  
**Inputs.** Up to 5 declarations of types, families and modules, then a pair of types; quick 3, full 300.  
**Exceptions.** Needless parentheses.  
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.  

### what is shown, read where it is shown, is the type (test/statics/Test_Statics_Naming.re:1269)
### what is shown where nothing is in scope has no name in it (test/statics/Test_Statics_Naming.re:1276)
### A type that is shown reads as it is, or has a tag (test/evaluator/Test_Evaluator_ModuleLaws.re:1847)
### a type in a message, read where the error is, is that type (test/statics/Test_Statics_Naming.re:1551)
**Step.** The third in 1 (in 5 short quick programs); the others in 3, with wider programs in 4.  
**Statement.** For every type shown at a place of a program, in the inspector or in an error message: whoever types the shown text at that place gets the same type. Where nothing is in scope, the text has no name of the program in it.  
**Inputs.** First two: the programs of the law above, with up to 3 more declarations that hide names; quick 3, full 600 and 300. Third: two groups of declarations, the second hiding the first; quick 1, full 100. Fourth: programs with six errors at once; quick 2, full 120.  
**Exceptions.** A text with a tag (`T~1`) cannot be typed; then it is only asked that the tag is needed. The fourth names inserted type variables first, and passes over messages of other forms; the full run asks that all 7 forms were seen.  
**For us.** Readable now: all but the fourth, where the law is lost among the forms of messages | claims more than it checks: no | weak or wrong: no. **The third could go**: it only asks that the text is accepted, which the first and fourth ask more strictly; its rule about tags would move to the first. The second is the first with nothing in scope, and could be one with it.  

### names change no comparison (test/statics/Test_Statics_Naming.re:1286)
### names that are shared change no type (test/statics/Test_Statics_Naming.re:1838)
**Step.** The first in 3, wider programs in 4; the second in 5.  
**Statement.** A type remembers the names it was written with. First: for every two types, whether they are equal or consistent, and what they have in common, is the same with these names forgotten. Second: a type that takes over the names it shares with another is still the same type, and so is what the two have in common.  
**Inputs.** First: two types of a random program; quick 3, full 300. Second: two types of one shape; quick 7, full 300.  
**Exceptions.** Second: types that have nothing in common are only checked for the first half.  
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no. The first draws its two types apart, so most have nothing in common; the generator of the second would serve both.  

### names change no result (test/statics/Test_Statics_Naming.re:1311)
**Step.** New in 3, wider programs in 4.  
**Statement.** For every type of a program: the values `1`, `[true]`, `(1, true)` and `fun x -> x`, passed through `?` and then given that type, come out the same whether or not the types in the running program remember names.  
**Inputs.** As above; quick 3, full 200.  
**Exceptions.** none.  
**For us.** Readable now: yes | claims more than it checks: **yes**: the name says "no result", but no program with a function call, a type argument or a module is run; only casts of four values are | weak or wrong: no.  

### the order in which types come together does not decide the name (test/statics/Test_Statics_Naming.re:1832)
**Step.** New in 5.  
**Statement.** For every 2 to 4 values whose types are the same but named differently: whichever way they are put into one list, the list's type is shown by the same name, with the same note on names that disagree.  
**Inputs.** Six ways (list, `::`, `@`, `if`, `case`, shuffled), up to 7 declarations; quick 2, full 300.  
**Exceptions.** Types with `?` in them are not drawn, and neither the name nor a comment says so; parentheses.  
**For us.** Readable now: yes | claims more than it checks: **yes**, by that exception | weak or wrong: no.  

## 3. Types: equality, meets, normal forms

### signatures are equal if their members mean the same (test/statics/Test_Statics_TypeSites.re:805)
### signatures with holes are consistent if their members are (test/statics/Test_Statics_TypeSites.re:809)
**Step.** New in 1; in 3 and 6 only set-up.  
**Statement.** For every three signatures with members of the same names: two of them are consistent exactly when each member means consistent types, in whatever order the members stand and by whatever names the types are written. What two consistent ones have in common is consistent with both. Without `?` consistent means equal.  
**Inputs.** Three types, two values, a type function and an inner module; the second and third signature differ from the one before in at most one member; quick 4, full 200 each.  
**Exceptions.** none.  
**For us.** Readable now: yes, the model (what a member means) is short | claims more than it checks: no | weak or wrong: no.  

### the remembered consistency answer is the direct one, both ways (test/Test_TypHash.re:176)
**Step.** Older; in 1 signatures are completed first; in 6 a quick and a full run.  
**Statement.** While a program runs, the answer to "do these two types fit?" is remembered. For every two types, in either order: the remembered answer is the one that is found by comparing them.  
**Inputs.** Two small random types, and copies that differ only in where their `?` come from; quick 100, full 500.  
**Exceptions.** none.  
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.  

## 4. The type checker

### Statics leaves no open signature where a type is well formed (test/statics/Test_Statics_Properties.re:21)
**Step.** New in 1.  
**Statement.** The checker completes a signature by finding what the names in it stand for. For every program: no type that the checker records or passes on is a signature that has not been completed.  
**Inputs.** Any expression, mostly with errors; 1000 in every run.  
**Exceptions.** Statements of proof types; places where a signature is a syntax error, which are never drawn; a stack overflow passes (#1622).  
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.  

### Sub-expression recheck under the same expectation preserves type (test/statics/Test_Statics_Properties.re:356)
### Sub-expression synthesis agrees with a fresh run (test/statics/Test_Statics_Properties.re:372, switched off)
**Step.** The first is new in 1, in place of the second, which was switched off before and stays so; in 6 more examples.  
**Statement.** For every part of a program: if the elaborated part is checked again by itself, with the type that was expected of it, it has the type that was recorded for it. The second law says it without the expected type, which is false in known cases.  
**Inputs.** Any expression, mostly with errors; 10,000 in every run.  
**Exceptions.** Labels by themselves and holes with several parts; programs with a constructor twice in one sum (#3034); programs with a labeled value or a type function cast to `?`; a stack overflow passes. Recursive types may be unfolded.  
**For us.** Readable now: no, the exceptions and helpers take 200 lines | claims more than it checks: no, the comments say it all | weak or wrong: no. The second never runs and could go.  

### an edit of a type definition changes no stored type of an item that does not depend on it (test/statics/Test_Statics_TypeSites.re:1092)
**Step.** New in 1; in 3 and 6 only set-up.  
**Statement.** For every program of 4 to 9 definitions: if a type definition is added, removed or replaced, every definition that does not use it, directly or through others, keeps all its recorded types, down to the names in them.  
**Inputs.** Types, type functions, modules and values over few names; quick 4, full 150 (at least 76 with an independent definition after the edit).  
**Exceptions.** none.  
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.  

### short definitions have the type, errors and value of nested functions (test/statics/Test_Statics_FunctionSugar.re:376)
**Step.** New in 6.  
**Statement.** For every definition with its parameters after the name, `let f(x)@<a>(y) = e`, and the same with nested functions: both programs have the same type and the same errors, and without errors the same value.  
**Inputs.** `let` and `module`, in a program or in a module, with type parameters twice or in another order, and a call; quick 10, full 100.  
**Exceptions.** Where an error stands is not compared, as the two forms put it at different places.  
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.  

### a program means what it does with its quantifiers written out (test/Test_ImplicitQuantificationLaws.re:1619)
### an ill-typed program has the errors it has with its quantifiers written out (test/Test_ImplicitQuantificationLaws.re:1633)
**Step.** Older; the programs changed with the shared generator in 1; smaller quick programs in 6.  
**Statement.** For every program with type quantifiers left out, and the same with them written: without errors, both are accepted, each name has the same type, and the results are equal; with errors, both have the same errors and results.  
**Inputs.** Random programs written in both ways; quick 2, full 1000 each.  
**Exceptions.** none.  
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.  

### quantifiers are inserted only where they are left out (test/Test_ImplicitQuantificationLaws.re:1645)
**Step.** As the two above.  
**Statement.** For every such pair of programs: at least one quantifier is inserted into the one, and none into the other.  
**Inputs.** As above; quick 2, full 1000.  
**Exceptions.** none.  
**For us.** Readable now: yes | claims more than it checks: **yes**: it does not look where a quantifier is inserted | weak or wrong: no: one at a wrong place that matters changes a type, and the first law above fails.  

### hiding what quantification inserted gives back the program (test/Test_ImplicitQuantificationLaws.re:1743)
**Step.** As above; the quick run has 5 programs in 6.  
**Statement.** For every definition of a program: the inserted quantifiers can be taken out again and leave exactly what was written, and inserting twice is inserting once.  
**Inputs.** As above; quick 5, full 1000.  
**Exceptions.** none.  
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.  

### What is taken from a parameter is one error, however the parameter is written (test/statics/Test_Statics_Kinds.re:820)
**Step.** Older; in 1 a module's type in place of a value member, other recursive programs, and a second kind of error is allowed; fewer quick cases in 6.  
**Statement.** For every type that takes a part out of a type parameter, such as `p.a`: there is exactly one error, whatever tuples, modules or type functions the parameter is wrapped in and taken out of again, and the check ends within a bounded number of steps.  
**Inputs.** Up to 3 of 10 wrappings inside and outside, 5 programs around; quick 12, full 1000.  
**Exceptions.** The error may be "not a tuple" or "no such member".  
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.  

## 5. Elaboration

### Elaboration preserves type: programs that run (test/statics/Test_Statics_Properties.re:140)
### Elaboration preserves type: any expressions (test/statics/Test_Statics_Properties.re:150)
**Step.** Older; in 1 modules whose member has the name of its value's label are no longer left out of the first; smaller quick programs. The second only got the wider set-up.  
**Statement.** For every program: the elaborated program has a type that is consistent with the type of the program.  
**Inputs.** Random running programs; quick 2, full 1000. Any expression; quick 30, full 1000.  
**Exceptions.** Consistent, not equal, as either may know less; the comment gives examples.  
**For us.** Readable now: yes | claims more than it checks: "preserves" is only "stays consistent", which the comment says, so no | weak or wrong: no: an elaboration that forgets a type passes here, but not in the next law, nor for modules in "module elaboration retains the full manifest interface" (same file).  

### an elaboration has its type (test/statics/Test_Statics_ElabTypes.re:1868)
**Step.** Older; since 1 and 2 the check knows modules and members that a signature leaves out, since 6 readonly and hidden types. The random programs themselves did not change.  
**Statement.** For every program: each part of the elaborated program has, read from the part alone, the type that the checker recorded, or a more exact one; and so has the value it evaluates to.  
**Inputs.** Up to a few type definitions and two values used by an expression; quick 1, full 3000.  
**Exceptions.** Forms that do not say their own type (free constructors, unparsed terms, theorems); readonly and hidden types count as their definitions.  
**For us.** Readable now: no, "read from the part alone" is a second type checker of 500 lines | claims more than it checks: no | weak or wrong: no. The random programs have no modules; the documentation's programs and a table do that.  

## 6. Evaluation

### Random programs are well typed and end (test/Test_Programs.re:13)
**Step.** Older; in 1 modules may again have a member of the name of its value's label; signatures in the programs.  
**Statement.** Every program of the shared generator of running programs has no error and ends within 100,000 steps.  
**Inputs.** Quick 2 small ones, full 500 (at least 250 of more than 20 steps, at least 10 with a quantifier left out).  
**Exceptions.** none.  
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no. It guards the generator that eight files use.  

### Evaluator and stepper are consistent: programs that run (test/evaluator/Test_Evaluator_Properties.re:343)
### Evaluator and stepper are consistent: any expressions (test/evaluator/Test_Evaluator_Properties.re:346)
### Whichever offered step is taken, the result is the evaluator's: programs that run (test/evaluator/Test_Evaluator_Properties.re:351)
### Whichever offered step is taken, the result is the evaluator's: any expressions (test/evaluator/Test_Evaluator_Properties.re:354)
**Step.** Older; in 1 modules may again have a member of the name of its value's label, and proof statements count as parts that are not run.  
**Statement.** For every program: evaluating it at once and stepping through it to the end give the same result; also if at each point any of the offered steps is taken.  
**Inputs.** Random running programs, and any expression of size 10; quick 1, 30, 1 and 40, full 600, 10,000, 600 and 10,000 (at least 100 compared).  
**Exceptions.** Programs of more than 300 steps, where in the first two laws both must be too long. In the last two, parts that are never run (function bodies, branches not taken) are not compared. Casts that are left are run first.  
**For us.** Readable now: yes, but the rules for "too long" are 60 lines | claims more than it checks: no | weak or wrong: no.  

### A branch cast to a type alias gives the branch's value (test/evaluator/Test_Evaluator_Properties.re:674)
**Step.** Older; in 1 one exception less, quick 2 in place of 10.  
**Statement.** For every value v of a type with an alias in it: if v is held at type `?` and is one branch of an `if` whose other branch has that type, the result is v.  
**Inputs.** Random types and values, with types of modules; quick 2, full 300 (at least 100 compared).  
**Exceptions.** Values that keep a cast when evaluated alone; no left-out quantifiers.  
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.  

### A program without errors and unknown types never gets stuck (test/evaluator/Test_TypeSafety.re:597)
**Step.** Older; in 1 all exceptions for modules went (90 lines); in 6 a cast to a signature that hides a type or a member is allowed for.  
**Statement.** For every program without errors, `?` or holes: each step has the program's type or a more exact one, no cast is between types that cannot agree, and the result is a value of that type.  
**Inputs.** Random running programs, half with quotations, each also with 20 edits that mostly put a wrong value somewhere; quick 1 small one, full 80 (at least 20 programs and 50 edits compared).  
**Exceptions.** One known fault, `option_bind` with a cast; programs that are too long; an edited program is evaluated but not stepped.  
**For us.** Readable now: yes; it is the soundness theorem | claims more than it checks: no | weak or wrong: no.  

### a value beside one that may be lifted (test/evaluator/Test_Evaluator_ListTypes.re:1112)
### casts of random constructors (test/evaluator/Test_Evaluator_ListTypes.re:1126)
**Step.** Older; in 6 the first got a third of its programs in which a value goes through `?` three times, and the second declares its types once for all casts.  
**Statement.** First: for every constructor's value cast several times between sums, what happens to one constructor's argument does not depend on what the argument of another constructor is. Second: for every constructor's value and type, casting it in one go gives what casting it part by part gives.  
**Inputs.** Two or more sums with a recursive type; quick 6, full 1000. Random sums, three target types; quick 5, full 2000.  
**Exceptions.** First: the types in a failed cast around the whole. Second: the types that constructors carry.  
**For us.** Readable now: no: the names do not say the law, and the first needs the comment | claims more than it checks: no | weak or wrong: no.  

## 7. Modules and signatures

### A path means the same in a program, a module, a signature and a type's expression (test/evaluator/Test_Evaluator_ModuleLaws.re:1831)
**Step.** New in 1.  
**Statement.** For every list of declarations of modules and types and every path into it, such as `M.T`: the path means the same type whether the declarations stand in a program, in a module, in a signature or in the expression of a proof type.  
**Inputs.** 2 to 5 declarations of `M`, `A`, `B`, among them `module M = M`, below an outer `M`; what a path means is seen by which of five values it accepts; quick 1, full 100 (at least 20 where it is a type).  
**Exceptions.** The signature is left out if two declarations have one name.  
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.  

### A type declaration is reported the same in a program, a module and a signature (test/evaluator/Test_Evaluator_ModuleLaws.re:1839)
**Step.** New in 1.  
**Statement.** For every list of declarations, right or wrong: the errors, and the warnings about types, have the same texts in a program, in a module and in a signature. Also: a signature, as it is shown, never uses a member before it declares it.  
**Inputs.** As above, also with redeclared base types, wrong numbers of parameters and unbound names; quick 10, full 1000 (at least 500 with something to report).  
**Exceptions.** Warnings about value names; signatures that declare a name twice; the places of the errors.  
**For us.** Readable now: yes, but the second sentence is another law and should have a name of its own | claims more than it checks: no | weak or wrong: no.  

### What a name stands for is what it is bound to (test/statics/Test_Statics_ModuleNames.re:403)
### A type of a module from a tuple is never taken for another (test/statics/Test_Statics_ModuleNames.re:449)
**Step.** New in 4.  
**Statement.** A tuple with modules in it is taken apart by a pattern. First: for every name in the pattern, if the checker notes that it is another name for a module, then it is that module when the program runs; and if it notes nothing, it is none of the named modules. Second: a value given the type of one of these modules and used as a number or a text either has an error or gives a finished value.  
**Inputs.** Tuples nested once, labels left out, added or in another order, taken apart by `let`, `case` or in a module; quick 3 and 2, full 300 and 100.  
**Exceptions.** First: bindings with errors. Second: programs with errors pass, but at least 30 must have none.  
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.  

### A module checked at a signature and at a name for it is the same (test/statics/Test_ModuleDesign.re:2590)
**Step.** Older; in 1 also at a use of the module and with the signature inside other modules, and a right module must have no error.  
**Statement.** For every module and signature: whether the signature is written out, or named, or named through another name, or found in a module, the program has the same value and the same errors. A module that fits has no error.  
**Inputs.** Signatures of 1 to 4 members, nested once; modules that fit or have one of six kinds of fault, items in another order; quick 2, full 1000.  
**Exceptions.** Types defined by themselves; only the kinds of errors are compared, not their texts.  
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.  

### Each fault of a module is one error, at the member, in any order (test/statics/Test_ModuleDesign.re:3114)
**Step.** Older; in 1 members of unknown type and types declared twice were set aside; in 2 members that the signature does not list stopped being faults.  
**Statement.** For every module with faults: each value or module of the wrong type has one error at it, each module that lacks members has one error, and no other term has an error; the order of the items does not matter.  
**Inputs.** As above; quick 20, full 1000.  
**Exceptions.** Errors on types are not looked at. Where a type member is itself wrong, the errors that follow from it may all be there or all be missing. Types declared twice or by themselves.  
**For us.** Readable now: no: the list of the expected errors is computed by 100 lines, which are the law | claims more than it checks: **yes**: a wrong type member is one of the faults that are drawn, and nobody looks for its error; the comment (line 3074) explains this by "a module's types are not compared with the signature's yet", which is no longer true | weak or wrong: no: that this error is there is asked by cases in test/statics/Test_Statics_Modules.re (909, 1579, 1590).  

### A module in a recursive function has the type and errors it has alone (test/statics/Test_ModuleDesign.re:3159)
**Step.** Older; in 1 and 6 only the programs of the law above.  
**Statement.** For every such program: put into a function that calls itself, it has the same type and the same errors as alone.  
**Inputs.** As above; quick 7, full 1000.  
**Exceptions.** Errors on types are dropped, by the same outdated reason.  
**For us.** Readable now: yes | claims more than it checks: **yes**: "errors" are not those on types | weak or wrong: **weak**: such a function is checked in several passes, and if a pass lost or doubled the error of a wrong type member (`type T = Bool` where the signature has Int), this law would pass, and I found no other test of it. Here the errors on types could simply be compared, as both sides are computed.  

### A `module` line is read as the `let` line of its name and type (test/statics/Test_ModuleDesign.re:2853)
**Step.** Older; in 1 the wider modules, in 6 fewer quick cases.  
**Statement.** For every module: writing `let x = …` for `module X = …` inside it changes neither the value nor the errors.  
**Inputs.** As above; quick 8, full 1000.  
**Exceptions.** Capital letters and one way to write a type are made the same before comparing.  
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.  

### A module by a second name is the same module (test/statics/Test_ModuleDesign.re:2813)
### Replacing a module alias preserves the type and value (test/statics/Test_HiddenTypesDesign.re:1019)
### A second name inside a call preserves the type and result (test/statics/Test_ModuleCallsDesign.re:1191)
**Step.** The first in 4, in 6 also with names that leave their scope or pass through a module; the others in 6.  
**Statement.** For every module A and B = A: a value taken from the one and used at a type of the other is accepted and gives what it gives if only one name is used. The second says it of a module with a hidden type, the third of A and B as arguments of a function that makes modules.  
**Inputs.** First: right modules of the generator above, three names, five places of use; quick 1, full 1000. Second: quick 2, full 100. Third: quick 1, full 40.  
**Exceptions.** First: types declared twice or by themselves.  
**For us.** Readable now: the last two yes; the first also has a law on the error that a value gives once B's name is hidden, which should have its own name | claims more than it checks: no | weak or wrong: no. One law for three kinds of modules; the second could go if the first drew hidden types.  

## 8. Modules as they run

### A module's members are what a model says, at each step (test/evaluator/Test_Evaluator_ModuleLaws.re:1791)
**Step.** New in 1.  
**Statement.** For every program with a module: it has no error, neither at the start nor after any step, and both evaluating and stepping end with the member values that the rules of scoping predict.  
**Inputs.** Values, functions, types and nested modules over few names that hide each other; quick 1, full 100.  
**Exceptions.** One variable is left unbound on purpose, and its error does not count; more than 500 steps fail.  
**For us.** Readable now: yes, with the model of scoping beside it | claims more than it checks: **yes**, a little: the members are compared at the end, not at each step | weak or wrong: no.  

### A module's value reads back as it is printed (test/evaluator/Test_Evaluator_ModuleLaws.re:1799)
**Step.** New in 1.  
**Statement.** For every module: if the print of its value is put in its place, the program has no error and the members have the same values.  
**Inputs.** As above; quick 2, full 100.  
**Exceptions.** Values with a member that had to be renamed, which no text can say.  
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.  

### A module cast through ? goes through where it fits (test/evaluator/Test_Evaluator_ModuleLaws.re:1807)
**Step.** New in 1.  
**Statement.** For every module m and signature S: `(m : ?) : S` gives the module with just the members of S if m has all of them and its types are those of S; otherwise the cast stays. The same holds if a member is asked for, and evaluating and stepping agree.  
**Inputs.** Up to 3 values and 2 types, Int and Bool, perhaps a hole among the items; quick 5, full 200.  
**Exceptions.** A value of a wrong type fits; its own cast then fails inside. A member before a hole does not count, as the hole may hide it.  
**For us.** Readable now: no: when a module fits stands in the middle of a 90-line check, and should be a definition | claims more than it checks: no | weak or wrong: no.  

### What a program gives around a hole item, it gives with any item there (test/evaluator/Test_Evaluator_ModuleLaws.re:1815)
### A program gives around a hole that an item binds what it gives around a hole item, or waits (test/evaluator/Test_Evaluator_ModuleLaws.re:1878)
**Step.** New in 1; in 5 the second got short quick programs, and only programs that were compared count.  
**Statement.** First: for every program with a hole among a module's items that has a finished result: with any item in the hole's place it has the same result. Second: an item that binds a hole, such as `let ? = 20` or `type (?) = Int`, gives what a hole gives, or, for a `let` or `module`, a result that waits.  
**Inputs.** Up to 2 items on each side of the hole, 28 ways through types, 9 uses, 8 items to fill in; quick 5 and 1, full 300 and 100 (at least 100 comparisons each).  
**Exceptions.** Fillings with errors; results that still contain a `?`, `:` or `.` count as waiting.  
**For us.** Readable now: the first yes; the second no, three laws in one | claims more than it checks: no | weak or wrong: no.  

### A module without a hole gives through ? what it gives directly (test/evaluator/Test_Evaluator_ModuleLaws.re:1870)
**Step.** New in 1.  
**Statement.** For every module without a hole and every use of it that has no error: if the module is first passed through `?`, the use still has no error and the same result.  
**Inputs.** As above without the hole; quick 5, full 300 (at least 40 comparisons).  
**Exceptions.** Uses that are errors anyway.  
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.  

### A module that gets stuck evaluates as it steps (test/evaluator/Test_Evaluator_ModuleLaws.re:1823)
**Step.** New in 1.  
**Statement.** For every program with a module that may have to wait for a hole: evaluating and stepping give the same result.  
**Inputs.** 1 to 5 items with holes, patterns that wait, proofs and modules, in 7 surroundings; quick 5, full 300 (at least 100 without error).  
**Exceptions.** Programs with errors.  
**For us.** Readable now: yes | claims more than it checks: no: the comment says "may be stuck" | weak or wrong: no. It is "Evaluator and stepper are consistent" (part 6) on chosen programs.  

### Members that a signature leaves out change nothing, and are an error where it is not written (test/evaluator/Test_Evaluator_ModuleLaws.re:1856)
**Step.** New in 2.  
**Statement.** For every module with members that a signature does not list: where the module or the signature is written at the use, the program gives what it gives without these members; where the module only comes by its name to a place with that signature, there is an error.  
**Inputs.** Modules of 1 to 5 items, nested once; 20 places of the first kind, 6 of the second; quick 1, full 150 (at least 300 comparisons).  
**Exceptions.** The order of types and values in the shown result; any error counts.  
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.  

## 9. Hidden types, private members, calls in paths

### Changing a private representation preserves outside errors (test/statics/Test_HiddenTypesDesign.re:955)
**Step.** New in 6.  
**Statement.** For every module with a hidden type, defined once as Int and once as Bool: a user who adds 1 to a value of it, or mixes values of two such modules, gets the same error messages in both cases.  
**Inputs.** Modules with up to two names, the type perhaps in a list; quick 1, full 100.  
**Exceptions.** none.  
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.  

### Showing a hidden definition preserves the result (test/statics/Test_HiddenTypesDesign.re:1013)
### Exposing the representation preserves an accepted call (test/statics/Test_ModuleCallsDesign.re:1260)
**Step.** New in 6.  
**Statement.** For every accepted program with a hidden type: if the signature shows the definition instead, the program is still accepted and gives the same value. The second says it of modules that a function makes.  
**Inputs.** The programs of the laws on second names (part 7); quick 2 and 1, full 100 and 40.  
**Exceptions.** none.  
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no. One law for two kinds of programs.  

### Every use of a module without holes has a known type (test/statics/Test_HiddenTypesDesign.re:978)
**Step.** New in 6.  
**Statement.** For every such program: no variable, constructor or member has a type with `?` in it. Also: if a second module hides the name of the first, a value of the first outside has exactly one error, that the first is not in scope.  
**Inputs.** As above; quick 2, full 100.  
**Exceptions.** Other forms of expressions are not looked at.  
**For us.** Readable now: no: two unrelated laws under one name | claims more than it checks: no | weak or wrong: no.  

### A hidden type requires the declared number of parameters (test/statics/Test_HiddenTypesDesign.re:1072)
### A hidden member is checked in either declaration order (test/statics/Test_HiddenTypesDesign.re:1077)
**Step.** New in 6.  
**Statement.** First: a module whose type has another number of parameters than the signature declares has exactly one error. Second: a value that does not have the module's own hidden type has exactly one error, whether it stands before or after the type.  
**Inputs.** Drawn at random, but there are only 12 and 4 different programs; quick 6, full 100.  
**Exceptions.** none.  
**For us.** Readable now: yes, but both should be tables of cases | claims more than it checks: no | weak or wrong: the first is **weak**: any one error will do, so a message that calls the type missing instead of naming the parameters would pass, and I found no case that asks for the message. For the second there is one (same file, line 83).  

### Different argument modules give distinct hidden types (test/statics/Test_ModuleCallsDesign.re:1196)
**Step.** New in 6.  
**Statement.** For every function f that makes a module with a hidden type, and two modules A and D: a value of `f(A)` used in `f(D)` has exactly the error that the two types differ, even if A and D are equal; with A twice it runs.  
**Inputs.** f as a `let` or `module`, with parameters after its name or a nested function, with type parameters or not; quick 1, full 40.  
**Exceptions.** none.  
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.  

### Every accepted call path has the type recorded by statics (test/statics/Test_ModuleCallsDesign.re:1208)
**Step.** New in 6.  
**Statement.** The type of an expression like `f(A).x` can be found from the expression and the names in scope. For every such expression in an accepted program, also inside types: it is the type that the checker recorded.  
**Inputs.** As above; quick 4, full 40.  
**Exceptions.** Expressions with an error.  
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.  

### removing readonly preserves the client value (test/statics/Test_PrivateTypesDesign.re:919)
### making private lets public preserves the client value and type (test/statics/Test_PrivateTypesDesign.re:921)
**Step.** New in 6.  
**Statement.** For every accepted user of a module with a readonly type and a private helper: without the word `readonly`, or without the word `private`, the program is still accepted and gives the same value.  
**Inputs.** With or without type parameter, signature, second name; modules and functions that make them; quick 2, full 80.  
**Exceptions.** none.  
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.  

### a visible pair can name its readonly sibling (test/statics/Test_PrivateTypesDesign.re:784)
### a second member preserves constructor coverage (test/statics/Test_PrivateTypesDesign.re:810)
**Step.** New in 6.  
**Statement.** For every module with a readonly type T: a user who takes a pair with a T apart gets the same value whether the module calls the pair's type `P` or writes it out.  
**Inputs.** 60 programs in all, by `let` with a signature and by `case` without; quick 1, full 40.  
**Exceptions.** none.  
**For us.** Readable now: yes, but neither name says the law | claims more than it checks: no | weak or wrong: no. One law twice; one could go.  

### constructor parameters require the same coverage (test/statics/Test_PrivateTypesDesign.re:832)
**Step.** New in 6.  
**Statement.** A function that takes only one constructor of a type with two has exactly one error, "not exhaustive", whether the type is readonly or not.  
**Inputs.** As above; quick 1, full 40.  
**Exceptions.** none.  
**For us.** Readable now: yes; it is one program with other names, so a case would do | claims more than it checks: no | weak or wrong: no.  

### an integer payload permits equality on a value / its module / a containing module (test/statics/Test_PrivateTypesDesign.re:875, 3 laws)
### functions in a payload preclude equality on a value / its module / a containing module (test/statics/Test_PrivateTypesDesign.re:880, 3 laws)
### an inferred interface omits both modules' helpers (test/statics/Test_PrivateTypesDesign.re:887)
**Step.** New in 6.  
**Statement.** For every value of a readonly type, and every module with one: comparing it with itself gives what it gives without `readonly`, and is an error in both cases if there is a function in it. Two modules that differ only in a private member compare as they do when a signature leaves that member out.  
**Inputs.** As above; quick 1, full 40 each.  
**Exceptions.** none.  
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no: that equal modules are equal is asked in test/evaluator/Test_Evaluator_Modules.re:1063.  

## 10. Incremental work and the editor

### what runs again after an edit is what reads it, a module like a number (test/evaluator/Test_Evaluator_Incremental.re:4326)
**Step.** New in 1.  
**Statement.** For every program of 1 to 6 numbers and modules that use earlier ones: if the first number is edited, exactly the definitions that use it, directly or through others, are evaluated again.  
**Inputs.** Three forms of definitions; quick 7, full 500.  
**Exceptions.** Using one member of a module counts as using all of it.  
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no. The results are compared by the next laws.  

### Incremental eval agrees with fresh eval after each of a few edits: programs that run (test/evaluator/Test_Evaluator_IncrTypes.re:449)
### Incremental eval agrees with fresh eval after each of a few edits: with shadowing and stuck parts (test/evaluator/Test_Evaluator_IncrTypes.re:460)
### Incremental eval agrees with fresh eval after each of a few edits: with types of modules (test/evaluator/Test_Evaluator_IncrTypes.re:472)
### Incremental eval agrees with fresh eval after each of a few edits: any expressions (test/evaluator/Test_Evaluator_IncrTypes.re:480)
**Step.** Older; in 1 an edit that breaks a signature and the check of stored entries for types of modules; in 6 edits of private and readonly.  
**Statement.** For every program and 1 to 4 edits, one after another: evaluating with what the last run has stored gives the same result, tests and probe samples as evaluating from nothing.  
**Inputs.** Quick 1, 1, 1 and 10; full 400, 400, 400 and 2000. Probes may be moved between the runs.  
**Exceptions.** Programs that do not end within 100,000 steps.  
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.  

### An entry is of the program's expression: random programs (test/evaluator/Test_Evaluator_ProgramEntries.re:38)
### An entry is of the program's expression: random expressions (test/evaluator/Test_Evaluator_ProgramEntries.re:49)
**Step.** Older; in 1 types of modules are no longer left out and a pinned fault became a plain case; smaller quick programs in 6.  
**Statement.** For every program: each result that is stored for reuse belongs to an expression that the program really has at that place.  
**Inputs.** Random running programs; quick 3, full 500. Any expression; quick 60, full 1000.  
**Exceptions.** none.  
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.  

### Every short edit of an unfinished form has a term (test/Test_Editing.re:3720)
**Step.** Older; in 6 split into a quick and a full run.  
**Statement.** For every unfinished form, such as `let x =`, and every 1 to 4 keys pressed in it: after each key the editor can still turn the text into a program without failing.  
**Inputs.** Eight keys (letters, `+`, space, delete, moves), any place; quick 8, full 40.  
**Exceptions.** A key that does nothing is skipped.  
**For us.** Readable now: yes | claims more than it checks: no | weak or wrong: no.  

### reads as the text read whole (test/Test_TypingOrder.re:1515)
### read as the text read whole (test/Test_TypingOrder.re:2700)
### leave no stale molds or holes (test/Test_TypingOrder.re:2368)
**Step.** Older; in 1 one exception went and modules got holes; in 6 the texts have calls in paths, private and readonly items, abstract types and items with parameters.  
**Statement.** First: for every program text cut into two or three pieces, typed or pasted in any order, the editor has the same program as when the text is typed from left to right. Second: the same after one word is changed and changed back. Third: after any edits, every piece has the shape, and every hole the place, that its neighbours ask for.  
**Inputs.** Random texts of all forms; quick 5, 2 and 4, full 2000, 3000 and 6000.  
**Exceptions.** First: a list of known exceptions, each with examples. Second: a word that takes another's closing word while it is a keyword.  
**For us.** Readable now: the first two yes with new names; "reads as the text read whole" does not say what is done to the text | claims more than it checks: no | weak or wrong: no.  

## 11. Laws that the steps only touch

What these laws say did not change. All are readable and none claims more than it checks, as far as I read them: I read their statements, but not all of their helpers. The first table has the laws whose number of cases or whose generator changed, the second those where only the call of the printer or the name of a constructor did.

| Law (file:line) | What changed | Statement |
|---|---|---|
| with a selection, an arrow or end of line only collapses it (test/Test_ArrowEscape.re:94) | 6: quick 12, was 40 | For every selection, these keys drop the selection and change nothing else. |
| edits keep the caret in a token, and delete what is selected or next (test/Test_SelectionEdits.re:114) | 6: quick 10, was 100 | After any edits, the caret is at a real place, and a deletion removes just the selection or the next character. |
| A type shown is the type down to each `…`, short, cut once, and no different from itself (test/Test_NestedTypes.re:752) | 6: quick 10, was 50 | A long type is shown short, and is right in all that is not cut away. |
| Every value of an arm marked redundant has an earlier arm (test/Test_CoverageLaws.re:343) | 6: quick 200, was 500 | If a `case` arm is called redundant, each value it takes is taken by an arm before it. |
| Nor where two holes at one place are one hole (not counted: a fixed list) (test/Test_LabeledTuple.re:391) | 6: every 47th pair, was every 23rd | Filling label holes in two tuples does not change whether they fit. |
| through a chain of names, 2 laws (test/statics/Test_Statics_AliasConstructors.re:281, :287) | 6: quick 4, was 8 | A sum type named through aliases and modules gives the same errors as named directly; if the chain leads to no sum, those of naming none. |
| A literal is refused exactly if its labels do not fit; So is a pattern; The same value with a name is accepted (test/evaluator/Test_LabeledLiteral.re:396, :401, :444) | 6: quick 20, was 75 | A tuple written where a labeled one is expected has an error exactly if its labels do not fit; by a name for it, it is accepted. |
| A constructor gives the same where its type is expected and where a label is around it (test/evaluator/Test_LabelSoundness.re:2566) | 6: quick 3, was 8 | A label around the expected type changes no result. |
| It is the same applied where it is written and by a name (test/evaluator/Test_LabelSoundness.re:2702) | 6: quick 5, was 15 | A function given some of its arguments gives the same with or without a name for it. |
| Nor does one for a list of tuples (test/evaluator/Test_LabelSoundness.re:2746) | 6: quick 4, was 7 | A redundant arm on a list of tuples is never taken. |
| Nor what those in a sum type are filled with (test/evaluator/Test_LabelSoundness.re:2797) | 6: quick 2, was 4 | What a label hole in a sum type is filled with changes no result. |
| lists and casts, 9 laws (test/evaluator/Test_Evaluator_ListTypes.re:1084, 1091, 1098, 1105, 1119, 1133, 1141, 1150, 1157) | 6: quick 2 to 15, was 8 to 40 | A list has the type it is cast to after each step (:1133, :1141, :1150, :1157); several casts are the casts one by one (:1091), leave no needless ones (:1084), end (:1098), and give the same through a type variable (:1119) or inside a constructor (:1105). |
| Checking a term again changes no literal and no operator, 2 laws (test/evaluator/Test_Evaluator_Properties.re:817, :834) | 6: quick 24, was 40; more forms | Whether a number is an Int or a Float is decided once and never again, also after each step. |
| Remembering comparisons does not change an answer (test/evaluator/Test_Evaluator_Incremental.re:2613) | 6: quick 36, was 200; more forms | Two parts of two programs are equal with remembered answers exactly when they are without. |
| kinds, 3 laws (test/statics/Test_Statics_Kinds.re:542, :642, :697) | 1, 6: quick 10, 6, 16, was 50, 30, 50 | A type made with a number of parameters is found to have it (:542); one mistake in it gives one error and no others (:642); what is recorded is right, and wrong parts become `?` (:697). |
| every use of a variable has the type its binder records; a pass for the type alone gives the full pass's type (test/statics/Test_Statics_Let.re:163, :422) | 6: quick 4, was 30 and 25 | As the names say; the first for recursive functions, the second for programs with labels. |
| equality of types, 11 laws (test/statics/Test_Statics_TypeEquality.re:1111, :1194, :1290) | 6: quick 7, 2 and 3 for three of them, was 21, 4 and 20 | For two types with parameters: they fit each other exactly if a slow comparison finds no difference, in either order, for nine kinds of types (:1111). Equal as written is equal, and equal types fit (:1194). Knowing less of a type does not make two that fit differ (:1290). |
| the two parsers, 2 laws (test/Test_Menhir.re:359, :386) | 6: more forms | Every program is read alike by Menhir and the editor; every print is read by Menhir as what was printed. |
| Elaboration does not crash on any form (test/Test_Elaboration.re:1296); No type in an elaborated term names an alias, of every form (:1876) | 6: more forms | As the names say. |
| segment fixpoint, 2 laws (test/Test_ExpToSegment.re:3629, :3655) | 6: more forms | Reading the print of a program and printing it again gives the same pieces, also with other spaces. |
| Map annotation to something and back (test/Test_Grammar.re:5); parser-canonical exp text round-trips (test/Test_TextRoundtrip.re:220); random texts (test/Test_ParserAgreement.re:272) | 6: more forms | Replacing the notes on a term and putting them back changes nothing; a text that was printed is printed the same again; the fast parser reads what the slow one reads. |
| reading in pieces, 8 laws (test/Test_ParserPieces.re:643 to :708) | 6: more forms | A text that is read in pieces, cut anywhere, is read as the text at once. |
| a program reads back as itself (test/Test_RoundtripFuzz.re:1233) | 6: two more programs with parameters after the name | A printed program is read as that program. |

| File | Laws, by line | Statement |
|---|---|---|
| test/evaluator/Test_LabelSoundness.re | the 32 others from :2522 to :2848 | Labeled tuples: a program gives a value of its type or shows why not, and the same with some types made `?`, with type parameters, in part and then the rest, and with label holes filled. |
| test/Test_Abbreviate.re | 18: :1026, :1405, :1409, :1437, :1443, :1459, :1464, :1699, :1981, :2032, :2064, :2188, :2448, :2503, :2520, :2525, :2533, :2549 | A value shown in little room fits it, shows more with more room, never shows a number's size wrongly, and with enough room is whole. |
| test/Test_CoverageLaws.re | :309, :320, :334, :357 | A complete `case` has an arm for every value; an example of a missing case has none. |
| test/Test_Typ.re | :1917, :1989 (2), :2025 | Renamed or tagged names mean what they did; a type does not differ from itself. |
| test/Test_TypToSegment.re | :552, :572, :599, :633 | The parts of a type that are marked as found at run time are those that differ from the written type. |
| test/Test_ExpToSegment.re | :3997, :4905, :5967, :6018, :6141 | Special prints read back: floats, negative numbers, unfinished operands, annotated binders. The last draws from 18 programs and could be a table. |
| test/statics/Test_Statics_Properties.re | :6, :454 (switched off), :484, :855 | The checker does not crash; every elaborated part belongs to a written one; type names are resolved; unknown constructors have an error. |
| test/evaluator/Test_Evaluator_Properties.re | :10, :510 | The evaluator does not crash; `let x : T = e in x` gives what `e : T` gives. |
| test/Test_RoundtripFuzz.re | :254, :286, :1311 | After any edits, labels are read as labels, and completing and reading back agree. |
| test/Test_Atom.re, test/Test_Builtins_Float.re | :94, :110; :466 | A float's text reads back as the float and is as short as can be. |
| eight files | test/Test_Elaboration.re:1290, :1870; test/Test_TypForms.re:1025; test/Test_MakeTerm.re:157; test/Test_FastParse.re:207; test/Test_Derivation.re:752; test/Test_ExplainThis.re:26; test/evaluator/Test_Evaluator_Casts.re:697; test/evaluator/Test_Evaluator_Incremental.re:288 | Elaboration does not crash and leaves no alias; with room a type is shown whole; parsing reuses the right parts; a text read at once is that text; a copy has the same text; explaining does not crash; casts agree with a reference; adding up tests in any grouping gives the same. |

