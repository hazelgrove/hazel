# What we are going to have: the laws of the open pull requests

## In short

**112 laws; 94 can be read in a minute, 18 cannot.** A law with a quick and a slow run, or one that several pull requests change, counts once. The worst:

1. **Reading in pieces** (`test/Test_ParserPieces.re`, six laws): a reader that loses the spaces that holes stand for at every cut passes them, at #2888 and at #3649. Planted.
2. **Progress and preservation for all programs** (`test/evaluator/Test_TypeSafety.re:517`, in work) is to replace the law for complete programs and accepts what that one forbids: a failed conversion in a program without errors. Planted.
3. **Pasting reads as a file** (`test/Test_TypingOrder.re`): from #2884 on 9 of 10 cases are not compared; it was 4 of 10. Counted.

Next: broken programs read back (`test/Test_ReadBack.re:161`), where 45 % are asked little more than not to fail; and one edit (`Test_TypingOrder.re:2021`), 1,620 of 6,000 compared.

## How to read this

Written from the code of each pull request at its head, not from names or comments. A law is what goes to `QuickAndSlow.law` or `QCheck.Test.make`, also through a helper. Unless said otherwise, `QuickAndSlow.law` runs `quick` cases in the quick suite and `count` in the full one, of larger programs where there are `slow_cases`.

Two things hold for all of them. The cases that a law assumes away (`QCheck.assume`) are not limited: QCheck only warns if nearly all are. And the numbers that a law reports of its "aims" bind only where the aim has a `minimum`; without one it is information.

"Planted": the fault was put into the code of that pull request and the law was run. "By reading": it was not tried.

Read on Dec 27, 2026: #2888 at 7532161508, #2884 at f6f67ace6b, #2903 at 1e9c50bc8b, #3649 at e3c2f9d77f, looked at again at c3cd5b5c6b. The pull requests go on, so line numbers may have moved by a little.

## #2888 Give the same program the same meaning however it was typed

29 laws: 18 in `test/Test_TypingOrder.re` (all new; `TO` below) and 11 beside it that change. 21 can be read in a minute, 8 cannot. The 4 laws of `test/statics/Test_ModuleDesign.re`, whose texts change a little, are with the reader of the modules.
Words. *Read whole*: the text read from left to right in one go. *The same code*: the same tokens, read as the same forms and sorts, with the same spaces and projectors; ids are never compared, and where a hole stands among spaces is not either.

### Typing and reading

#### reads as the text read whole (TO:832)
**Statement.** For every program text, however it is cut into two or three pieces and in whatever order these are typed or pasted, each at its place: the result is the same code, and the same term, as the text read whole. It still is after one character is deleted and typed again.
**Inputs.** Random programs from every form of the syntax, up to size 3 (5 cases) or 5 (2,000 in the full tests).
**Exceptions.** Five families, listed with pinned examples at TO:680: a literal such as `()` entered in two parts; a keyword typed before the place that gives it its form; a delimiter that another form takes; `typ` typed before `fun`; a definition with `in` as an item of a module. A case so excused is not retyped. No cut inside quotes. 63 of 2,000 were excused; no limit is set.
**For us.** readable now: no, it is spread over `check`, `difference`, `holes_first`, `displaced` and five `covers`; `typed_in_any_order(case)`, `same_code_as_read_whole(text, z)` and `is_known_exception(case)` would do | claims more: no | weak: yes, an exception applies if *some* token of the case changed its owner (TO:554), so another mistake in the same case is excused with it.

#### read as the text read whole (TO:2353)
**Statement.** For every program in which one word or delimiter is changed into another by Backspace and typing: it is the same code as the changed text read whole, and when the word is changed back, the same code as the first text.
**Inputs.** Random programs of size up to 4 (3 cases) or 6 (3,000); half the time a bracket, `=` or `->` is changed, else a word or a number.
**Exceptions.** If the word is a keyword that opens a form, the changed program is not compared; only no delimiter of the lost form may still count as one (TO:2176). If a wrong bracket, `=` or `->` gives the first differing token another owner, the changed program passes: 201 of 3,000, no limit. `in`, `then`, `else` and `end` are never changed. No definition with `in` as an item of a module.
**For us.** readable now: no; three laws would be clearer: `changed_reads_whole`, `lost_keyword_frees_its_delimiters`, `changed_back_reads_whole` | claims more: yes, for a changed keyword it is not "read as the text read whole" that is checked | weak: yes, once the first difference is excused nothing after it is compared (TO:474), so a wrong reading further right passes. (By reading.)

#### leave no stale molds or holes (TO:2021), on one edit
**Statement.** For every program, finished or broken, and one edit of it: after every key, and after the caret then moves on, the text is the expected one, no two pieces share an id, a term can be made, and working out all sorts and holes anew changes nothing. If no delimiter is missing before or after, the program is also the same code as its text read whole.
**Inputs.** Random programs up to size 3 (4 cases) or 6 (6,000, five in six of them for this law), with up to two delimiters dropped or swapped; the edit types, wraps, deletes, copies, folds, or accepts a completion or a suggestion.
**Exceptions.** The last sentence is not checked if the program has `@<`, `rec` or `poly`; for edits of a selection, and for pasting, if it has `=` or `in`, or two of `->`, `then`, `else` or `end`; if a token is typed beside another in an unfinished program; if the fast parser cannot read it; and for two pinned pairs (TO:1365). Of 6,000 cases 2,580 were finished before and after, and 960 of these left out, so 1,620 compared; no limit is set. The expected text accepts any indentation, any completion that only adds, and a Backspace or Delete that does nothing. No quotes.
**For us.** readable now: no; `text_is_expected`, `is_settled`, `finished_program_reads_whole` and one `may_read_otherwise` | claims more: no, the name says less than is checked | weak: yes, by the exceptions: a program with a `let` is hardly ever compared after a selection is replaced, so a delimiter that goes to the wrong `let` there passes; only the pinned examples `edit_case` and the 18 histories below look at that.

#### leave no stale molds or holes (TO:2021), on many edits
**Statement.** For every program and any one to eight actions: after every one of them no two pieces share an id, a term can be made, working out all sorts and holes anew changes nothing, a typed letter has changed the text, a selection keeps its text when it is wrapped or laid out, and no probe is lost by moving, selecting or layout.
**Inputs.** One case in six of the law above; random programs, or nine written ones.
**Exceptions.** An action that fails counts as none.
**For us.** readable now: no; the same names, and a law of its own | claims more: no | weak: yes, what the text should be is not said, so an action that deletes a neighbour too passes here; the law above has it for single edits.

#### read each edit as a whole (TO:1983)
**Statement.** In each of 18 written histories of one or two edits, after every key: the text is the expected one, no two pieces share an id, sorts and holes are up to date, and it is the same code as the text read whole.
**Inputs.** 18 templates with a few letters, digits and brackets drawn; 4 and 200 cases.
**Exceptions.** none.
**For us.** readable now: yes | claims more: yes, "each edit" is 18 examples | weak: no.

#### editor-action fuzz: completion roundtrip on reachable states (test/Test_RoundtripFuzz.re:317)
**Statement.** For every program that 10 to 60 random keys make from an empty one: with its missing delimiters filled in none is missing, and the print of its term is the same text and the same tokens, with their ids.
**Inputs.** 29 characters, space, new line, left, right and Backspace; 40 cases, full tests only.
**Exceptions.** Holes are overlooked, and so are the sorts of tokens in unfinished forms. An action that fails or raises counts as none. No projectors, no derivations. Pinned: it is known to fail with seven seeds (comment at line 347), and passes because the seed is fixed at 42. From #2899 on the comment names one such seed, 25, and two families of texts.
**For us.** readable now: yes | claims more: yes, the head of the file calls the comparison strict | weak or wrong: **does not hold today**, as the comment says. An edit that raises is passed over; "every short edit of an unfinished form has a term" has that for short ones.

#### editor-action fuzz: a parse repeats itself, and reuses the right skeletons (test/Test_MakeTerm.re:82)
**Statement.** For every program after a few random edits: making its term twice gives the same term with the same ids, and what the parser remembers of how operators group is what it would work out anew.
**Inputs.** 23 written programs, 1 to 8 edits; 40 and 800 cases.
**Exceptions.** Programs for which filling in the delimiters fails an assertion: a known open fault (line 97).
**For us.** readable now: yes | claims more: no | weak: no.

### Reading a long text in pieces

#### "any tokens", "any tokens in a derivation", "any tokens in a module body", "Exp programs", "module bodies", each "cut everywhere", and "long texts, default pieces" (test/Test_ParserPieces.re:442, 461, 471, 482, 493, 504)
**Statement.** For every text that the reader cuts into pieces: reading it so gives the same code as typing it from left to right.
**Inputs.** Six laws by one helper (line 126): 2 to 14 random tokens as an expression, a derivation or a module's body; printed programs and module bodies; programs repeated until they are longer than 100 characters. 1 to 4 cases quick, 5 to 150 full.
**Exceptions.** Texts that are not cut are drawn again; of 500 or more draws a set share, 5 to 90 %, must be cut. Overlooked, and not said: the spaces that a hole stands for.
**For us.** readable now: yes | claims more: yes, "gives what typing it whole gives, up to ids" (line 5) | weak: **yes, planted**: a reader that loses, at every cut, the spaces that holes stand for (`a b` later becomes `a+b`, not `a +b`) passes the six laws and all quick tests. Comparing as the typing laws do would find it.

### Pasting

#### paste reads complete compact code as a file (TO:2981)
**Statement.** For every program written with as few spaces as possible that the file parser and the fast parser both accept: pasting it gives the same term as loading it from a file.
**Inputs.** Random programs of size up to 4, often behind a `-` or `!`, in six surroundings; 8 and 800 cases.
**Exceptions.** Texts that one of the two parsers rejects, 530 of 1,330. Parentheses and projectors are overlooked. If the first difference is a `+` or `...` read as a type's here and an expression's there, all passes; 1 case.
**For us.** readable now: yes, but for that last pattern: `is_ambiguous_annotation` | claims more: no | weak: no.

#### a copy reads at the sort of its destination (TO:3400)
**Statement.** Code copied from a type or signature and pasted into an expression, or the other way round, and typed on from, gives the same code as typing it, whether or not the editor remembers what was copied.
**Inputs.** Four fragments with their surroundings, two base types; 5 and 100 cases.
**Exceptions.** none.
**For us.** readable now: yes | claims more: yes, four fragments | weak: no.

#### typing continues inside a pasted open quote (TO:3345)
**Statement.** After an open string, label or comment is pasted, a word and the closing quote typed next go into it: the result is the same code as the whole text read whole.
**Inputs.** Three quotes, seven brackets, six words, with or without a new line; 6 and 100 cases.
**Exceptions.** none.
**For us.** readable now: yes | claims more: no | weak: no.

#### the probe stays on its own argument in a pasted term; … in a pasted fragment (TO:3370, two laws)
**Statement.** When a probe with its argument is pasted right before a word, the probe stays on that argument and the word stands beside it.
**Inputs.** Three kinds of probe, short words; the second law pastes a `let` before it. 4 and 60 cases each.
**Exceptions.** none.
**For us.** readable now: yes | claims more: no | weak: no. One law with two beginnings would do.

### Probes

#### a probe leaves the same code after every key (TO:3709)
**Statement.** The same keys typed in a program with a probe and without it give, after every key, the same code and the same term.
**Inputs.** Short operands (a name, a number, a call, a group, a hole) with a letter or digit typed, or a character deleted and typed again; 10 and 250 cases.
**Exceptions.** Parentheses and projectors are overlooked in the term.
**For us.** readable now: yes | claims more: no | weak: yes, an edit that loses the probe passes; "expand completed invocations" and "leave no stale …, on many edits" look for lost probes only after other actions.

#### save and load preserve the edited code and its probes (TO:3716) and Reparse preserves saved probe syntax (TO:4343)
**Statement.** A program with a probe that is saved and loaded has the same code, the same number of probes and the same saved text; the command Reparse also leaves the saved text as it is.
**Inputs.** First: the programs of the law above, after their last key, 6 and 150 cases. Second: a probe on `n + 3`, `n; 3`, `n * 3` or `n, 3` in three places, 5 and 60.
**Exceptions.** none.
**For us.** readable now: yes | claims more: no | weak: no. The second could be one more step of the first.

#### a probe preserves its operand (TO:3957)
**Statement.** However a probe is put around an operand (typed, pasted, or its name written before a group): there is one probe, and the code and the term are those of the operand in parentheses, also when the probe is removed, and after saving and loading.
**Inputs.** 24 surroundings with an operand, six ways; 5 and 100 cases.
**Exceptions.** A single name is expected without parentheses.
**For us.** readable now: no, what is expected is built by cases (TO:3974); `grouped_operand(prefix, arg, suffix)`, `has_one_probe`, `same_code` | claims more: no | weak: no.

#### expand completed invocations (TO:4009)
**Statement.** However the last part of `^^probe(...)`, `^^statics(...)` or `^^fold(...)` is entered, its name disappears from the code, the operand carries the probe or fold, and no key on the way loses it.
**Inputs.** Eleven ways to finish it, three operands or none; 5 and 150 cases.
**Exceptions.** An action that fails counts as none.
**For us.** readable now: no; `name_is_gone`, `saved_on_operand`, `has_one_probe` | claims more: no | weak: yes, the code around the operand is not compared; "a probe preserves its operand" does that for probes, and nothing does for folds.

### Selections

#### edits keep the caret in a token, and delete what is selected or next (test/Test_SelectionEdits.re:102)
**Statement.** After any few edits, and then a selection: a caret inside a token is within one that is there; Backspace, Delete and Cut, by letter, word or line, all leave the same text when something is selected; and only a Backspace right behind a projector removes it.
**Inputs.** Seven written programs, 1 to 8 edits; 20 and 1,000 cases.
**Exceptions.** No `case` and no `if`, a stated known fault. An edit that fails or raises counts as none.
**For us.** readable now: no; `caret_is_in_a_token`, `every_key_deletes_the_same`, `projector_is_kept` | claims more: yes, that *what is selected* is deleted, or what is next, is checked nowhere in it, only that all keys agree | weak: no for a key that differs: **planted**, whole tokens deleted for a part of one beside a projector is found by the full run (not the quick one). A mistake common to all keys passes (planted: nothing is deleted); the examples `Editing.CharSelection` and "leave no stale molds or holes" have that.

#### keep a range across delimiters (TO:4056)
**Statement.** In a small definition with a selection that begins or ends inside it: indenting and formatting keep what is selected, and the program is still the same code as its text; commenting turns both lines into comments and selects them.
**Inputs.** One program with two keywords, three names, two directions; six commands; 3 and 60 cases.
**Exceptions.** Changed spaces in the selection.
**For us.** readable now: yes | claims more: yes, one program | weak: no.

### The assistant

#### the agent's tokens survive typing the edited program (TO:3264)
**Statement.** An expression written without spaces, such as `1+-2`, that the assistant gives for a definition: the program shown is the same code as its text read whole, and has the term that the file parser gives.
**Inputs.** Two numbers with one of six operators, `!!true`, `[1,-2]`; 5 and 100 cases.
**Exceptions.** none.
**For us.** readable now: yes | claims more: no | weak: no.

#### a large member goes on either side of another (TO:3208)
**Statement.** A very long member that the assistant inserts before or after another is there whole, at that place.
**Inputs.** Eight cases: which member, before or after, a string or a list; quick only the string.
**Exceptions.** Spaces are overlooked.
**For us.** readable now: yes | claims more: no | weak: no. Eight cases drawn at random; a list of the eight would be complete.

#### the preview shows exactly the submitted fragment (TO:3305)
**Statement.** The preview of a piece of code shows exactly its text, and each token in the sort it has in the program.
**Inputs.** A module's definition, a `let … in`, one fixed program; 8 and 100 cases.
**Exceptions.** none.
**For us.** readable now: yes | claims more: no | weak: no.

### Printing and copying

#### equal exactly when the prints read back are (test/Test_Printed.re:635)
**Statement.** For any two programs: "equal as printed" says yes exactly if their prints, read again, are the same syntax with the same holes. Also for a program and its own print read again.
**Inputs.** Random tokens, much of them malformed, the second a changed copy of the first, both put into forms that only evaluation makes; 3 and 500 cases.
**Exceptions.** Parentheses are overlooked. Each program is first printed and read until that changes nothing, at most five times. What is missing in it is forgotten. Malformed types stay as read.
**For us.** readable now: no; the equation is short, the exceptions sit in `program`, `read_back` and `same_reading`: `settled_program(text)` and `print_and_read(e)` | claims more: no | weak: no.

#### a copy: same text and completion, fresh ids, same probes, no suggestion (test/Test_Derivation.re:728)
**Statement.** A copy of a program for use beside it has the same text, the same code once missing delimiters are filled in, no id of the original, and its probes at the same places; a suggestion not accepted yet is not copied.
**Inputs.** Random tokens, or a definition whose keyword lost a letter, with probes and a selection or suggestion; 20 and 300 cases.
**Exceptions.** none.
**For us.** readable now: no, 90 lines build the case before four checks; `program_with(probes, source)` | claims more: no | weak: no.


## #3651 A wrong type stays wrong inside any other type, and every invalid name has an error

6 laws: 2 in `test/statics/Test_Statics_Marks.re` (new), 4 in `test/statics/Test_Statics_Kinds.re` (they now also draw signatures, type members and extensions). 5 readable, 1 not.

### What is wrong is marked, once, at its place

#### A wrong type keeps its marks at the same places (Marks:233)
**Statement.** For every type with a mistake in it, and every correct type into which it is put at any place: each error that the wrong type has when it stands alone, it also has inside, on the same part.
**Inputs.** Ten kinds of mistake (a type applied that takes no argument, wrong number of arguments, unknown name, wrong kind, entry of a type without entries, a label twice, a missing name, an alias that needs itself, a malformed type) in random well-made types; 64 and 1,500 cases. Each kind and each kind of place must be met at least once.
**Exceptions.** One known fault, stated in a comment, is kept out by the generator: the extended type of a field that is selected.
**For us.** readable now: yes | claims more: no | weak: errors that appear only because of the surrounding type are not looked at; the law on one kind error below has that for kinds only.

#### Each token read as invalid has a mark of its own (Marks:391)
**Statement.** For every program in which all names are replaced by a word that cannot be a name there: every such word that the reader calls invalid has an error on itself that says which word it is, and none is read as an empty hole.
**Inputs.** Random programs, and one of `_`, `let`, `+`, `1`, `A`, `^o^`; 42 and 1,500 cases; every word and ten sorts of place must be met.
**Exceptions.** For the name of a type any "this is not a variable" will do. Derivations are left out (stated).
**For us.** readable now: yes | claims more: no | weak: no.

#### One kind error gives one mark, and leaves the others as they are (Kinds:775)
**Statement.** For every program whose types are well kinded, if one type is replaced by one of the wrong kind: there is exactly one kind error more, and all other errors are the same as before.
**Inputs.** Random declarations of types; 10 and 500 cases.
**Exceptions.** Programs without a place to break are assumed away. The mark on parentheses is not counted beside the one within.
**For us.** readable now: yes | claims more: no | weak: yes, "the same as before" compares the messages and not where they stand, so an error that moves to another part with the same text passes. (By reading.)

#### What is taken from a parameter is one error, however the parameter is written (Kinds:954)
**Statement.** For every type function whose body selects an entry of its parameter: there is exactly one error, "this needs entries", whether the parameter is written plainly, in parentheses or through an alias; and checking it takes at most 20,000 steps.
**Inputs.** Random spellings; 40 and 1,000 cases.
**Exceptions.** The marks on parentheses.
**For us.** readable now: yes | claims more: no; the limit on steps is checked and not named | weak: no.

### The kind of a type

#### A type made for a kind has it, and no kind error (Kinds:654)
**Statement.** For every type that is made to have a certain kind: the checker finds no kind error in it, and records for each declared name the kind it was made for.
**Inputs.** Random declarations with type functions, modules, signatures, type members and extensions; 18 and 500 cases.
**Exceptions.** The two names bound by `rec` are not compared. Four known faults, pinned by `skip_known_bug`, are kept out of the generator (a recursive tuple hides an error of an alias, `type A = (a=A.b, b=Int)`, a field defined by itself, an extension with a circular field).
**For us.** readable now: yes | claims more: no | weak: no.

#### The recorded kind of a type is that it has in its scope, and what is marked is erased (Kinds:823)
**Statement.** For every program, right or wrong: the kind recorded for a type is the kind worked out anew where it stands; erasing wrong types gives the same with the recorded kinds as without; a type in which something was erased has an error in it; and a type with an error is erased.
**Inputs.** Random declarations, half of them with mistakes; 26 and 500 cases.
**Exceptions.** The last part is not asked inside something of unknown kind.
**For us.** readable now: no, four statements in one of about a hundred lines; `recorded_kind_is_computed_kind`, `erasing_needs_no_records` and `erased_iff_marked` would do | claims more: no | weak: "worked out anew" uses the same function that made the record, so a wrong rule for a kind passes here; the law above has that.

## #3655 Random edits reach more of the places that a person can edit

No new law. The generator of running programs (`test/Programs.re`) now also makes quoted types, parts that get stuck, and small counterexamples; 13 laws read it or are changed. All readable but the 4 on edits.

### Evaluating again after an edit

#### (four laws by one helper) "programs that run", "with shadowing and stuck parts", "with types of modules", "any expressions" (test/evaluator/Test_Evaluator_IncrTypes.re:457, 471, 484, 496)
**Statement.** For every program and one to four edits of it: after each edit, evaluating with what was remembered from the run before gives the same result, the same test reports and the same probe values as evaluating from nothing.
**Inputs.** Random running programs, without or with names that shadow each other, stuck parts and ascribed modules (1 case quick, 400 full), and any expressions, mostly ill typed (10 and 2,000). Edits replace, wrap, remove or copy a part. At least 10 runs must be edited and 1 must reuse something.
**Exceptions.** Programs that take over 100,000 steps are assumed away, and an edit after which neither way ends stops the case. Two failures of the evaluator are swallowed ("type application in dynamics", "Type meet of ap"). Of "any expressions", those that the type checker fails on or that do not end pass silently. "With types of modules" does not compare the entries of types, for a pinned fault. Tests without an id of their own are compared together.
**For us.** readable now: no, the comparison is spread over the helper and its flags; `rerun_equals_fresh_run(before, edit)` would do | claims more: no | weak: only one edited run must reuse anything, so a cache that is hardly ever used passes; that is a loss of speed, not a wrong result.

### Evaluator and stepper

#### Evaluator and stepper are consistent: "programs that run", "any expressions" (test/evaluator/Test_Evaluator_Properties.re:246)
**Statement.** For every program: taking the first offered step again and again ends with the same result as the evaluator, and one of the two ends if the other does.
**Inputs.** Running programs with shadowing (1 and 600); any expressions (30 and 10,000).
**Exceptions.** If neither ends within its limit (300 steps for the stepper) the case passes. Known faults with type functions in modules are kept out of the generator (comment at 320).
**For us.** readable now: yes | claims more: no | weak: no.

#### Whichever offered step is taken, the result is the evaluator's: "programs that run", "any expressions" (same file:278)
**Statement.** For every program and every choice among the offered steps: if the steps come to an end, the result is that of the evaluator.
**Inputs.** The same programs, with a random choice at every step; 1 and 600, 40 and 10,000. At least 5 cases must take a step that is not the first.
**Exceptions.** Bodies of functions and other parts not evaluated are not compared (stated). If one of the two does not end, the case passes.
**For us.** readable now: yes | claims more: no | weak: a choice of steps that never ends passes; stated in a comment as unavoidable.

*These two stand together. Neither can go: the first compares the bodies of functions, the second the order.*

#### A branch cast to a type alias gives the branch's value (same file:667)
**Statement.** For every `if` or `case` whose branch is converted to a named type: the value is that of the branch, without the conversion.
**Inputs.** Random programs; 10 and 300 cases, at least 100 compared, 20 with an alias, 1 with one of a module.
**Exceptions.** Results in which a conversion is left are skipped.
**For us.** readable now: yes | claims more: no | weak: yes, a conversion that is wrongly left standing is just what is skipped. (By reading.)

### Programs and types

#### Random programs are well typed and end (test/Test_Programs.re:10)
**Statement.** Every random "running" program has no type error and evaluates to an end; it is a law about the generator that the others rest on.
**Inputs.** 2 and 500 cases; at least 250 long ones and 10 with a type argument left out.
**Exceptions.** none.
**For us.** readable now: yes | claims more: no | weak: no.

#### An entry is of the program's expression: random programs (test/evaluator/Test_Evaluator_ProgramEntries.re:11)
**Statement.** For every program: each value that the evaluator records for display belongs to an expression that stands in the program.
**Inputs.** 3 and 500 cases.
**Exceptions.** none. #3649 rewrites this law; see there.
**For us.** readable now: yes | claims more: no | weak: no.

#### Elaboration preserves type: "programs that run", "any expressions" (test/statics/Test_Statics_Properties.re:96)
**Statement.** For every program: the type of the program and the type of its elaborated form are consistent, that is, equal but where one of them is unknown.
**Inputs.** Running programs (2 and 1,000); any expressions (30 and 1,000).
**Exceptions.** none now: a missing type fails, where it was counted before.
**For us.** readable now: yes | claims more: yes, "preserves"; `?` is consistent with everything, so an elaboration of which the type is unknown passes | weak: only alone; "an elaboration has its type" (#3657) compares exactly, and this one could go for it.

## #3657 Type checking a long module takes about half the work

2 new laws, 3 with wider inputs (and "The recorded kind…", see #3651). 4 readable, 1 not.

### Uses and exports of names

#### a co-context union keeps names and all their uses in order (test/Test_CtxIndex.re:442)
**Statement.** For every list of tables "name to its uses": their union has each name once, with all of its uses from all tables, in the order in which they came.
**Inputs.** Random tables; 50 and 500 cases.
**Exceptions.** none.
**For us.** readable now: yes, but it should say that the names come out in the reverse order of first appearance | claims more: no | weak: no.

#### exports keep their types and order until a later item shadows them (test/statics/Test_Statics_Modules.re:76)
**Statement.** For every module: it exports, for each name, what the last item that defines the name gives it, in the order of the items, each with its type.
**Inputs.** One to five random items; 24 and 100 cases.
**Exceptions.** none.
**For us.** readable now: yes | claims more: no | weak: no.

### Types mean what they name

#### Types that shadow each other are resolved to the bindings they name (test/statics/Test_Statics_TypeBinders.re:229); Statics resolves every type to the bindings it names, and ", more" (test/statics/Test_Statics_Properties.re:292)
**Statement.** For every program: each name of a type, in every type that the checker records, has been tied to a definition that is in scope where the type stands, and tying it again changes nothing.
**Inputs.** Programs in which few names are bound again and again (100 and 2,000); any expressions (60 and 3,000).
**Exceptions.** Names that the program itself uses unbound, and names of modules. Of "any expressions", those on which the checker raises an error are skipped.
**For us.** readable now: yes, if the helper `unresolved_types` were `types_without_their_binding` | claims more: no | weak: no. **Tried** (at the head of #3649): a checker that takes the outer of two definitions of a name fails it after 6 cases.
*One law with two generators: the one in Statics_Properties could go into the other as a second input.*

### Elaboration

#### an elaboration has its type, and ", more" (test/statics/Test_Statics_ElabTypes.re:1553, 1558)
**Statement.** For every program: each expression of its elaborated form has exactly the type that was recorded for it, as a second, independent type checker finds it; and in the result of evaluation every constructor holds an argument of its type or a failed conversion.
**Inputs.** Random programs, now also with a label twice; 5 and 3,000 cases.
**Exceptions.** Forms for which the second checker gives no type; built-in functions with typing rules of their own; an expression that a written type stands in place of; the type arguments that are filled in by themselves.
**For us.** readable now: no, two statements, and a second checker in a file of over 1,500 lines; `elaborated_types_are_recorded_types` and `constructor_arguments_fit` | claims more: no | weak: no limit is set on how often the second checker gives no type.

## #3661 Going through a term reaches every part of it

2 new laws in `test/Test_MapTerm.re`; both readable.

### Going through a term

#### In a term without sharing, visit each node once and preserve the term (512)
**Statement.** For every term in which no part occurs twice: going through it calls the function for each sort exactly once on every part of that sort, and if the functions change nothing, the term is unchanged.
**Inputs.** Random terms with every constructor of the syntax (a test of its own checks that all are drawn); 68 small and 10,000 larger; with all functions at once or one at a time. What parts there are is read from the printed data, not from the walk.
**Exceptions.** Not entered, and stated: derivations inside a program, environments of closures and fixpoints, types remembered on constructors.
**For us.** readable now: yes | claims more: no | weak: no.

#### The rebuilt term keeps every tag returned by a callback (519)
**Statement.** For every term: what the functions put in the place of its parts is all in the new term, each once.
**Inputs.** The same terms; 180 and 10,000 cases.
**Exceptions.** The same.
**For us.** readable now: yes, but "tag" needs a word: a fresh id that the test puts on each new part | claims more: no | weak: no.

## #3663 A redundant case is marked also beside a case that fits no value

7 laws in `test/Test_CoverageLaws.re`, all there before; two are stronger now ("Every instance of a redundant arm…", "An arm surely covered…"), and the cases now have tuples of `_` and lists beside tuples. All readable. Their inputs are the same: a random type and random cases for it, 500 and 3,000 (the first law 50 and 500). *Possible* means that a hole in a pattern may fit, *sure* that it does not count. Values of infinite types are a listed sample; which value fits which pattern is decided by a matcher of the test's own.

### Is the match complete?

#### Every value of a complete match has a possible arm (434)
**Statement.** For every match that the checker calls complete: every value of its type fits one of the cases, holes counted as fitting.
**Exceptions.** none.
**For us.** readable now: yes | claims more: no | weak: no.

#### A missing-case example stands for a value without a possible arm (446)
**Statement.** For every match that the checker calls incomplete: the example that it shows stands for at least one value that fits none of the cases.
**Exceptions.** Types with a part that has no values (stated).
**For us.** readable now: yes | claims more: no | weak: no.

#### A missing-case example has the labels known of its type (462)
**Statement.** For every match that is called incomplete: the example has the labels of the type where the type has labels.
**Exceptions.** none.
**For us.** readable now: yes | claims more: no | weak: no.

#### Literal arms leave a fresh literal of their own type (397)
**Statement.** For every match on a number or a text with only literals as cases: the example is a literal of the same type that is not among them; also when the match is on a pair with it in front.
**Exceptions.** No cases at all.
**For us.** readable now: yes | claims more: no | weak: no.

### Is a case redundant?

#### Every instance of a redundant arm has a sure earlier match (473)
**Statement.** For every case that is marked redundant: every value that fits it surely fits an earlier case.
**Exceptions.** Types with a part that has no values.
**For us.** readable now: yes | claims more: no | weak: no.

#### An arm surely covered by earlier arms is redundant (484)
**Statement.** The other way round: if every value that fits a case surely fits an earlier one, the case is marked redundant.
**Exceptions.** The type without values itself, and cases that fit no value.
**For us.** readable now: yes | claims more: no | weak: no; what is left out is the next law's.

#### Repeating a hole-free arm is redundant (496)
**Statement.** Every case without holes that repeats an earlier one is marked redundant.
**Exceptions.** none.
**For us.** readable now: yes | claims more: no | weak: no. *Follows from the law above but for cases that fit no value, and for these it stays.*

## #2884 Use the editor's parse when the fast parser would disagree

4 laws of two readers: 1 new, 3 changed. All readable. The paste law of #2888 is hurt; see the end.

### The fast parser and the editor

#### random texts (10), and slowly (20000) (test/Test_ParserAgreement.re:275)
**Statement.** For every text, sensible or not: the fast parser gives the same program as the editor, or gives up.
**Inputs.** Random programs of every form with up to two tokens dropped, changed or added, and chains of operators without parentheses at 60 or so places; 10 in the quick tests, 20,000 in the full ones, of which at least 20 % must be read and not given up.
**Exceptions.** Parentheses count, folds and probes do not. For a text with a missing operator (`⧖`) beside `:` or `{`, or with a probe, only what is loaded in the end is compared (stated).
**For us.** readable now: yes, but the name says nothing: "the fast parser reads as the editor or gives up" | claims more: no | weak: the quick run asks for no share, so there a parser that always gives up passes; the full run and the table `agree` (quick) exclude it.

#### Menhir and MakeTerm agree on whitespace-fuzzed text (test/Test_MenhirFuzz.re:111)
**Statement.** For every printed program, with any other spaces and line breaks: the fast parser reads it, and as the editor does.
**Inputs.** 300 random programs.
**Exceptions.** What the editor cannot read is assumed away.
**For us.** readable now: yes | claims more: no | weak: no.

#### Menhir and maketerm are equivalent (test/Test_Menhir.re:163)
**Statement.** For every printed program: the fast parser reads it, and as the editor does.
**Inputs.** 1,000 random programs. **Exceptions.** Parentheses. #2902 changes this law and the next; see there.
**For us.** readable now: yes, but "maketerm" is no word for a reader | claims more: no | weak: no.
*The same as the law above with the spaces of the printer: this one could go.*

#### Menhir through ExpToSegment and back (test/Test_Menhir.re:211)
**Statement.** For every program: printed and read by the fast parser it is the same program.
**Inputs.** 1,000 random programs. **Exceptions.** Parentheses; forms that have two spellings are made one first.
**For us.** readable now: yes, but the name should say "printed and read back" | claims more: no | weak: no.

### What this does to pasting

#### paste reads complete compact code as a file (test/Test_TypingOrder.re)
The text of the law stays as in #2888. But the fast parser now refuses operators that stand together (`1+-2`), the generator still makes them, and what it refuses is not compared. **Run here at the head of #2884: of 8,000 cases 7,273 were refused, so 727, 9 %, were compared; at the head of #2888 it was 800 of 1,330, 60 %. At the head of #3649 it is 714 of 8,000.** The law passes and says less. The generator should put a space between such operators, or a least number of compared cases be set.

## #2894 to #2903: what is printed reads back as the same program

One subject, ten pull requests, 16 laws and 2 more whose inputs change. #2894 and #2898 bring examples and no law, #2896 changes "equal exactly when the prints read back are" (see #3649). The general laws come late (#2901, #2903); the small ones before them each came with one repair. 14 readable, 2 not.
Lines are those at the head of #2901, #2902 or #2903. *Words.* The *careful* print adds the parentheses that are needed; the *exact* one gives the text as it was written.

### The exact print

#### ExpToSegment: PreserveExact segment fixpoint on generated exps (#2901, test/Test_ExpToSegment.re:3348)
**Statement.** For every printed program: reading its text and printing it exactly gives the same text, the same tokens with their ids and the same shapes, and reading that gives the same term with the same ids.
**Inputs.** Programs of every form; 5 and 50 cases. **Exceptions.** Which hole stands where among the pieces is overlooked.
**For us.** readable now: yes, `exact_print_is_identity`; the name is not for people | claims more: no | weak: 50 cases in the full run are few for the whole grammar.

#### ExpToSegment: secondary-perturbed segment fixpoint on generated exps (#2901, same file:3373)
**Statement.** The same, after every space was changed at random into other spaces, line breaks or a comment.
**Inputs.** As above; 5 and 50. **Exceptions.** As above.
**For us.** readable now: as above | claims more: no | weak: as above.
*The one above is this one without the change of spaces: it could go, and this one get its cases.*

#### TextRoundtrip: parser-canonical exp text round-trips (#2901, test/Test_TextRoundtrip.re:219)
**Statement.** For every printed program: loading its text and saving it gives the same text.
**Inputs.** Programs of every form; 2 and 50. **Exceptions.** none.
**For us.** readable now: yes | claims more: no | weak: no.

### The careful print

#### a program reads back as itself (#2897, test/Test_RoundtripFuzz.re:1118)
**Statement.** For every complete program: its exact print is its text; its careful print, on one line or several, also after the grouping parentheses were taken out, reads as the same program, both as it is and as a text; and printing that again changes nothing.
**Inputs.** Written programs of all forms, made of delimiters and operands; 4 and 150 cases.
**Exceptions.** Assumed away, and not counted: programs with an operand missing; a `;` list or a signature where a type goes; an `=` beside an ascription; a space before a constructor's argument in a type. If a piece of a hole has another sort than the hole, the print may group it otherwise. If a hole is followed by `(`, it is read with a mark for the hole and not as a plain text.
**For us.** readable now: no, 80 lines with six statements; `exact_print_is_the_text`, `careful_print_reads_back`, `second_print_is_the_same` and one `is_exception` | claims more: no | weak: no share is set for what is assumed away.

#### unfinished delimiters preserve grouping (#2897, same file:1195)
**Statement.** For a sum or comparison times something, with an unfinished type after it: taking out the parentheses and printing puts them back.
**Inputs.** 36 texts in all (3 operators, 3, 4 endings), drawn 3 and 36 times. **Exceptions.** none.
**For us.** readable now: yes | claims more: yes, "unfinished delimiters" are four written endings of one shape | weak: no. *36 combinations could be a plain list; drawn at random the full run misses about a third of them.*

#### An operand that lacks a delimiter inside reads back (#2899, test/Test_ExpToSegment.re:4474)
**Statement.** For every sum, difference or product of numbers and of forms with an unclosed bracket inside: its careful print, on one line or several, reads as the same term.
**Inputs.** Up to three operators over eleven forms; 10 and 400. **Exceptions.** Parentheses.
**For us.** readable now: yes | claims more: no | weak: no.

#### a negative value reads as a negation in context (#2900, same file:5588)
**Statement.** For every negative number put as a function, after a minus or after a negation: its print reads as the negation of the positive number at that place.
**Inputs.** Whole numbers and floats, with a random program as the other part; 4 and 150. **Exceptions.** none.
**For us.** readable now: yes | claims more: "in context" is three places; no name for that | weak: no.

#### Printing an annotated binder twice adds no parentheses (#2895, same file:5711)
**Statement.** For `fun x : T`, `let x : T` and `module M : T`: the second print is the same as the first.
**Inputs.** 3 binders and 6 types, 18 texts in all; 5 and 50. **Exceptions.** none.
**For us.** readable now: yes | claims more: no | weak: no. *A list of 18 examples; the law of #2903 has it for all programs. Could go.*

#### a shared id does not turn a type beside a hole into a hole (#2897, same file:3631)
**Statement.** For every type beside a list of holes: it prints the same when all its parts have one id as when each has its own.
**Inputs.** Random types with shared parts; 6 and 100. **Exceptions.** none.
**For us.** readable now: yes | claims more: no | weak: no. "Printing does not look at ids" would be the law.

#### ReadBack: typed invalid input prints stably and reads back (#2903, test/Test_ReadBack.re:61)
**Statement.** For every text, however broken: it can be read, checked and printed without a failure. If no delimiter is missing in it, all its characters are in the print, the print reads as the same program, and the second and third prints are the same. If one is missing, the print over several lines reads as the same program.
**Inputs.** Printed programs of every form with one to three tokens dropped or added; 3 and 200 cases.
**Exceptions.** For four kinds of program only "no failure" is asked, and that is said in comments with `TODO(#2856)`: a delimiter is missing; a hole is joined by a keyword; a piece of a hole opens with `(`; an item of a module is a hole without an expression in it. An unfinished text with a line break after an open `(` is left out of the last sentence.
**For us.** readable now: no, 100 lines in `print_reads_back`, and which cases are asked how much is known only from a comment; `is_not_followed_up(term)` and three named statements | claims more: yes, "prints stably and reads back": not for the four kinds, and how many of the 200 these are is nowhere counted | weak: by these. #3577 makes it stricter.

### Both parsers on what is printed

#### Menhir and maketerm are equivalent; Menhir through ExpToSegment and back (#2902, test/Test_Menhir.re:354, 377)
**Statement.** As in #2884, now for programs of every form; the fast parser may give up on a program with a token of no sort, or with a hint that has a `test` in it.
**Inputs.** 5 and 100; 20 and 1,000 cases. **Exceptions.** Those two; the error mark of a field that is no name is taken off first.
**For us.** readable now: yes, `may_give_up` is a good name | claims more: "are equivalent", but for what it gives up | weak: no share is set for giving up, but the exception is narrow.

### Which text the fast reader keeps

#### what is read at once is the text, each written hole too (#2901, test/Test_FastParse.re:207)
**Statement.** For every printed program with any spaces, line breaks and now comments: what the fast reader makes of it prints as that very text. **Inputs.** Random programs; 60 and 2,000. **Exceptions.** Texts on which it gives up are assumed away.
**For us.** readable now: yes | claims more: no | weak: no.
"Menhir and MakeTerm agree on whitespace-fuzzed text" (#2884) gets quoted labels in the same way.

### The colours of a type found at run time

Four laws of #2901 in `test/Test_TypToSegment.re`, now over every form of type; 20 and 300 cases (the last 30 and 500). All readable, none claims more, none weak.

#### every dynamic id appears in the printed segment (593)
**Statement.** For every two types, the one known before the run and the one found by it: each part that is marked as learned is in the print. **Exceptions.** The hole of a malformed label with one piece.
#### a wholly runtime-derived type has every tile green (613)
**Statement.** If nothing was known before, every token of the type is marked as learned. **Exceptions.** Types that are unknown themselves are assumed away.
#### a type identical to the static one dynamic_ids nothing (640)
**Statement.** If both types are the same, nothing is marked. **Exceptions.** none. The name has lost its verb.
#### a prepared type carries every id printing it consumes (674)
**Statement.** For every type made ready for printing: the printer makes no new id. **Exceptions.** none.

## #3577 What the stepper and the results show reads back as the same program

2 new laws and 2 changed ones. 3 readable, 1 not.

#### a displayed elaboration reads back (test/Test_ReadBack.re:1265)
**Statement.** For every program without a type error, shown as the stepper shows it, with or without casts, fixpoints and filled-in type arguments: the text is read by the editor, and by both fast readers where they do not give up, as the program that is shown, and printing it again gives the same text.
**Inputs.** Random well-typed programs of several generators; 16 and 200. Of 200 prints at most 15 % may be declined by each fast reader.
**Exceptions.** Programs with an error are assumed away. A minus on a float is taken for one on an integer, a capitalized name for a constructor, and a module's definition for a `let`, as the reader cannot know better.
**For us.** readable now: yes, but the 60 lines of `elaboration_reads_back` want names for the three normalisations together, "as the reader sees it" | claims more: no | weak: no.

#### deleting a semicolon preserves every module definition (test/Test_ReadBack.re:1322)
**Statement.** For every module of two to five definitions: with one `;` taken out it reads as the same module.
**Inputs.** Types, nested modules and `let`s with a number, a sum or two numbers side by side; the next definition on the same or on a new line; 4 and 150. **Exceptions.** none.
**For us.** readable now: yes | claims more: no; expressions between the definitions, which cannot be told apart without `;`, are not drawn | weak: no.

#### No step of a well-typed program is marked; ", unrestricted"; ", more" (test/evaluator/Test_Stepper_TypeNames.re:483, 488, 495)
**Statement.** For every well-typed program: no state that the stepper goes through, taking the first offered step, is shown with an error, and every offered step can be taken.
**Inputs.** Programs with many type functions, now also with floats and lists put together: 4 short ones in the quick tests, 4 and 200 in the full ones. **Exceptions.** none.
**For us.** readable now: yes, but three names for one law at three sizes | claims more: no | weak: no.

#### ReadBack: typed invalid input prints stably and reads back (test/Test_ReadBack.re:118), as changed
**Statement.** As in #2903. The exception for a line break after an open `(` is now the exact one: a difference is excused only if the program is read differently when its line breaks become spaces. How many are excused is printed, no limit is set.
**For us.** readable now: no | claims more: yes, see #3649, where it was counted | weak: see there.

## #3585 Long programs load quickly also when the fast parser cannot read them

3 new laws and the 6 of #2888 on reading in pieces, all in `test/Test_ParserPieces.re`. All readable.

#### definitions, as typed key by key; mistyped definitions, as typed key by key (898, 899)
**Statement.** For every program of many short definitions, right or mistyped, read from nothing or put into another program: the reader that sets finished pieces aside ends in exactly the state of the editor that one gets by typing every key with nothing set aside, with the caret, the spaces that holes stand for, and ids shared in the same way.
**Inputs.** 4 to 5 lines (1 case) or 4 to 20 (50 cases), in ten surroundings. **Exceptions.** none.
**For us.** readable now: yes; the best stated of the stack: one function `same_zipper` | claims more: no | weak: no.

#### recovery agrees with unrestricted typing until the first over-budget step (504)
**Statement.** For every text: the reader that the assistant uses, which has a limit, gives the code and the probes that one gets by typing every key; and with a limit of half the work it stops at the very first step past it.
**Inputs.** 2 to 14 random tokens, some with probes or nested open forms; 8 and 200. **Exceptions.** none.
**For us.** readable now: yes, but these are two laws, `limited_reader_reads_the_same` and `stops_at_limit` | claims more: no | weak: no. (It replaced another law on Dec 27, while this was being written.)

#### any tokens…, Exp programs…, module bodies…, long texts…, as changed
**Statement.** As in #2888, and besides, the reader that is used for typing ends in the exact state, as in the first law here.
**For us.** readable now: yes | claims more: "gives what typing it whole gives, up to ids" is now true of that reader and not of `to_segment`, which pasting uses and which is still compared without the spaces that holes stand for | weak: **yes, planted at the head of #3649**: with these spaces lost at every cut in `read_in_pieces`, all 59 tests of the file pass, slow ones too. `same_zipper` is in the same file; comparing the pieces by it would close this.

## #3587 Probes and tables ask the printer how wide a value is

10 laws in `test/Test_Abbreviate.re`. 8 readable, 2 not.
*Cut* means: shown in a given number of columns, with `…` for what is left out.

### It fits, and nothing is cut without need

#### printed width agrees and never exceeds the limit (2373)
**Statement.** For every value, pattern or type and every width: what is shown is as wide as it says, and not wider than it may be.
**Inputs.** Random data, 1 to 32 columns; 6 and 500 cases. **Exceptions.** none.
**For us.** readable now: yes | claims more: no | weak: no, though alone a program that shows nothing passes; the next law has that.
#### the exact width keeps everything (2378)
**Statement.** Every term is shown whole in the columns that it takes. **Inputs.** The same. **Exceptions.** none.
**For us.** readable now: yes | claims more: no | weak: no.
#### a fitting list prefix is shown whole (1885)
**Statement.** For every list and number n: in the columns that the first n items with a count of the rest take, at least these n items are shown whole.
**Inputs.** Lists of 2 to 30 unequal items; 5 and 160. **Exceptions.** none.
**For us.** readable now: yes | claims more: no | weak: no.
#### room for a field keeps the first record visible (1917)
**Statement.** For every list of records: in the columns that one cut field of the first record takes, a field is shown and not only the count; the same if the record comes from a running program.
**Inputs.** 2 to 30 records; 5 and 100. **Exceptions.** none.
**For us.** readable now: no, the two marks and the example width need a word; `narrowest_open_record(xs)` | claims more: no | weak: a field is seen by a `=` in the text; no value drawn has one.
#### equal fields share space, left first (2301)
**Statement.** Two fields of equal need get equal room, and an odd column goes to the left one.
**Inputs.** Records of two texts, 160 in all; 4 and 64. **Exceptions.** none.
**For us.** readable now: yes | claims more: no | weak: no.

### Making it wider

#### stepping wider reaches the full probe value (2041)
**Statement.** For every value of a running program, twice in a list and one column too narrow: one step wider shows more; and a wrapper that is not printed changes nothing.
**Inputs.** Functions, errors, closures, folds; 5 and 100. **Exceptions.** none.
**For us.** readable now: yes, but these are two laws | claims more: yes, one step from one column below the full width is tried; it does not have to reach the full value | weak: no.
#### resizing crosses from fitting to wider (2386)
**Statement.** For every value and width: the budget that is found for the width gives a text that fits, and one more gives one that does not, unless all is shown.
**Inputs.** 4 and 500. **Exceptions.** none.
**For us.** readable now: yes | claims more: no | weak: no.

### What is shown is right

#### the display reads back with holes for cuts (2402)
**Statement.** For every cut value, pattern or type: with a hole for each `…` its text reads as the value with holes at the cut places.
**Inputs.** Data as one can write it, no negative numbers; 6 and 500. **Exceptions.** none beyond the inputs.
**For us.** readable now: no, 110 lines in `reads`; `text_with_holes(shown)` and `term_with_holes(shown)` | claims more: no | weak: yes, what was cut is taken from the shown term and not from the value, so a wrong item shown whole passes here; for lists the prefix law has it, for records and pairs nothing here does. (By reading.)
#### hidden element types are never display slots (1834)
**Statement.** For every list in 12 columns: the type of its elements, which is not printed, is forgotten.
**Inputs.** Lists, `::` and `@`; 6 and 80. **Exceptions.** none.
**For us.** readable now: yes, not from the name | claims more: no | weak: no.
#### inline data agrees with the full printer, even after cutting (2356)
**Statement.** For all plain data, whole or cut: the short way through the printer gives the text and the sorts of the full way.
**Inputs.** 8 and 200. **Exceptions.** none.
**For us.** readable now: yes | claims more: no | weak: no.

## #3605 Formatting never changes how an unfinished program is read

2 laws in `test/Test_FormatReading.re`. Both readable.

#### pretty keeps the reading, adds no blank lines and settles in one pass (302)
**Statement.** For every program, finished or not: formatting keeps the term, with its parentheses, and every token and comment; it adds no blank line; and formatting twice is the same as once.
**Inputs.** Broken, mistyped, cut off and whole programs, at the usual width and at 6 to 32 columns; 4 and 400 cases.
**Exceptions.** If the command refuses to format, the program is left as it is and passes. **Counted here at the head of #3649: 106 of 812 calls, 13 %**; no limit is set.
**For us.** readable now: yes, `check_format` is four named lines | claims more: no | weak: a formatter that refuses more and more would pass; the next law needs some success for a few forms only.

#### extra spaces disappear even with an unfinished tile (93)
**Statement.** For every unfinished form followed by a sum with too many spaces: formatting takes the spaces out and keeps a blank line.
**Inputs.** Seven surroundings and the openings of forms; 7 and 200; one in five a long line that must wrap. **Exceptions.** none.
**For us.** readable now: yes | claims more: no | weak: no.

## #3634 Reading a program from scratch takes a fifth less work

No new law; 2 change. Both readable.

#### editor-action fuzz: completion is regrouted and parsing reuses the right skeletons (test/Test_MakeTerm.re:157)
**Statement.** As in #2888, and besides: after the missing delimiters are filled in, putting in all missing holes once more changes nothing.
**Inputs.** 23 or so written programs, 1 to 8 edits; 5 (before 40) and 800. **Exceptions.** As before: programs for which filling in fails an assertion, a known open fault (line 169 at #3649).
**For us.** readable now: yes, but the name lost "a parse repeats itself", which is still checked | claims more: no | weak: no.

#### random texts (10), (20000) (test/Test_ParserAgreement.re)
**Statement.** As in #2884, and besides: the fast parser gives the same tree, or the same error at the same place, from the tokens as from the text. **Exceptions.** Texts that cannot be split into tokens.
**For us.** as in #2884.

## #3649 The random programs contain every form of the syntax

4 new laws and 7 changed. 10 readable, 1 not. The laws on typing order of #2888 now also draw the names of modules, also missing and wrong ones; their texts stay.

### Printing and reading

#### ReadBack: typed invalid input prints stably and reads back (test/Test_ReadBack.re:161)
**Statement.** As in #2903 and #3577; 6 and 200 cases.
**Exceptions.** Those of #2903, and a new one: in a signature in which a `;` is missing and one of five patterns of leftover pieces stands after it, only "the print can be read" is asked. The pull request says so: "Not repaired".
**For us.** readable now: no | claims more: yes. **Counted here over the suite (the quick and the full cases and a few examples): 101 of 224 programs, 45 %, are asked only not to fail in the one-line print, 99 of them because a delimiter is missing.** For these there is the print over several lines, once, unless line breaks matter | weak: that a second print of an unfinished program holds still is checked nowhere; a law of its own, "an unfinished program prints the same twice", would say so openly.

#### A signature keeps its members' types through conversion (test/Test_Menhir.re:3353)
**Statement.** For every type: converted from the fast parser's form and back as the type of a value, a type or a module in a signature, it is as when converted alone.
**Inputs.** Every form of type; 20 and 200. **Exceptions.** none.
**For us.** readable now: yes | claims more: no | weak: no.

### When two printed programs are equal (test/Test_Printed.re)

#### equal exactly when the prints read back are (720), changed by #2896
**Statement.** For every two programs: they count as equal in the tests exactly if their prints, read back, are the same program but for parentheses.
**Inputs.** Programs and small changes of them, some in forms that only evaluation makes; 2 and 500. **Exceptions.** none now: the order of a sum's entries, overlooked before, counts.
**For us.** readable now: yes | claims more: no | weak: no. *Most laws on printing rest on this one.*

#### the form of a term is a normal form (112); the forms of patterns and types are normal (121, new)
**Statement.** For every term: the form into which it is brought to be compared stays the same when it is made again; also with type names that shadow each other.
**Inputs.** 200 and 300; 200 and 500. **Exceptions.** none.
**For us.** readable now: yes | claims more: no | weak: no. *One law; the second is there because expressions seldom have large patterns.*

#### a type with shadowing equals its print read back (158)
**Statement.** For every type in which names shadow each other: it is equal to its print read back. **Inputs.** 140 (before 300) and 300. **Exceptions.** none.
**For us.** readable now: yes | claims more: no | weak: no.

### Modules and evaluation

#### Module and let bindings report the same mismatch in an expected type (test/statics/Test_Statics_Modules.re:1705, new)
**Statement.** For every type T: `module B = {type T = Int} in 1`, expected to be of an outer `B.T = T`, has the same errors as with `let` for `module`.
**Inputs.** 8 and 100 types; the rest is one fixed program. **Exceptions.** none.
**For us.** readable now: yes | claims more: yes, one program with one type drawn; the name sounds as if any bindings were meant | weak: it compares the two, so if both lose the error it passes; the example "A lowered module binding retains its type mismatch" has that.

#### Remembering comparisons does not change an answer; "… for module and signature items" (test/evaluator/Test_Evaluator_Incremental.re:2572, second new)
**Statement.** For every program and small change of it: comparing with remembered answers says "equal" of the same parts as comparing without.
**Inputs.** 50 (before 200) and 2,000; members 50 and 200. **Exceptions.** none.
**For us.** readable now: yes | claims more: no | weak: no.

#### An entry is of the program's expression: "random programs", "random expressions" (test/evaluator/Test_Evaluator_ProgramEntries.re:46, 57)
**Statement.** As in #3655. **Inputs.** 2 and 500 running programs, now with types of modules, for which the known fault is repaired; 60 and 1,000 any expressions. At least 5 must have a changed expression. **Exceptions.** none now.
**For us.** readable now: yes | claims more: no | weak: no.

## #3551 Progress and preservation for complete programs

1 law, from `finish/named-properties` (42249a212e, the same commit as `pbt/never-stuck`). Readable.

#### Progress and preservation for complete programs (test/evaluator/Test_TypeSafety.re:717)
**Statement.** For every program without a type error, a hole or a `?`: its elaborated form has its type; each step keeps the type and brings no type error; the run ends in a value of that type; nothing that is computed and thrown away on the way is stuck, and every `test` gives a `Bool`. The same holds, but for the steps, after an edit that leaves the program complete.
**Inputs.** Random running programs; 80 in the full tests, with 20 edits each, most of which put a literal where another type is expected; 1 program and 1 edit in the quick ones. At least 20 programs and 50 edits must be compared.
**Exceptions.** Looked at are the first ten steps and then every fifth, up to 40. Not stepped: programs that use a built-in function. Left out: runs over 100,000 steps; operations without a value for some arguments (`1 / 0`), which are never drawn; a program that breaks the law and has one of the pinned faults (types of modules outside their scope, a member's annotation, a member named as its value's field, `option_bind`). **Counted here: 57 of 80 programs compared, 10 of them stepped to the end, 534 of 1,600 edits compared, 1 excused by a known fault.**
**For us.** readable now: yes, the model for the others: `is_complete`, `elaboration_keeps_type`, `preservation`, `progress`, `nothing_stuck_inside` | claims more: no, the head of the file states every exception | weak: a pinned fault excuses the whole program, whatever broke; a largest number of such cases (today 1) would close that. The pull request took out one rule of evaluation at a time, and the law failed for each.

## In work: progress and preservation for all programs

1 law, from `pbt/progress-for-all` (c6f5997789, Dec 27). It takes the place of the law above. Readable.

#### Progress and preservation for all programs (test/evaluator/Test_TypeSafety.re:517)
**Statement.** For every program, also with holes, `?` and type errors: it can be elaborated, and the elaborated form has its type; each step keeps the type; and where no step is left, there is a value, or an expression that waits for a reason from one list: a hole, a failed conversion, a marked error, an unbound name, an operation without a value. The same for all that is computed on the way, and, but for the steps, after an edit, evaluated with what is remembered from before.
**Inputs.** Random programs, 70 % with stuck parts and 70 % with unknown types; 1 and 80, with 1 or 2 edits. At least 20 programs and 50 edits must be compared.
**Exceptions.** At most 40 steps, and none beyond a size of 3,000; edits that run over 100,000 steps; two pinned faults of modules, and only if it is the type that is wrong. **Counted: 79 of 80 programs compared, 37 of them with an error, 23 stepped to the end; 158 edits; 1 program and 2 edits excused by a known fault.**
**For us.** readable now: yes, by the same names as the law above; the list of reasons (`Final.re`, over 300 lines) is long, but its type `reason` says it in five words | claims more: **yes**, the head says that the law for complete programs "is the special case without marks, holes or `?`". It is not: in a complete program a conversion must never fail, and here that is a reason as any other; nor is it asked any more that a step brings no type error | weak: **yes, planted**: a match that takes the entries of a tuple in the wrong order turns `let (x : Int, y : String) = (1, "a") in x + 1` into `"a":Int + 1`. The law for complete programs rejects that program, this one accepts it. The random run found the fault all the same, by other programs. To ask of a complete program that no conversion fails would close it; or both laws stay.

## Proposed for #3447: HTML

2 laws in `test/Test_HazelDOM.re` (commit 65fefbfb2c). Both readable.

#### every value of type HTML is drawn without a marked hole (1022)
**Statement.** For every value of the type `HTML`: it is drawn, and nothing in the drawing is marked as an error.
**Inputs.** Values made by following the type itself, so a new constructor is drawn too; lists up to three long and three deep; 100 and 300. **Exceptions.** Truth values are always `true`; handlers and messages are one fixed function and number.
**For us.** readable now: yes | claims more: no | weak: no; that the right thing is drawn is not claimed.

#### every value of type Attr is read (1030)
**Statement.** For every attribute: put on a `Span`, it leaves something there: an attribute, a property, a style, a handler or a hook.
**Inputs.** As above; 100 and 300. **Exceptions.** Flags that are `false` and empty lists, which rightly leave nothing (stated).
**For us.** readable now: yes, `leaves_a_trace` is what is checked | claims more: a little, "is read" is "leaves a trace" | weak: an attribute drawn under the wrong name passes. (By reading; not tried against the examples of the file.)

## Only wished for

Laws that a comment or a pull request names as missing, or that are written and do not run.

**Printing and reading**
- *What does not read back yet, does.* For a hole joined by a keyword, a piece of a hole that opens with `(`, an item split out of a module: today only "no failure" is asked (`test/ReadBack.re:69, 95, 126`, `TODO(#2856)`).
- *An unfinished program prints the same the second time* (`test/ReadBack.re:218`, the same `TODO`): rules of a `case` in an open parenthesis do not yet.
- *A signature without one of its `;` reads back* (#3649, "Not repaired"): a term does not say which `;` were missing.
- *Filling in the missing delimiters never fails* (`test/Test_MakeTerm.re:169`, `KNOWN OPEN`): it raises where only the first delimiter of a form was wrapped, `{let} x = 1 in 2`.
- *Completion roundtrip at every seed* (`test/Test_RoundtripFuzz.re:349`, `KNOWN OPEN FAMILIES`): two families and seed 25 are open.

**Types**
- *An elaborated program has exactly the type of the program*: `check_elaboration_preserves_type(~exactly)` exists and is used for examples; a comment lists what stands against it (`test/statics/Test_Statics_Properties.re:55`).
- *Every elaborated part has the id of a part of the program* (line 310) and *a part checked alone has the type that it has in its place* (line 233): both written and switched off; the first fails for about 30 % of the programs.
- *The checker does not crash, also not by a stack overflow*: an overflow passes today (line 12, issue #1622).
- *What the function given to `option_bind` returns is checked* (#3551): waits for type hole inference.
- *Errors in derivation terms are marked* (#3651, "left out").

**Going through terms**
- The environments that functions carry while a program runs, and the type that a constructor remembers (#3661, "Not covered").

**Showing values**
- *One more column never shows less* does not hold: 16 of 43,485 neighbouring widths (#3587). It is stated there and no law says it.

**From this reading, named by nobody**
- *A law that passes says how much it compared, and has a least number for it.* The paste law, formatting and the broken programs of `Test_ReadBack.re` need it most.
