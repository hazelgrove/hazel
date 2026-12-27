# What we are going to have: the laws of the open pull requests

Written from the code of each pull request at its head, not from names or comments. A law is what goes to `QuickAndSlow.law` or `QCheck.Test.make`, also through a helper. Unless said otherwise, `QuickAndSlow.law` runs `quick` cases in the quick suite and `count` in the full one, of larger programs where there are `slow_cases`.

Two things hold for all of them. The cases that a law assumes away (`QCheck.assume`) are not limited: QCheck only warns if nearly all are. And the numbers that a law reports of its "aims" bind only where the aim has a `minimum`; without one it is information.

"Planted": the fault was put into the code of that pull request and the law was run. "By reading": it was not tried.

<!-- SUMMARY -->
## #2888 Give the same program the same meaning however it was typed

29 laws: 18 in `test/Test_TypingOrder.re` (all new; `TO` below) and 11 beside it that change. 17 can be read in a minute, 12 cannot. The 4 laws of `test/statics/Test_ModuleDesign.re`, whose texts change a little, are with the reader of the modules.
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
**Exceptions.** Holes are overlooked, and so are the sorts of tokens in unfinished forms. An action that fails or raises counts as none. No projectors, no derivations. Pinned: it is known to fail with seven seeds (comment at line 347), and passes because the seed is fixed at 42.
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

