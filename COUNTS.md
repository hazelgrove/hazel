# #3649: what the properties say, and what they were run on

Not part of the pull request's change.

## Properties

Full run at seed 42. "Compared" means the whole statement was checked.

| Statement | Cases | Compared | Excused | Thrown away |
|---|---|---|---|---|
| Text typed with mistakes prints as text that reads as the same program | 200 | 195 | 4 line breaks, 1 only asked not to crash | 0 |
| Deleting a `;` in a module keeps every definition | 150 | 150 | 0 | 0 |
| A signature converted from the second parser keeps the type of each kind of member | 200 | 200 | 0 | 0 |
| The two parsers read the same printed program alike | 100 | 100 | not counted | 0 |
| A program of the second parser's grammar, converted and printed, reads back | 1000 | 1000 | not counted | 0 |
| The form of a term is a normal form (terms; patterns and types) | 300; 500 | 300; 500 | 0 | 0 |
| A type with shadowed names reads back from its print | 300 | 300 | 0 | 0 |
| `module` and `let` bindings of a module report the same mistake | 100 | 100 | 0 | 0 |
| A recorded entry is of the program's expression (typed programs; expressions) | 500; 1000 | 500; 1000 | 0 | 0 |
| The quick samples together draw every switched-on form of the grammar | one fixed sample, seed 42 | all | 9 forms switched off | |

The quick run takes 6 cases of the first property, and 100 grammar programs for
the typed-programs half of the entry property (before: 2 programs, about 2 s
each). By the generator's weights about 13 of the 100 are a module and 13 a
signature.

## Exceptions left

| Exception (text) | Count at 42 | Verdict | Reason |
|---|---|---|---|
| Layout changed where the missing delimiter was completed | 4 of 200 | justified | a display chooses its own line breaks |
| Only asked not to crash: a complete program with a stray keyword, a hole piece opening with `(`, or a split module item | 1 of 200; 20 of 2,000 small programs | to be repaired (older, #2856) | no text is known to read back |
| An unfinished program's second print is not compared | 96 of 200 are unfinished | tolerable (older) | the first print is compared |

Removed: the excuse for a missing `;` in a signature. With it narrowed, all 20
of 2,000 small programs it excused passed the law without it, and it excused
nothing in the full law at seeds 1, 7, 42 and 99.

## Known failing examples (named tests, "Known fault: ...")

| Text | Also on dev |
|---|---|
| `y : {let (_ = _) let` (a `;` is missing) | yes |
| `x : w {type` / `(?) Void` | yes |
| `x "a` / `b"` (a string left open across a line) | yes |
| `(type A = { let _ !!!; type o = Void; let _ } in 1` | dev reads its print differently too, in another shape |

A run at another seed can draw these and fail: seed 1 fails on the first.

## Planted mistakes

| Mistake | Noticed by | Not noticed by |
|---|---|---|
| Menhir grammar drops the type in `module M : T` | read-back, parsers agree | |
| Menhir conversion drops it | the signature property only | the other random laws |
| `MakeTerm` drops it | parsers agree (seeds 7, 42), typed read-back | quick run at seed 1 |
| printer drops the type of a `type` member | read-back, segment fixpoints | |
| `MakeTerm` reads `**.` as `*.` | full typed read-back, examples | quick random laws |
| printer drops the parentheses around a module name's type | nothing | everything |
| printer drops `paren_item_typ` for a signature's `type` member | nothing | everything |
| `ModuleHelpers.signature_label` drops a signature module's type | nothing seen | quick run; full run at seed 7 |
| the new parentheses rules removed (this round) | 3 examples; random read-back at 42 with 2,000 small programs | |
| casts of a `module` binding recorded at the wrong entry (this round) | the example "Forms of all kinds" | quick random entry law at seeds 1, 7, 42 |

The first eight rows are the reader's runs at seeds 1, 7, 42. The last three of
those may be harmless changes: no program is known that shows them.

## Found here, two programs

```
{module ? "a" "b"
```
printed as `{ module ? ("a" "b")`, which puts the two strings in one.

```
(x zz@<Int>
==. x
```
printed as `(x (zz @< Int >) ==. x`, which makes an application of `x`.

## Not tested

* Deleting with Delete against Backspace, selections, probes: no editing action changed.
* The budgets' and the interface check's failures on the base branch.
* The random entry law with the hinted-test repair removed.
* Which of the older repairs of this pull request a random law would find again.
