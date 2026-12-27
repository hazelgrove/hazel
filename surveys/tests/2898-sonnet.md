# Reading of the tests: #2898 (module bindings and computed projections after evaluation)

Base read: `pbt-split/A6.4` (373f33cd5b) to `finish/lines-2898` (97b30650b8).
First version: approach, inputs, exceptions. The planted mistakes follow.

## For the maintainer

1. **The promise is broken for a lowercase module as soon as the program runs.** (tried)

   ```
   fun y -> module m = 1 in m
   ```
   shows `fun y -> (let m = 1 in m)`. So does stepping inside
   `module m = {let z = 1; module n = {let y = z}} in m.n.y`: after the first
   step it reads `let m = …`, and `let n = …`. The same happens to
   `module n = M` inside a `{ … }` module.

   Cause: the printer knows a lowercase module by a second id on its name.
   `Exp.replace_all_ids` (`src/language/term/Exp.re:700`) gives every node one
   new id and drops the second. Evaluation ends with it and each step uses it.
   So the newest commit works only on a program that was never run. A
   capitalized `module M` is unharmed, because the printer also goes by the
   capital.

   What dev does (read): prints `let` for every module, capital or not.

   Repair (tried in my copy, not committed): in `Exp.replace_all_ids`, a node
   with ids `[id, MPat.module_name_id(id)]` gets `[new, module_name_id(new)]`
   (export `module_name_id` in `MPat.rei`). With it the new law passes 200
   cases at seeds 42 and 1 and the stepping probes show no `let m`.

2. **No random test reaches the new module code.** (measured) In the full run
   the lowercase-module branch is taken once, the capital-marked one five times,
   all from hand-written examples, and the ascribed-module branch never. The
   only test of a lowercase module stops after elaboration and looks only at the
   outermost word, so it could not see hole 1.

3. **A comment says "A literal is none" (no field name): true, but a literal
   without its parentheses still does not read back.** `t. 1`, `t. 1.5`,
   `t. true`, `t. ()` read as a broken label `1`, not as `t.(1)`. (tried) I
   found no step that takes the parentheses off a label, so I saw no user
   program that shows it.

## 1. The approach

The promise, in one sentence: what you see after running a program still says
`module` where you wrote `module`, and `t.(x)` where you wrote `t.(x)`.

Two properties would make somebody believe it:

* A module stays a module: for any program, after elaboration, after each step
  and in the result, what is printed and read back binds no module's name with
  `let`. The judge is the parser and the names in the source, not the mark that
  the printer goes by.
* A computed projection stays computed: for any expression `e`, `t.(e)` printed
  and read back is `t.(e)`, also once the parentheses are gone.

The pull request has neither. It has examples (read):

| test | asks | less than the promise because |
|---|---|---|
| elaborated module binding | `module M = 1 in M` prints and reads | not evaluated; `M` is capital; the definition is a literal |
| elaborated lowercase module | the outermost term read is a module `m` | not evaluated or stepped; definition and body are not compared |
| recursive module hides fix | the text has no `fix ` | only that word |
| names after a dot | `(x)`, `(C)`, `(float_mod)`, `.C`, `((x)=1)` | five chosen forms, never evaluated |
| float spelled as a name | four printed texts | never read back |
| module items print whole | parse, print, same text | parsed terms only, never elaborated |
| expression in a type | the text contains what the expression prints alone | a containment: any other damage around it passes |

The round-trip properties already there print terms that came from the parser,
where there is no `let` of a module, so they cannot reach `module_binder`.

## 2. The inputs, measured

I put a marker in each new branch of `ExpToSegment.re` and ran the whole test
program once, slow laws included (about 11,000 tests; counts are times the
branch was taken).

| branch | taken | in how many tests | random properties that reach it |
|---|---|---|---|
| `let` printed as `let` | 188,726 | 374 | many |
| module binder, marked, lowercase | 1 | 1 (example) | none |
| module binder, marked, capital | 5 | 3 (examples) | none |
| module binder, capital without the mark | 0 | 0 | none |
| module binder with an ascription | 0 | 0 | none |
| dot: name gets parentheses | 7 | 3 (examples) | none |
| dot: float spelled as a name | 3 | 1 (example) | none |
| dot: literal or parentheses stay bare | 21 | 5 | none seen |
| dot: operator facing the dot, parenthesized / bare | 14 / 332 | 4 / 7 | none seen |
| signature `let` with a type | 4,999 | 60 | the implicit-quantification law (3,870) |
| the same with ascriptions hidden | 70 | 4 | none |
| a sum as an item's type | 669 | 43 | MenhirFuzz (5), printed-terms-read-back |

Never drawn: a program that is elaborated or run and then printed with a module
in it; a lowercase module; a projection by an expression that is then evaluated.
`gen_program` draws modules, but their names are capital and its programs end in
a number, so a result never holds one.

Delete and Backspace, selections and order of actions do not enter: the change
is in printing only.

The full run had three failures, all `MenhirCorpus` (`cards.hz`, `probes.hz`,
`tables.hz`). It compares two parsers on the shipped programs, and this pull
request changes neither a parser nor a program (read, not run on the base).

## 3. The holes

Planting follows.

## 4. The exceptions

**E1. "The body of the module can still show the internal sequence of lets."**
Every `{ … }` module that is shown unfinished:
`module M = let x = y in (x=x) in M.x`. It also excuses more than the sequence:
type members are gone (`{type T = Int; let x : T = y}` shows as
`let x = y in (x=x)`), and so is the module's signature. A user would call it
tolerable at best: it is not what they wrote, but it names the values right.
Repair: elaboration would have to keep the module's shape for display. Verdict:
justified for this pull request; say in the description that types and
signature are dropped too.

**E2. Only a name, ascribed or not, prints as `module`** (`_ => None` in
`module_binder`). Nothing else is made by `MPat.to_pat` from a name (read).
Verdict: justified.

**E3. A capital name prints as `module` without the mark.** `let M` reads as a
constructor pattern, so no `let` could say it. Verdict: justified. It also
hides hole 1 for every capital module.

**E4. After a dot, a literal, `()` or parentheses stay bare** ("A literal is
none"). Parentheses are right. A bare literal reads back as a broken label
(`t. 1` is not `t.(1)`), tried for `1`, `1.5`, `true`, `"a"`, `()`. The unit
test "A float spelled as a name" expects `t. 1.5` and never reads it. Both are
errors in a program, so a user loses little. Verdict: too wide. Narrow it to
`Parens` only (`(None, None, Parens) => kids`, everything else enclosed) and
read the four expected texts back.

**E5. A float spelled as a name keeps its parentheses** (`t. (infinity)`).
Verdict: justified.

**E6. A signature item's own types show also with ascriptions off.** An item
`let x : Int` without its type would say nothing. Verdict: justified.

**E7. A sum as an item's type has no parentheses.** The item ends at `;` or `}`.
Verdict: justified.

## What is on this branch

`test/Test_ExpToSegment.re`, suite "ExpToSegment: Module bindings and computed
projections": the two properties above.

* "a module stays a module" **fails on the pull request** (hole 1), on the first
  case at seeds 42, 1 and 2, quick and full.
* "a computed projection stays computed" passes (500 cases at seeds 42, 1, 2).
  It leaves the bare form of literals out (E4), in `is_bare_literal`.

Reused: `QCheck_Util.gen_program` and `arb_exp`, `single_step`,
`Test_Menhir.same_term`, `QuickAndSlow.law`. By hand: the renaming of some
modules to lowercase and a lowercase module around each program, as no
generator draws one.
