# Reading of the tests: #2898 (module bindings and computed projections after evaluation)

Base read: `pbt-split/A6.4` (373f33cd5b) to `finish/lines-2898` (97b30650b8).
"Tried" means I ran it, "measured" that I counted it in a full run, "read" that
I only read the code.

## For the maintainer (worst first)

**1. A lowercase module turns into `let` as soon as the program runs.** (tried)

```
fun y -> module m = 1 in m
```
evaluates to `fun y -> (let m = 1 in m)`.

```
module m = {let z = 1; module n = {let y = z}} in m.n.y
```
shows `let m = …` and `let n = …` after the first step. `module n = M` inside a
`{ … }` module shows as `let n = M`. (Printed with function bodies unfolded.)
So the promise holds only for a program that was never run. By the comment on
`module_binder`, the `let` form can also mean something else, as `let` may
quantify the definition (read).

* Cause (tried): the printer knows a lowercase module by a second id on its
  name. `Exp.replace_all_ids` (`src/language/term/Exp.re:700`) gives each node
  one new id and drops the second. Evaluation ends with it and steps use it.
* A capital `module M` is unharmed: the printer also goes by the capital.
* Dev (read, not run): prints `let` for every module.
* Repair (tried, not committed): in `replace_all_ids`, a node with ids
  `[id, MPat.module_name_id(id)]` gets `[new, MPat.module_name_id(new)]`, and
  `MPat.rei` exports `module_name_id`. With it the new law passed 200 cases at
  seeds 42, 1 and 2, the stepping probes showed no `let m`, and the quick suite
  (10,266 tests) and the printing suites in full passed at seeds 42, 1 and 2.

**2. No random test reaches the new module code.** (measured) In the whole full
run the lowercase branch is taken once, by the pull request's own example. That
example stops after elaboration and looks only at the outermost term, so it
could not see hole 1.

**3. Two branches of `module_binder` are tested by nothing.** (measured)
* The ascribed one (`Asc(inner, t)`) is never taken. Deleting it, or dropping
  the ascription in it, cannot be noticed. In my probes elaboration had already
  removed the module's signature, so it may be dead code (read, not proven).
* A capital name without the mark (`Token.is_ctr`) is never met. That half of
  the guard can be deleted with no test noticing, although it is what keeps
  `module M` right after evaluation.

**4. Exception not justified as it stands: bare literals after a dot.** `t. 1`,
`t. 1.5`, `t. true`, `t. "a"`, `t. ()` read back as a broken label, not as
`t.(1)`. (tried) A unit test expects `t. 1.5` and never reads it. I found no
step that removes parentheses from a label, so I have no user program that
shows it.

## 1. The approach

The promise: what you see after running a program still says `module` where you
wrote `module`, and `t.(x)` where you wrote `t.(x)`.

Two properties would make somebody believe it:

* **A module stays a module:** after elaboration, after each step and in the
  result, what is printed and read back binds no module's name with `let`. The
  judge is the parser and the names in the source, not the printer's mark.
* **A computed projection stays computed:** `t.(e)` printed and read back is
  `t.(e)`, also with the parentheses gone.

The pull request has neither, only examples (read):

| test | asks | why it is less than the promise |
|---|---|---|
| elaborated module binding | `module M = 1 in M` prints and reads | not run; capital; literal definition |
| elaborated lowercase module | the outermost term read is a module `m` | not run; definition and body not compared |
| recursive module hides fix | the text has no `fix ` | only that word |
| names after a dot | `(x)`, `(C)`, `(float_mod)`, `.C`, `((x)=1)` | five chosen forms, not run |
| float spelled as a name | four printed texts | never read back |
| module items print whole | parse, print, same text | parsed terms, never elaborated |
| expression in a type | the text contains what the expression prints alone | any damage elsewhere in the text passes |

The older round-trip properties print terms that came from the parser, where no
`let` stands for a module, so they cannot reach `module_binder`.

## 2. The inputs (measured)

One run of the whole test program, slow laws included, with a marker in each new
branch. Counts are times the branch was taken.

| branch | taken | tests | random properties that reach it |
|---|---|---|---|
| `let` printed as `let` | 188,726 | 374 | many |
| module, marked, lowercase | 1 | 1 (example) | none |
| module, marked, capital | 5 | 3 (examples) | none |
| module, capital without mark | 0 | 0 | none |
| module with ascription | 0 | 0 | none |
| dot: name gets parentheses | 7 | 3 (examples) | none seen |
| dot: float spelled as a name | 3 | 1 (example) | none |
| dot: literal or parentheses stay bare | 21 | 5 | none seen |
| dot: facing operator, parenthesized / bare | 14 / 332 | 4 / 7 | none seen |
| signature `let` with a type | 4,999 | 60 | implicit-quantification law (3,870) |
| the same, ascriptions hidden | 70 | 4 | none seen |
| sum as an item's type | 669 | 43 | MenhirFuzz (5), printed-terms-read-back |

Never drawn: a program with a module that is elaborated or run and then printed;
a lowercase module. `gen_program` draws modules, but with capital names, and its
programs end in a number, so a result holds none. Selections, order of actions
and Delete against Backspace do not enter: the change is in printing only.

That run had three failures, all `MenhirCorpus` (`cards.hz`, `probes.hz`,
`tables.hz`). It compares two parsers on shipped programs, and this pull request
changes neither (read). I did not run it on the base or without the markers.

## 3. The holes, and which property noticed what

| mistake | noticed by | how I know |
|---|---|---|
| the mark is lost on running (the real fault) | only the new law "a module stays a module", on its first case at seeds 42, 1, 2 | tried |
| ascribed-module branch removed or drops the ascription | nothing: never executed | measured |
| `Token.is_ctr` removed from the guard | nothing: the case never occurs | measured |

**The planted mistakes were not run.** I wrote and built 17 of them (each repair
of the pull request taken out, and ten likely mistakes), then was asked to
finish. So for these I make no claim about what notices them:

* module: the `ModuleExp` redirect out; the mark out; `is_ctr` out; every
  variable a module; ascribed is no module; ascription dropped.
* dot: a name bare; a float name bare; parentheses enclosed twice; the facing
  side swapped; an operator never enclosed.
* signatures: ascriptions hidden in items; item type not parenthesized; the
  `Sum` case out; `f_sig` out; item types not cleaned; named pattern bare.

## 4. The exceptions

**E1. "The body of the module can still show the internal sequence of lets."**
An unfinished `{ … }` module shows as `module M = let x = y in (x=x) in M.x`.
It excuses more than the sequence: type members are gone
(`{type T = Int; let x : T = y}` shows the same `let x = y in (x=x)`), and so is
the module's signature. How often: not counted. A user: tolerable at best.
Repair: elaboration would have to keep the module's shape for display.
**Justified here**; the description should say that types and signature drop.

**E2. Only a name, ascribed or not, prints as `module`** (`_ => None`). I know
of nothing else that `MPat.to_pat` makes of a name (read). **Justified.**

**E3. A capital name prints as `module` without the mark.** `let M` reads as a
constructor pattern. **Justified**, but untested (hole 3), and it hides fault 1
for capital modules.

**E4. After a dot, a literal, `()` or parentheses stay bare** ("A literal is
none"). Right for parentheses, wrong for the others (fault 4). Taken 21 times,
in 5 tests. A user loses little: both forms are errors. **Too wide:** keep only
`Parens` bare and enclose the rest, then update the expected texts to ones that
are read back (not tried).

**E5. A float spelled as a name keeps its parentheses.** **Justified.**

**E6. A signature item's own types show also with ascriptions off.** An item
without its type would say nothing. **Justified.**

**E7. A sum as an item's type has no parentheses.** The item ends at `;` or
`}`. **Justified** (read).

## 5. The faults

1. Lowercase module printed as `let` after running: above. From this pull
   request's newest commit not holding; dev prints `let` for all modules (read).
2. Bare literal after a dot: above. Dev also leaves such a literal bare (read).
3. Seen beside, not this pull request's printing: `let x = 2 in (a=1).(x)`
   steps to `(a=1). (2)` but evaluates to `(a=1). (x)`, with `x` unbound in what
   is shown. Tried on the pull request with my repair; not tried on dev, cause
   not looked for.

## The tests on this branch

`test/Test_ExpToSegment.re`, suite "ExpToSegment: Module bindings and computed
projections":

* "a module stays a module": **fails on the pull request** (fault 1). It passes
  with the repair. It commits no source change.
* "a computed projection stays computed": passes, 500 cases at seeds 42, 1, 2.

What they leave out: the first asks only that no `let` binds a module's name, so
a wrong definition, body or signature passes; it takes six steps and 40 cases
in full, 3 in quick, about 1 s of work a case. The second leaves out bare
literals (`is_bare_literal`, E4) and draws `e` at size 3.

Cost in the quick suite: not measured cleanly. Run alone on the unrepaired code,
the two quick laws took 2 to 3.5 s including a failure and its shrinking. That
may be over the 0.5 s a quick test should take; time the module law after the
repair and move it to the full tests if so.

Reused: `QCheck_Util.gen_program` and `arb_exp`, `single_step`,
`Test_Menhir.same_term`, `QuickAndSlow.law`. By hand: renaming some modules to
lowercase and putting each program in a lowercase module, as no generator draws
one.

## What I did not try

The 17 planted mistakes; any run on dev or on the base; the editor in a browser;
`make ci-check` and `make ci-test-perf`; the repair of E4.
