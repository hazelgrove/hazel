# The tests of #3634 (first version: approach, inputs, exceptions; planting follows)

Base: `origin/finish/lines-3634` (8ee93066d7) against `origin/try/format-keeps-reading` (17f98546bd).
"Tried" means run; "read" means read in the source.

## The maintainer's page

(to be completed after planting)

## 1. The approach (read)

Promise: reading a program gives exactly what it gave before (term, ids,
completion, errors, printed text), with about a fifth less work, and nested
programs take linear time.

What would convince a reader who knows nothing of the code:

| Needed | There | Judge |
|---|---|---|
| Menhir reads the replayed tokens as it reads the text | `check_lexed` in the random-texts law and `Tokens parse as their text does` | the text read whole: independent |
| Completion gives what the deep version gave | `completion_faults` in the editor-action fuzz | regrouting again changes nothing: the code about itself, but it is the right law for `~deep=false` |
| The nested growth is linear | scaling check, `make term` at exponent 1 | counts: independent |
| The work stays saved | three new call budgets | counts |
| The printer's two shortcuts change no print | the existing round-trip laws only | indirect |
| Shortcuts in `Trim`, `Tile.nibs`, `exists_deep` change nothing | existing laws only | indirect |

- Missing: nothing compares the completion's `shard_records` and `insertions`,
  which the reworked retry pass also produces (`was_incomplete` is now computed
  later). `completion_faults` looks at the segment alone.
- The description says new budgets count the work "of an edit". None of the
  three new ones does an edit: cold MakeTerm, cold syntax after statics, a
  paste into an empty editor. (read)
- The pull request also changes what an agent's edit is refused for
  (`reserved_binder_garbage`), which the description does not say.

## 2. The inputs (tried)

Counted by writing a line at each point of interest, in my own copy only.

**Editor-action fuzz** (800 cases; seeds 42, 1, 7):

| | 42 | 1 | 7 |
|---|---|---|---|
| assumed away (`Assert_failure`) | 0 | 0 | 0 |
| something unfinished | 551 | 527 | 539 |
| unfinished inside a child | 420 | 400 | 391 |
| second completion pass (calls) | 453 | 502 | 513 |
| rule chain wrapped into a `case` (calls) | 2 | 0 | 6 |

- Rule chains, the one thing the new `is_case_rule` guard decides, are almost
  never drawn.
- The quick run now has 5 cases (before 40): 2 unfinished ones, 4 second passes.
  It takes about 1.5 s of test time at 5 cases.

**Random texts** (20000; seeds 42, 1): 2609 / 2637 cannot be lexed and are not
compared (13 %). Of the rest, 8150 / 8022 parse (tree compared) and 9241 / 9341
do not (message and position compared). With `⧖`, which needs start offsets:
696 / 628 parse. With a numeric label `1=`, which needs both offsets: 3 / 5.

**Fixed texts** (`Tokens parse as their text does`): 9.

**Agent laws**: the new `if` operator is one of 7, so about 14 % of cases; the
quick runs have 5 and 8 cases. Both new forms (`"let if"` in a string, in a
comment) are ones that must be accepted. No random case must be refused.

**Budgets**: two programs (a chain of 100 `let`s, a list of 64 numbers), all
complete, no holes, no projectors, no modules, no unfinished code.

**Never drawn by the new tests**: Delete or Backspace against the budgets; an
edit or paste in the middle of a program; modules, derivations, projectors in the
budgets.

## 4. The exceptions

**Editor-action fuzz: `Assert_failure` is assumed away** ("KNOWN OPEN:
completing raises where a tile's first delimiter alone was wrapped"). Excuses 0
of 800 at three seeds (tried). It also excuses any assertion that completion
might newly fail, in a file whose subject this pull request changes. Too wide;
being tried below.

**Scaling: eight nested families may be quadratic on an edit** (exponent 2,
limit 2.45). Measured in a plain build (tried): 1.42 (signatures), 1.45 to 1.69
(the rest), against 1.45 allowed without the exception. `make term` and `syntax`
for the same families are held at 1 (0.92 to 1.07 measured), so the exception
does not hide a return of the old quadratic completion. A user sees slowness
only in code nested some 50 deep. Justified. Signatures would pass without it
here; CI's coverage build shifts fits by up to 0.3 (read), so I would leave it.
The seven removed MakeTerm families are confirmed linear; parens, lets,
ascribed and proof types now edit at 1.03 to 1.22.

**Budgets: allowed headroom** (tried):

| budget | measured | limit | unnoticed growth |
|---|---|---|---|
| Cold MakeTerm | 769,968 | 980,000 | 27 % |
| Cold syntax after statics | 327,220 | 350,000 | 7 % |
| Paste 64 items | 298,738 | 305,000 | 2 % |

Cold MakeTerm's is **not justified**: the headroom is larger than the fifth this
pull request saves. The stale rule only fires below 735,000. Lower it to about
790,000 (tried below).

**Random texts: texts that cannot be lexed are not compared** (13 %). The fast
parser gives up on them before Menhir. Justified.
