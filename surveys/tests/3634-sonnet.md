# The tests of #3634

Base: `origin/finish/lines-3634` (8ee93066d7) against `origin/try/format-keeps-reading` (17f98546bd).
"Tried" means run; "read" means read in the source.

## The maintainer's page

Worst first. "Tried" means run, "read" means read in the source.

### Holes

1. **The cold-read budget does not guard the speed-up** (tried: counts). It allows
   980,000 calls; the code takes 770,000. Taking the completion repairs out again
   gives 810,000 (deep regrout back) or 873,000 (rule-chain search back), and both
   pass. So does the old space splitting (808,000; only the paste budget notices).
   On my branch the budget is 800,000, which all three exceed. The three counts
   are measured; the budget test itself was not run with the new number.
2. **The one search through nested code can skip a tile's second child and no
   quick test or budget says so** (tried: `Segment.exists_deep` looking only into
   the first child; 10,451 quick tests pass). It decides "is this program
   finished?" and "is there a hole?", for example in `if a then (1 else 2`, where
   the unfinished part is in a later child (example by reading, not run).
3. **The printer can skip re-shaping a term with one hole made of pieces and
   nothing says so** (tried: `count > 1` changed to `count > 2`; quick suite
   passes).
4. **Regrouting only the top level after inserting missing delimiters is noticed
   by one typing test alone** (`Typing Order: Triggers` 51, with
   `f ^^probe(1 + 2)`), not by the new "completion is regrouted" law in its quick
   run of 5 cases (tried). Its full run on this mistake: not tried.
5. **Rule chains are hardly drawn** by the editor fuzz: 2, 0 and 6 times in 800
   cases (tried). Only two fixed tests in `CanonicalCompletion: wraps` notice a
   broken guard.

No fault of the program itself was found by anything I ran.

One suspicion, **read only, not run**: an agent's edit
`let (eval, x) = (1, 2) in` was probably refused before and is probably accepted
now. The new scan (`reserved_binder_garbage`, `find_reserved_binder`) forgets the
`let` when it meets `(`; the old text scan skipped punctuation. To check on the
base and on this branch with `Test_AgentTools.run_agent_action`. The description
does not mention that this pull request changes what an agent is refused.

### Exceptions

| exception | verdict |
|---|---|
| Cold MakeTerm budget headroom, 27 % | not justified; lowered on my branch |
| Editor fuzz assumes away any `Assert_failure` in completion | too wide: it excused 0 of 800 at three seeds; drop it (removal not tried) |
| Eight nested families may be quadratic on an edit | justified |
| Syntax and paste budget headroom, 7 % and 2 % | justified |
| Random texts that cannot be lexed are not compared, 13 % | justified |

### Which property noticed which planted mistake (quick suite and budgets)

| mistake | noticed by |
|---|---|
| no second completion pass | 83 tests, mostly `CanonicalCompletion` |
| later-pass anchors projected from the wrong list | `insertion-ordering` 1 |
| rule-chain guard `exists` to `for_all` | `wraps (edit-derived)` 0, 1 |
| no deep regrout after insertion | `Typing Order: Triggers` 51 only |
| replayed tokens lose start positions | `Tokens parse as their text does`, two fixed Menhir cases |
| replayed tokens lose end positions | the same and `random texts (10)` |
| one-shard `nibs` used for several shards | crash at load (`split_kids: index out of bounds`) |
| grout looked for at the top level only | `ExpToSegment`, four tests |
| comment or space forgets the binder | `insert of let eval` only |
| split tile not taken apart for the binder | `insert of let eval` only |
| search skips later children | **nothing** |
| pieces counted wrongly in the printer | **nothing** |

One seed (42). The planned runs at three seeds were not done, nor the full laws
on the planted versions.

| repair taken out | noticed by |
|---|---|
| shallow regrout | nothing (budget too loose) |
| rule-chain guard | nothing (budget too loose) |
| space-run shortcut | paste budget |
| lexing once, grout shortcut, one-shard `nibs`, one printer walk | not tried (run stopped) |

The scaling check was not run with any repair taken out; it is the likeliest to
notice the completion ones.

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
drop it (not tried).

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
pull request saves. The stale rule only fires below 735,000. Lower it to 800,000
(done on my branch).

**Random texts: texts that cannot be lexed are not compared** (13 %). The fast
parser gives up on them before Menhir. Justified.

## Not tried

- Full laws and other seeds on the planted versions.
- Four of the seven repair removals; the scaling check on any.
- The agent's `let (eval, x)` case (my probe did not compile, then time ran out).
- A stricter law for `exists_deep`: comparing `Segment.deep_tile_complete` with
  `incomplete_tiles_deep` being empty in the editor fuzz is the candidate.
  Nothing for the printer's piece count.
- `make ci-test-perf`, the quick suite and format checks with the new budget.
