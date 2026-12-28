# Readonly sums and private values

I built `cut/10-readonly-private` on `cut/7-hidden-types`, merged through
`d35a9fddbf`. I found no existing Hazel program binding `private` or
`readonly` in the repository. Both words are now keywords. I added no
`hidden` keyword and dropped the examples that depended on it.

## Steps

| Commit | Change |
| --- | --- |
| `9ca62cb34f` | Merge the design programs and add the [plan](readonly-plan.md). |
| `ac044ea175` | Read and print item prefixes in both parsers. |
| `babfa75b83` | Keep patterns on the hidden member and check pattern coverage. |
| `38ec2aed09` | Infer a readonly signature and omit private bindings. |
| `5eca6aefa7` | Explain constructor use, private access and escaping paths. |
| `b713f58daf` | Add completion, the inspector view, tests, [documentation](modules.md) and the [Count slide](../hazel-programs/docs/reference/readonly.hz). |
| `745c416e2c` | Share the sum and literal helpers, shorten quick tests and format. |
| `f67ebd04be` | Document public paths. The upstream branch also counted the new intentional error in example 29. |
| `6c8a31c6d9` | Check public type definitions for private paths as well as values. |
| `68aaedabe3` | Preserve ordinary recursive constructor names and check the expanded grammar table. |

## Answers and choices

The [design suite](../test/statics/Test_PrivateTypesDesign.re) now checks
72 programs. These are the differences from the original proposed answers.

- In the two examples with `? => 1` and `Count(?) => 1`, evaluation stops
  at a case on `Count(3)`. The same happens with an ordinary sum. I kept
  the proposed `1` as an alternative in the table. I recommend the same
  hole behavior for both kinds of program.
- In `M.read(Count(true))`, a local constructor of `U` wins. The result
  is a mismatch between `U` and `M.T`. I recommend keeping ordinary lookup
  ahead of the readonly hint, as requested.
- Bare `Count(-1)` and `M.make(1) == Count(1)` now explain pattern-only
  use and suggest `M.make`. Trying to show a readonly sum through a new
  signature names the member and says the signature shows it. It omits
  the full definition from the earlier wording.
- Selecting an inferred private member names its owner. With a written
  signature omitting it, the client sees the ordinary missing-member error.
  The earlier `private type` example is now an error, as is `private module`.

I recommend rejecting a public value or type that requires a hidden path
through a private binding. For example, a public `type X = p.T` needs a
public name for the module owning `T`. The checker points to the escape.
Publishing `module P = p` before a public value makes the path usable.

## Reuse and size

The last-binding calculation in `ModuleHelpers.exported_names` still decides
which members survive shadowing. The checker uses the public subset for
scope, alias tracking and export uses. A closed signature retains omitted
names for diagnostics only. The ordinary scope walk reports a lost path
to the same helper for bindings, module values and type definitions.

A hidden member carries an optional sum. `Typ.pattern_head` first uses
`unfold_recursive` to preserve ordinary names, then uses the existing
signature, application and recursion helpers to open a readonly path.
Constructor checking, coverage and completion all use this view. Expressions
use ordinary lookup. Only a failed lookup needs the diagnostic search for
a maker. It checks the public function's sibling references in the closed
signature and rejects inputs mentioning the result type.

The editor uses the existing sort of the slot before a partial keyword.
Until a prefix is complete the item can still look like a bare expression.
Elaboration removes the modifiers, preserving the private binding for
evaluation. The stepper and probes check the resulting values.

Against `d35a9fddbf` the source diff adds 1,195 lines and removes 482.
Changing the six item forms affects typed trees, two parsers, printing,
traversals, equality, substitution and editor consumers. The term, parser
and printer directories alone account for 608 additions and 329 removals.
The net source increase is 713 lines.

## Evidence

I extended the parser generator and shrinkers to carry modifiers and
shared the evaluator's literal generator with the new well-typed clients.
They vary the payload, constructor, parameter, signature, alias and pattern.
The generated observation is a client result. Returning the module itself
would change its signature when the private member becomes public.

The three laws passed 80 cases each at seeds 42 and 606. With seed 42 all
three quick tests detected their respective mutations on the first example.

```
module M = {
  readonly type T = + Count(Bool);
  private let y = false;
  let value : T = Count(y)
} in
module N = M in
let Count(n) = N.value in n
```

- Returning the input type without opening the sum broke readonly removal.
- Dropping the private binding before evaluation broke private removal.
- Omitting the prefix when printing broke the two-parser round trip.

The previous generators lacked modified items. The erasure laws cannot
check diagnostics on rejected programs. The design examples cover those.
The existing parameterized constructor test caught an over-eager unfolding
that changed the displayed name of `Tree(Int)` without changing its value.

I ran `@check`, `make fmt`, `make ci-check` and `make ci-test-perf`.
All 15 performance budgets passed. The one `make ci-test-quick` run
reported 11,176 tests, 18 skips and two failures. I fixed the recursive
name and updated the grammar coverage guard for the two added labels.
The 787 affected checks then passed, including both failures. The slide
also passed the backup-text reparse test. I did not repeat the whole quick
suite or run the full slow suite.

With four cores and 6 GB available I used two quick shards. Timing CPU
between opening and closing each Alcotest log gave 2.13 seconds for the
89 new quick cases in the final focused run, with the longest at 0.12 s.
The smaller run before the last change took 3.35 seconds, maximum 0.30 s.
The printing law draws one quick case and each removal law draws three.

## Performance

I ran `bench/perf-compare.sh` once at `68aaedabe3` against the
`origin/dev` merge base `703df124a2`. Across 77 programs the evaluator
took 3,531,579 steps, down from 3,535,451. These were all significant
changes. The comparison includes the changes that preceded this branch.
The base does not understand the new syntax, so step counts on the new
slides do not establish a speedup.

| Program under `hazel-programs/docs` | Base | Head | Change |
| --- | ---: | ---: | ---: |
| `reference/hidden-types.hz` | 1,568 | 818 | −47.8% |
| `reference/module-signatures.hz` | 3,176 | 2,401 | −24.4% |
| `b2t2/errors-using-tables-midfinal.hz` | 1,539 | 1,217 | −20.9% |
| `reference/modules.hz` | 1,807 | 1,505 | −16.7% |
| `reference/readonly.hz` | 510 | 462 | −9.4% |
| `reference/adts.hz` | 4,881 | 4,792 | −1.8% |
| `b2t2/errors-malformed-tables.hz` | 1,214 | 1,194 | −1.6% |

Editor calls rose 1.4% on the 100-binding edit and 1.2% on the 500-binding
edit. The hidden-types report records almost identical call counts. No
timing or editor call count crossed the report's significance threshold.
The incremental work comparison used the base's own harness because its
cache lacks the `reused` field.

### Slower medians

I reran the two existing timing bundles side by side for one round of
seven repetitions. All figures below are medians in milliseconds.

| Measurement | Five rounds, base | Five rounds, head | Paired base | Paired head |
| --- | ---: | ---: | ---: | ---: |
| Check a 500-binding edit | 152.6 | 165.5 | 120.4 | 136.2 |
| Paste a 256-item list | 12.1 | 21.6 | 19.4 | 13.4 |
| Incremental eval-bench | 523.3 | 693.8 | 733.5 | 789.1 |

The paste result reversed. The slower medians for checking the large edit
and incremental evaluation persisted. The five-round ranges overlap. For
the large edit the base ranged from 134.0 to 164.2 ms and the head from
103.8 to 209.6 ms. For incremental evaluation the ranges were 476.4 to
1,049.3 ms and 504.2 to 1,096.2 ms. These are worth tracking. This
comparison cannot attribute those differences to the two modifiers.

## Suggested issue

**Let module authors expose patterns while controlling construction**

A teacher should be able to enforce a lower bound in `Count.make` while
students inspect a count by matching `Count(n)`. A public sum also lets
students construct negative counts, and a fully hidden type prevents the
pattern. Give authors a way to publish the patterns, keep helper values
local and explain construction errors at the constructor.

## Suggested pull request

**Add readonly sum types and private let bindings to Hazel modules**

Allow `readonly type` in a module or a signature and `private let` in a
module. Keep hidden path identity and use the expected type to check and
complete patterns. Explain which maker to call when one is available.
Include the Count example, generated erasure and printing checks, and
tests for coverage, private paths, stepping and probes.
