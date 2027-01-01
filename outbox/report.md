# Final results of partial builtin calls

3814/F18 | repaired 7b03bcd460 | A repeated name left from_lvs silently unapplied. The error now names the repeated label on the original call, preserving both values.
3814/F16 | repaired e123e861a4 | Refining a power estimate could form a product larger than the bit limit. The checker now bounds each refinement and resolves close calls by division.

I merged dev at `3287543dcb` and #3904 at `9e373053d2`, in that order, into `b013c93add`. The two merge commits are `65d4294c0d` and `cf6fa7aef6`. I used #3904's tuple checks and pair generator. The GitHub CLI had no login, so I checked the remote branches and searched the public GitHub API for earlier work.

## Would the law have found it?

The dedicated operations law could not draw this call. It chose equality, Int division and power, `int_mod`, `nth`, four string operations and five parsers. It had no generator of lists of label/value pairs. Separately, after #3904 the broader all-programs law can get a repeated name by chance via `test/statics/Test_Statics_Let.re:384`. That PR also adds a fixed example and a round-trip law that expected the unapplied call. The merge needed a test integration change first. #3904 returned a Boolean where #3814 now expects an optional reason.

Before changing either builtin implementation, I ran the widened law with `QCHECK_SEED=42 bash test/run_node.sh test TypeSafety 183,288,429-432,445`. Part 3 of 15 (432) failed with “progress: no reason to stop” on pairs `("c", 0), ("c", 0), ("b", 1)`. Part 2 (431) found the same fault on `color_mix(Transparent, Fade(Rgb(2147483648, 1, 0), 50.), 0.)`. The fixed example also failed and the inspector showed no mark. On the repaired code the positional input `from_lvs([("a", 1), ("a", 2)])` shows “The label "a" occurs more than once” on the call. The result editor displays the pairs as a table. The probe message is “repeated label "a"”.

## Builtin audit

I followed the primitive registry in `Builtins.re`, including the generated conversions and operators, the private list failures and the decoders behind the primitives. The table covers all 41 builtins I found with a domain failure on complete operands of the requested shape. The old column records which names the dedicated operations law could call directly. Every name in this table can now be drawn. A finite sample need not select every name.

| Builtins | Failure and displayed reason now | Old draws |
| --- | --- | --- |
| `from_lvs` | Repeated label, named by `RepeatedLabel`. Previously silent after #3904. | None |
| `head`, `tail` | `EmptyList` explains that the empty list has neither. | None |
| `nth` | `ListIndexOutOfBounds` says the index is outside the list. | Yes |
| `find` | `NoMatchingElement` says no element satisfies the predicate. | None |
| `assoc` | `MissingKey` says the key is absent. | None |
| `int_divide`, `nat_divide`, `sint_divide`, `int_mod`, `nat_mod`, `sint_mod`, `float_mod` | `DivideByZero` on a zero divisor. | Only `int_mod` and infix Int division |
| `int_power`, `nat_power`, `sint_power` | `NegativeExponent` for signed negative exponents. Int and Nat also give `IntegerTooBig` for a large exponent or result. | Only infix Int power |
| `string_match`, `string_replace`, `string_search` | `InvalidPattern` for a malformed pattern. | Yes |
| `string_sub` | `IndexOutOfBounds` for a range outside the text. | Yes |
| `string_unescaped` | `InvalidEscape` for bad escapes or unescaped quotes. | None |
| `int_of_string`, `sint_of_string`, `float_of_string`, `nat_of_string` | `InvalidOfString` for unreadable numbers. Nat also gives `NegativeNat` for a negative number. | Yes |
| `bool_of_string` | `InvalidBoolOfString` for text other than true or false. | Yes |
| `nat_of_int`, `nat_of_sint` | `NegativeNat` explains that Nat starts at zero. | None |
| `sint_of_int`, `sint_of_nat` | `IntegerTooBig` outside machine range. | None |
| `int_of_float`, `nat_of_float`, `sint_of_float` | `NonFiniteFloat` for NaN or infinity. Nat also gives `NegativeNat`, SInt gives `IntegerTooBig` on overflow. | None |
| `color_lighten`, `color_darken`, `color_saturate`, `color_rotate`, `color_with_lightness`, `color_fade`, `color_lightness`, `color_mix` | `IntegerTooBig` for an RGB component outside machine range, even through Fade. All eight previously stopped silently. Machine integers still clamp to 0 through 255. | None |

I distinguished these failures from a missing or ill-shaped operand. For instance, `to_lvs` needs a labeled tuple and `group_by_label` needs a string pivot. Their statics mark known violations. `project_labels`, `select_labels`, `omit_labels` and `omit_all_labels` require tuple data, and omission can wait on a label hole. These custom shape checks, `fst`, `snd`, `invert_ord`, `attr_map`, `html_map` and total operations are outside the partial-call table. An unboxing failure through an unknown type remains possible. Polymorphic equality has its own operator draws and `Incomparable` error. Float division uses IEEE results.

## Where the decisions live

- `LabeledTuple.get_duplicate_labels_base` already supplies duplicates in order of second occurrence. The tuple builtin uses its first result once and hands the name to `BuiltinsUtil.undefined_call`. Existing evaluation records and displays that same reason. The checker counts pairs bearing the reported name and the round-trip law checks the unchanged argument independently. Menhir now reads the payload as part of the error S-expression. This changes no export or saved setting.
- `BuiltinsADT.re:870` already decoded every color recursively. I extended it to distinguish overflow from missing data and kept its option projection for color readers. The evaluator consumes the reason through one wrapper. The judge uses the operand check in `Final.re` for holes and looks for an oversized RGB channel in the data.
- `partial_call` in `test/evaluator/Test_TypeSafety.re:1170` extends the generator formerly inside `operations_on_any_operands` at line 1169. It reuses `Test_LabelSoundness.re:3510` for independently repeated labels and values and `Test_Evaluator_Builtins_Lists.re:16` for integer lists. `test/Programs.re:525` supplies fixed failures that fit an Int position. It cannot draw both sides of these domains or vary the result type. The new table groups names by operand generators, including empty lists, missing keys, repeated labels, malformed text, signed and nonfinite inputs, out-of-range indices and holes. It draws large exponents beyond machine range to avoid allocating giant results.
- `FinalOps.re:8` already shifted the base before multiplication at the starting head. The exact cube in the finding therefore passed there. The remaining risk was unbounded refinement. I extended the same estimate. At precision p the rounded factors have at most p + 1 bits. A square and a further multiplication fit if three such widths fit. Otherwise, or beyond 1,024 bits of precision, the checker compares the half power to a quotient. In this branch the base has q + 1 bits, where q is the limit divided by the exponent rounded down and q is at least 1. The half power needs at most q times the exponent in bits. The exact fallback can use a limit-wide mask but never the oversized power. The existing wide-cube test only needs the leading bits.
- The original power law checked the answer alone. I extended it to check the size of each estimated product at small simulated limits. Seed 42 shrank the failure to 3 squared at a limit of 3 bits. The independent exact reference powers are small. I did not ask the evaluator to allocate the giant cube.

## Checks

At seeds 42, 3814 and 3904, each run with `QCHECK_LONG=1 QCHECK_LONG_FACTOR=10` passed 1,500 operations programs, 1,200 power cases and 1,600 pair round trips. I ran the seeds in parallel directly through `test/run_node.sh`. I also ran the TypeSafety and LabelSoundness groups with their slow tests at seed 42. All 461 and 536 tests passed respectively. The focused builtin, dynamic error and known-error parser tests passed.

`make fmt`, `make ci-check`, `make ci-test-perf` and `make test-quick` passed. The quick suite reported 15,319 tests with zero failures and four skips. The new inspector case took 0.0096 CPU seconds. The existing quick checks took 0.0854 seconds for operations, 0.0650 for the pair law and 0.0086 for power size. These are their full costs on this run. The four together took 0.1686 seconds. The performance checks passed 39 tests and 77 scaling families. I left the whole slow suite to the coordinator.

## Work counts

I ran `bench/perf-compare.sh "$(git merge-base HEAD origin/dev)"` once against `3287543dcb`. The measured source was `e123e861a4`. The report labeled it dirty because the outbox drafts were present. The command passed, with the following count increases.

Across 75 cold programs the evaluator took 3,090,257 steps against 3,090,240 on dev. Only two changed.

- `errors-using-tables-getonlyrow.hz` went from 1,773 to 1,808. Its filter leaves one student and `nth` requests the second. #3814's empty arm evaluates the remaining list and index and produces a marked call in place of bare `undefined`. The same increase of 35 appears after the edit when evaluated from scratch, from 1,774 to 1,809. The original cached step count went from 309 to 314. In a temporary build of the merged source, replacing the five list failure branches and their private bindings with dev's restored the cold count to 1,773.
- `docs/reference/tuples.hz` went from 6,715 to 6,697. #3904's silent stop took 6,696 on the merged branch. One extra step makes the error at the call.

All 110 comparable incremental evaluations had unchanged incremental steps and reused nodes. No stale results were found.

Of 111 V8 stage counts, 53 rose, 34 fell and 24 stayed equal against dev. All 111 matched the merged code at `cf6fa7aef6` exactly when I measured that code separately. Four increases reached the benchmark's reporting threshold.

| Stage | dev | Merged with dev's list branches | Merged and repaired |
| --- | ---: | ---: | ---: |
| Module syntax after edit | 295,813 | 295,813 | 302,439 |
| Nested function re-evaluation | 107,339 | 107,380 | 109,649 |
| Making a term from a 256-item tuple paste | 1,064,122 | 1,064,122 | 1,075,994 |
| Cold syntax for the rich example | 92,764 | 92,764 | 94,893 |

The list change allocates more syntax IDs while building the prelude. Their values affect hashing even in programs that never call those functions, as described in `bench/scaling/count_work.js:17`. Restoring the old branches matched dev in all 97 stages outside evaluation. The remaining 14 evaluator stages include #3814's checks for a written undefined on lookup and recording errors at operations. For example the plain evaluation benchmark went from 54,921,131 to 55,217,789 blocks with or without the new list branches. I did not isolate the individual costs of those earlier evaluator changes or infer any timing changes. I trashed the comparison copies.

The description of #3814 still applies, including its exceptions for propositions and written `undefined`. I left it unchanged.
