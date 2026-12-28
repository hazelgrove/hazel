# Printing and reading findings

Of 34 findings, 31 are repaired, two still hold on dev and one coverage measurement is superseded. I found no surviving regression introduced by these PRs.

I checked the fetched PR heads by reading the rules and assertions. Test references describe coverage by inspection. I did not run suites, plant faults or measure timings. Each section names its head and immediate base. The dev reference is `1914ec3d7c`.

## Holds, older

| Finding | Program and result on head, base and dev | Scope and recommendation |
|---|---|---|
| 2896/F7 | Structural PreserveExact loses the interior comment in `type T = + A #hi# (Int) in 1` on A6.3 `25ebc2ab93`, A6.2 `80cc566527` and dev. All three emit the variant as `A(Int)`. | MakeTerm.parse_sum_term retains only inner_before and outer_after. ConstructorMap.variant_ann has one pair of runs. Track a separate shared representation change to carry the interior run through parsing, traversals, serialization and printing. |
| 2900/F6 | On A6.7 `d52fe7b353`, A6.6 `79a8ad224f` and dev, editable printing retains the numeric spellings in `-1.0e3` and `-1_000`. Menhir rejects both, including their unsigned forms. | Token.re accepts exponents and integer underscores. Lexer.mll uses digits for ints and digits with a dot for floats. Align the two numeric rules separately from minus spacing and test signed and unsigned pairs. This is a lexer change with cross-parser tests. |

## No longer asked for this patch

| Finding | Why the old figure no longer applies |
|---|---|
| 2896/F9 | The 46.9% figure measures the patch at `ad9ac47`. The [same comment](https://github.com/hazelgrove/hazel/pull/2896#issuecomment-7422914627) now compares `ba583a5` with `e3ac38c`, also stale. Commits `c18ad5d0bb` and `4b1d0790a9` added examples and removed unneeded paths. GitHub listed no coverage result for `25ebc2ab93` and direct Codecov access returned 403. The old line inventory is obsolete. Whether this new patch meets 80% remains unverified and needs a fresh report. |

## Repaired

### #2884 · A1 `c93473dc0e` on A4 `d87d9ad7d1`

| Finding | What changed | Evidence |
|---|---|---|
| 2884/F35 | Both label converters in Conversion.re recurse on any singleton tuple entry, including constructors and base types. | Test_Menhir.singleton_entry compares bare and wrapped fields in Dot and ProdProjection. |
| 2884/F36 | Conversion.param_slot recurses through TupleType before deciding whether `_` is deferred. | The same property compares a sole argument and the second argument after Int. |
| 2884/F40 | PersistentZipper.fast_load checks Segment.keeps_holes after remolding. Losing the operator hole forces MarkerParse fallback. | Test_ParserAgreement’s ambiguous tile table includes `^o^ ⧖ (x)`, unit and chain cases. It checks agreement or fallback. It does not count diagnostics. |
| 2884/F41 | Both tilde productions use typ_no_hole, which admits sums. | Test_Menhir’s “A tilde takes a sum in expressions and patterns” checks `A~A + B` and `A~ + A` in both positions. |
| 2884/F45 | Test_ParserAgreement.outcome checks loads_the_program and loads_the_text independently of weaving on every successful fast load. Neither has an exception. | The ambiguous tile table includes `¿(x)`. Agreement before loading cannot excuse a changed program. |
| 2884/F46 | outcome separates Loads, NotLanded and GivesUp. Only successful loads count toward the minimum. | The agree table requires Loads and the random texts law sets a minimum of 7,000 fast loads in 20,000 full cases. The found table permits fallback. |
| 2884/F34 | families.re raises “nested proof types with types” to 16. It runs all phases. | scaling.re includes the family in MakeTerm, Edit and Statics allowances. This restores measurement without claiming linear scaling. |
| 2884/F38 | menhir_maketerm_equivalent_test defaults to Quick again. | Test_Menhir marks five calls Slow explicitly. Ordinary keyword and label examples run under `-q`. |
| 2884/F39 | The symbol case requests verbatim comparison with the source on the first print. | “Symbol inside a name round-trips” now detects either lost © in `let a©b = 5 in a©b + 1`. |
| 2884/F42 | The of_core test converts back and compares the entire term. | “Conversion.Exp.of_core round trip keeps f(_) and a ... b” supplies distinct ordered variables a and b. |
| 2884/F43 | The test extracts the field from Dot or ProdProjection and compares its IDs to the indicated IDs. | “A projection keeps the marks of its field” catches a mark moved to the parent. |
| 2884/F44 | The invalid token round trip now includes a type pattern. | “Conversion of_core keeps an invalid token's text” includes `TyAlias(InvalidTPat("o^o"), IntType, Var("x"))`. |

### #2895 · A6.2 `80cc566527` on A6.1 `2ff5c0e5e1`

| Finding | What changed | Evidence |
|---|---|---|
| 2895/F10 | TypToSegment.prepare maps hide_matching_fixpoint over embedded expressions before grouping when hide_fixpoints is set. | Test_ExpToSegment.hidden_fixpoint_tests checks the recursive let inside a proposition with both ascription settings. |
| 2895/F11 | ErrorPrint.Print.term enables filters, disables fixpoint hiding and uses NoFold with Structural parentheses. | Test_ErrorPrint checks the quoted pause, explicit fixpoint and function hints. |

### #2896 · A6.3 `25ebc2ab93` on A6.2 `80cc566527`

| Finding | What changed | Evidence |
|---|---|---|
| 2896/F10 | Printed.form now passes an MPat callback that restores MultiHole postfixes with with_postfixes (`d173585986`). | Test_Printed’s “a postfix in a module binder stays attached” covers the distinction. |
| 2896/F13 | Dot now uses paren_assoc_at for its left operand (`a10614e68e`). | Test_ExpToSegment expects `typfun a.b.c + d -> 1` unchanged. |

### #2897 · A6.4 `97451250e8` on A6.3 `25ebc2ab93`

Commit `6457ca77b7` addressed all six. The rows describe the rules on the joined head.

| Finding | What changed | Evidence |
|---|---|---|
| 2897/F17 | MakeTerm.flatten_sig visits each nested boundary in order. split_sig collects the corresponding IDs for adoption. | Test_ExpToSegment checks that the second printed semicolon in `1 : { let x y; let z }` carries the original ID. |
| 2897/F18 | TypToSegment.prepare retains the type before grouping and to_segment passes it as written to finish. | “Standalone type printing keeps a product element open” expects `[a, (b]` from `1:[a, (b]`. |
| 2897/F19 | hole_infix keeps the host fallback mold for a stranded delimiter. The two type operands cannot turn that arrow into a type operator. | Test_RoundtripFuzz.re:904 draws `1:a -> 1(z)` with a variable argument name. |
| 2897/F20 | Signature patterns pass in_signature through to Asc. paren_item_typ handles the boundary on the type side of the colon. | Test_RoundtripFuzz.re:905–919 draws `1 : { let x : fun y -> y : z }` with varying names. |
| 2897/F21 | operator_ends_type consults hole_infix for these pieces. An expression plus ends the type and bypasses close_types. | Test_RoundtripFuzz.re:920–921 draws both the recursive binder with a stray operator before plus and `fun x : 1 + z -> 1`. |
| 2897/F23 | paren_typ_beside restricts holds_other_sort to Defensive mode. Structural skips the suffix scan. | Test_ExpToSegment’s “Structural printing skips binder body searches” asserts zero type searches for two nested poly binders. |

### #2898 · A6.5 `9a7d527e22` on A6.4 `97451250e8`

| Finding | What changed | Evidence |
|---|---|---|
| 2898/F4 | module_binder recognizes MPat.names_module on a Var. The module mark survives fresh IDs (`97b30650b8`, `9c1c49de43`). | Test_ExpToSegment elaborates `module m = fun (x:a) -> x in m` and requires ModuleExp with binder m after printing and reading. The assertion checks binding form directly. |

### #2899 · A6.6 `79a8ad224f` on A6.5 `9a7d527e22`

The two list findings depend on line boundaries. Here `\n` denotes a newline. Ordinary spaces do not specify those partitions. UnfinishedPrints.broken checks both inline settings and reads text with blanks and with question marks for holes.

| Finding | What changed | Evidence |
|---|---|---|
| 2899/F8 | The keep_type condition preserves the type slot of an unfinished nested alias with a body when the outer definition is flattened. The 2 in `let z = type T e 2` stays with the alias. | Test_ExpToSegment.IncompleteLayout checks `let z = type T e 1` through UnfinishedPrints.broken. |
| 2899/F9 | after_missing_end restores a blank line before an infix tile that could continue the last child, keeping plus outside `[1\n\n+ 2`. | Test_RoundtripFuzz.Unfinished.operator_below draws lists with plus, multiplication and equality after a blank line. |
| 2899/F10 | The missing opener rule uses Token.is_opening_bracket, so it restarts the line for square brackets too, as in `x]\ny]`. | Test_RoundtripFuzz.Unfinished.lacks_start can draw two successive orphan list closers. |

### #2900 · A6.7 `d52fe7b353` on A6.6 `79a8ad224f`

| Finding | What changed | Evidence |
|---|---|---|
| 2900/F7 | PrettySegment uses joins_dot both when spacing a projection and when tightening applications (`f86c732f1b`). | Test_PrettyPrint’s “A projection dot stays separate from the digits” checks term equality and two stable passes from `- 1 .x` to `-1 .x`. |

### #2901 · A6.8 `4167bbc65c` on A6.7 `d52fe7b353`

| Finding | What changed | Evidence |
|---|---|---|
| 2901/F14 | AST.gen_exp_full uses only the general generator below fuel 2 and admits the deeper sum alternative from fuel 4 (`59d9cc927a`). | Test_Grammar.check_exp_fuel checks operand depth for 500 draws each at fuel 0 through 3, size 0, seed 42. |
| 2901/F15 | TypToSegment.ids_sufficient inspects each Sum variant directly. It rejects an empty ID list and a payload with only one ID (`52174ef15b`). | Test_TypToSegment.qcheck_prepared_ids_are_sufficient calls the strengthened predicate. |

### #2902 · A6b `0473d77b7e` on A6.8 `4167bbc65c`

| Finding | What changed | Evidence |
|---|---|---|
| 2902/F18 | Conversion.unmarked combines indications across stripped error wrappers. ModItemExp passes the result to the replacement hole or invalid item (`94ce4913e3`). | Test_Menhir.check_mark compares the marked ID to the module item's own ID for `{ {{{?}}} }`, `{ {{{^w^}}} }` and nested wrappers. |
| 2902/F19 | deferral_annotation uses the same combined indication and in_ap passes it to Deferral(InAp) (`94ce4913e3`). | The same test checks the deferred argument’s own ID for plain and labeled underscores inside DivideByZero wrappers. |
