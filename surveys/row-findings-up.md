# Findings after the join

I read each branch at its fetched head. Test references describe assertions in the tree. I traced the supplied examples in source without running programs or tests. Display examples use the earlier readings where the relevant rule remains in place. Line numbers belong to the indicated head.

## Design questions

| Finding | Verdict | Current behavior and recommendation |
|---|---|---|
| 3587/F7 | Holds, brought | At 16 columns `("hello world", 42)` gives `("hello wo…", …)` on 660f2564f3 because Abbreviate.re:575,835 reserves extra space only in lists and fills plain tuples in order, while #3585 af0a291970 and dev reserve for later entries and give `("hell…", 42)`, so I recommend extending the small-number reservation to tuples and constructor arguments so one column can save an entire number. |
| 3587/F8 | Holds, brought | At seven columns `(id=1, name="Alexandria the Great")` gives `(…)` on 660f2564f3 because Abbreviate.re:426,782 requires one tuple entry, while #3585 and dev allow `(…+2)`, so I recommend allowing a zero-entry count inside visible parentheses, including constructor arguments, and keeping a bare ellipsis for unwrapped tuples to avoid a misleading list count. |
| 3605/F8 | Holds, brought | On d3b072d435 a failed completion or stability check refuses the whole file (PrettySegment.re:1593, Test_FormatReading.re:724 expects CantFormat for `use ? in )\n^x`), where #3587 and dev return an unchecked layout, so I recommend a fallback that formats finished definitions separately and rechecks the joined result. |

## Functional findings that hold

No new functional regression remains among the findings checked below.

| Finding | Verdict | Program, comparison and repair |
|---|---|---|
| 3649/F7 | Holds, older | For `let x = {} in theorem() = x in []`, head aecd41274b, base #3634 677f1a1f63 and dev 1914ec3d7c have the same paths. The **stepper** substitutes the value, giving `theorem() = ():Bool in []`. The **evaluator** leaves `theorem() = x:Bool in []`. This reverses the earlier headline. Substitution.re:116 visits the statement, while Transition.re:629,736 leaves a non-variable theorem stuck without its environment (dev:724). A local repair would apply the existing capture-avoiding substitution to the stuck theorem in environment mode, including the body, and return it once as indeterminate. Test_Evaluator_Properties.re:329–346 already names unnamed theorems before the random law on base and head, so seed 106 no longer exercises this case there. Line 393 tracks the analogous `theorem _` as a known fault. |

## Repaired

| Finding | Head | What changed and how it is checked |
|---|---|---|
| 3577/F12 | 4411c25926 | Lexer.mll:314 sends non-ASCII matches through name at 74, which rejects this token after Token.is_unqualified_var fails, so Menhir cannot consume the nonbreaking space in `$x y`. Test_ParserAgreement.re:373 includes it alongside `$x` and `$A`. |
| 3577/F13 | 4411c25926 | StaticsBase.re:1448 recursively strips inserted casts at the same pattern root before descending. Test_ShownReadsBack.re:387 wraps a written ascription twice and checks that only the written one survives. |
| 3577/F14 | 4411c25926 | CanonicalCompletion.re:2441 passes only_tile to module_items, which checks the declaration ID at 1938. Test_CanonicalCompletion.re:1830 closes just `(` in `({let x=1 let y=2}` and checks the remaining let ID. |
| 3577/F15 | 4411c25926 | MakeTerm.re:1092 rebuilds the indexed body at its own precedence after finding the declaration boundary. In `{let x=1 2,3}` the gap belongs in the first tuple entry. Test_MakeTerm.re:761 checks the related function body keeps `a` bound. Test_ReadBack.re:1280–1309 generates gaps before commas and compares the defensive print after rereading. |
| 3577/F16 | 4411c25926 | Skel.re:86 gives signature gaps mod_gap precedence, tighter than a semicolon. The gap in `x:{1 2;let y:Int}` thus forms one expression before the declaration. MakeTerm.re:204 keeps that item whole. Test_ReadBack.re:1296–1309 generates both positions. |
| 3585/F13 | af0a291970 | Parser.re:290–339 computes reads_alike once after the tile and carries due through the blanks. Retrying splits can still cost quadratic work. Test_ParserPieces.re:849,1286 checks recovery against a quadratic budget for minus followed by spaces. |
| 3587/F17 | 660f2564f3 | Abbreviate.re:176 calls strip_exp_head before naming functions. ImplicitQuantification.re:1345 transfers the outer name to an unnamed body, preserving `<id>`. The hidden-wrapper law below generates named abstractions over anonymous identities. |
| 3587/F18 | 660f2564f3 | The same strip_layer removes inserted TypAp while its implicit ID is intact. Only the constructor consumes width. The hidden-wrapper law includes `LongConstructor`. |
| 3587/F19 | 660f2564f3 | Abbreviate.re:577 and 663 both apply value with the same cleanup setting. An ascribed first Some gets the same minimum as a plain one. The hidden-wrapper law generates the two-item lists. |
| 3587/F20 | 660f2564f3 | bench/scaling/scaling.re:585 checks runaway after each point. Its self-check at 731 supplies 100, 800, 800 and requires exactly two points and a reported problem. |
| 3587/F21 | 660f2564f3 | ProbeUtil.re:19 forwards the visibility setting. Abbreviate.re:176 strips an implicit TypFun before allocating slots, leaving the string the full budget. The hidden-wrapper law includes implicit abstractions over values. |
| 3605/F9 | d3b072d435 | PrettySegment.re:1576 excludes all secondary pieces from completion equality. The second layout check retains comment text and ignores IDs. Test_FormatReading.re:673 moves the continuation of `(1 #a\n    b#` one space right. |
| 3605/F10 | d3b072d435 | PrettySegment.re:101 counts each retained space in an intact tile. Test_FormatReading.re:692 checks that the ten spaces before `=` in the dot example force a break before `+` at width 20 and that a second pass is stable. |
| 3605/F11 | d3b072d435 | PrettySegment.re:780 interleaves present shards with formatted children. Test_FormatReading.re:667 expects `if 1 + 2 == 3 then 4 + 5` even without an else. |
| 3605/F12 | d3b072d435 | PrettySegment.re:1631 defaults to settings.width, so omitting the override preserves width 6 for `1 + 2 + 3`. Test_FormatReading.re:692 compares a configured 20 with an explicit 30 on the dot example. |
| 3605/F13 | d3b072d435 | Indentation.re:300 gives an empty final partition the enclosing base indent. Test_FormatReading.re:678 checks that `[(1\n\n]` keeps its closing bracket flush. |
| 3605/F14 | d3b072d435 | Indentation.re:164,197,301,321 carries the unfinished opener’s indent forward and caps it by the first row’s local indent. The final 2 in `[(1\n2]` stays outside. Test_FormatReading.re:215,410 generates flush and nested cases and checks reading and stability. |
| 3605/F15 | d3b072d435 | CanonicalCompletion.re:1172 skips spaces before checking for a second break in both modes. In `(1\n  \n  + 2` the blank line ends the partition before the operator. Test_FormatReading.re:236 generates that suffix for the same law. The law accepts refusal, so the shared partition rule is the direct evidence for raw reindentation. |
| 3634/F8 | 677f1a1f63 | CompositionGo.re:760 scans binder positions in parsed pieces, skipping comments and keeping strings atomic. Test_TypingOrder.re:4225 generates both `if true then "let if" else ""` and a conditional after `# let if #`, and checks the edited program against Menhir. |

For #3587, Test_AbbreviateCuts.re:764 checks “a hidden wrapper leaves the same text” with utility_hidden at every width from 1 through 24. Test_Abbreviate.re:2180 builds the paired values.

## Settled design question

| Finding | Verdict | Current behavior and recommendation |
|---|---|---|
| 3587/F16 | No longer asked | Abbreviate.re:663 tries whole prefixes first and Test_Abbreviate.re:1035 now requires `[Some(1), …+3]` at 14 columns on 660f2564f3, which I recommend keeping because it shows one complete option. |
