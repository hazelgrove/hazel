# Findings after the join

I read each branch at its fetched head. Test references describe assertions in the tree. I did not run the suites. Line numbers belong to the indicated head.

## Functional findings that hold

No new functional regression remains among the findings checked below.

| Finding | Verdict | Program, comparison and repair |
|---|---|---|
| 3649/F7 | Holds, older | For `let x = {} in theorem() = x in []`, head aecd41274b, base #3634 677f1a1f63 and dev 1914ec3d7c have the same paths. The **stepper** substitutes the value, giving `theorem() = ():Bool in []`. The **evaluator** leaves `theorem() = x:Bool in []`. This reverses the earlier headline. Substitution.re:116 visits the statement, while Transition.re:629,736 leaves a non-variable theorem stuck without its environment (dev:724). A local repair would apply the existing capture-avoiding substitution to the stuck theorem in environment mode, including the body, and return it once as indeterminate. Test_Evaluator_Properties.re:329–346 already names unnamed theorems before the random law on base and head, so seed 106 no longer exercises this case there. Line 393 tracks the analogous `theorem _` as a known fault. |

## Repaired

| Finding | Head | What changed and how it is checked |
|---|---|---|
| 3577/F12 | 4411c25926 | Lexer.mll:68 rejects a dollar match that fails Token.is_unqualified_var, so Menhir cannot consume the nonbreaking space in `$x y`. Test_ParserAgreement.re:373 includes it alongside `$x` and `$A`. |
| 3577/F13 | 4411c25926 | StaticsBase.re:1448 recursively strips inserted casts at the same pattern root before descending. Test_ShownReadsBack.re:387 wraps a written ascription twice and checks that only the written one survives. |
| 3577/F14 | 4411c25926 | CanonicalCompletion.re:2441 passes only_tile to module_items, which checks the declaration ID at 1938. Test_CanonicalCompletion.re:1830 closes just `(` in `({let x=1 let y=2}` and checks the remaining let ID. |
| 3577/F15 | 4411c25926 | MakeTerm.re:1092 rebuilds the indexed body at its own precedence after finding the declaration boundary. In `{let x=1 2,3}` the gap belongs in the first tuple entry. Test_MakeTerm.re:761 checks the related function body keeps `a` bound. Test_RoundtripFuzz.re:405 covers the simpler declaration gap. |
| 3577/F16 | 4411c25926 | Skel.re:86 gives signature gaps mod_gap precedence, tighter than a semicolon. The gap in `x:{1 2;let y:Int}` thus forms one expression before the declaration. Test_RoundtripFuzz.re:412 covers the reverse position. |
| 3585/F13 | af0a291970 | Parser.re:290–339 computes reads_alike once after the tile and carries due through the blanks. Retrying splits can still cost quadratic work. Test_ParserPieces.re:849,1286 checks recovery against a quadratic budget for minus followed by spaces. |
| 3587/F17 | 660f2564f3 | Abbreviate.re:176 calls strip_exp_head before naming functions. ImplicitQuantification.re:1345 transfers the outer name to an unnamed body, preserving `<id>`. The hidden-wrapper law below generates named abstractions over anonymous identities. |
| 3587/F18 | 660f2564f3 | The same strip_layer removes inserted TypAp while its implicit ID is intact. Only the constructor consumes width. The hidden-wrapper law includes `LongConstructor`. |
| 3587/F19 | 660f2564f3 | Abbreviate.re:577 and 663 both apply value with the same cleanup setting. An ascribed first Some gets the same minimum as a plain one. The hidden-wrapper law generates the two-item lists. |
| 3587/F20 | 660f2564f3 | bench/scaling/scaling.re:585 checks runaway after each point. Its self-check at 731 supplies 100, 800, 800 and requires exactly two points and a reported problem. |
| 3587/F21 | 660f2564f3 | ProbeUtil.re:19 forwards the visibility setting. Abbreviate.re:176 strips an implicit TypFun before allocating slots, leaving the string the full budget. The hidden-wrapper law includes implicit abstractions over values. |

For #3587, Test_AbbreviateCuts.re:764 checks “a hidden wrapper leaves the same text” with utility_hidden at every width from 1 through 24. Test_Abbreviate.re:2180 builds the paired values.

## Design questions

| Finding | Verdict | Current behavior and recommendation |
|---|---|---|
| 3587/F7 | Holds, brought | At 16 columns `("hello world", 42)` gives `("hello wo…", …)` on 660f2564f3 because Abbreviate.re:575,835 reserves extra space only in lists and fills plain tuples in order, while #3585 af0a291970 and dev reserve for later entries and give `("hell…", 42)`. I recommend extending the small-number reservation to tuples and constructor arguments so one column can save an entire number. |
| 3587/F8 | Holds, brought | At seven columns `(id=1, name="Alexandria the Great")` gives `(…)` on 660f2564f3 because Abbreviate.re:426,782 requires one tuple entry, while #3585 and dev allow `(…+2)`. I recommend allowing a zero-entry count inside visible parentheses, including constructor arguments, and keeping a bare ellipsis for unwrapped tuples to avoid a misleading list count. |
| 3587/F16 | No longer asked | Abbreviate.re:663 tries whole prefixes first and Test_Abbreviate.re:1035 now requires `[Some(1), …+3]` at 14 columns on 660f2564f3, which I recommend keeping because it shows one complete option. |
