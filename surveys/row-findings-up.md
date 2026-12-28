# Findings after the join

I read each branch at its fetched head. Test references describe assertions in the tree. I did not run the suites. Line numbers belong to the indicated head.

## Repaired

| Finding | Head | What changed and how it is checked |
|---|---|---|
| 3577/F12 | 4411c25926 | Lexer.mll:68 rejects a dollar match that fails Token.is_unqualified_var, so Menhir cannot consume the nonbreaking space in `$x y`. Test_ParserAgreement.re:373 includes it alongside `$x` and `$A`. |
| 3577/F13 | 4411c25926 | StaticsBase.re:1448 recursively strips inserted casts at the same pattern root before descending. Test_ShownReadsBack.re:387 wraps a written ascription twice and checks that only the written one survives. |
| 3577/F14 | 4411c25926 | CanonicalCompletion.re:2441 passes only_tile to module_items, which checks the declaration ID at 1938. Test_CanonicalCompletion.re:1830 closes just `(` in `({let x=1 let y=2}` and checks the remaining let ID. |
| 3577/F15 | 4411c25926 | MakeTerm.re:1092 rebuilds the indexed body at its own precedence after finding the declaration boundary. In `{let x=1 2,3}` the gap belongs in the first tuple entry. Test_MakeTerm.re:761 checks the related function body keeps `a` bound. Test_RoundtripFuzz.re:405 covers the simpler declaration gap. |
| 3577/F16 | 4411c25926 | Skel.re:86 gives signature gaps mod_gap precedence, tighter than a semicolon. The gap in `x:{1 2;let y:Int}` thus forms one expression before the declaration. Test_RoundtripFuzz.re:412 covers the reverse position. |
| 3585/F13 | af0a291970 | Parser.re:290–339 computes reads_alike once after the tile and carries due through the blanks. Retrying splits can still cost quadratic work. Test_ParserPieces.re:849,1286 checks recovery against a quadratic budget for minus followed by spaces. |
