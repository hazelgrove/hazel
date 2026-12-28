# Printing and reading findings

I checked the fetched PR heads by reading the rules and assertions. Test references describe coverage by inspection. I did not run suites, plant faults or measure timings. Each section names its head and immediate base. The dev reference is `1914ec3d7c`.

## Repaired

### #2884 · A1 `c93473dc0e` on A4 `d87d9ad7d1`

| Finding | What changed | Evidence |
|---|---|---|
| 2884/F35 | Both label converters in Conversion.re recurse on any singleton tuple entry, including constructors and base types. | Test_Menhir.singleton_entry compares bare and wrapped fields in Dot and ProdProjection. |
| 2884/F36 | Conversion.param_slot recurses through TupleType before deciding whether `_` is deferred. | The same property compares a sole argument and the second argument after Int. |
| 2884/F40 | PersistentZipper.fast_load checks Segment.keeps_holes after remolding. Losing the operator hole forces MarkerParse fallback. | Test_ParserAgreement’s ambiguous tile table includes `^o^ ⧖ (x)`, unit and chain cases. It checks agreement or fallback, not diagnostic counts. |
| 2884/F41 | Both tilde productions use typ_no_hole, which admits sums. | Test_Menhir’s “A tilde takes a sum in expressions and patterns” checks `A~A + B` and `A~ + A` in both positions. |
| 2884/F45 | Test_ParserAgreement.outcome checks loads_the_program and loads_the_text independently of weaving on every successful fast load. Neither has an exception. | The ambiguous tile table includes `¿(x)`. Agreement before loading cannot excuse a changed program. |
| 2884/F46 | outcome separates Loads, NotLanded and GivesUp. Only successful loads count toward the minimum. | The agree table requires Loads and the random texts law sets a minimum of 7,000 fast loads in 20,000 full cases. The found table permits fallback. |
| 2884/F34 | families.re raises “nested proof types with types” to 16. It runs all phases. | scaling.re includes the family in MakeTerm, Edit and Statics allowances. This restores measurement without claiming linear scaling. |
| 2884/F38 | menhir_maketerm_equivalent_test defaults to Quick again. | Test_Menhir marks five calls Slow explicitly. Ordinary keyword and label examples run under `-q`. |
| 2884/F39 | The symbol case requests verbatim comparison with the source on the first print. | “Symbol inside a name round-trips” now detects either lost © in `let a©b = 5 in a©b + 1`. |
| 2884/F42 | The of_core test converts back and compares the entire term. | “Conversion.Exp.of_core round trip keeps f(_) and a ... b” supplies distinct ordered variables a and b. |
| 2884/F43 | The test extracts the field from Dot or ProdProjection and compares its IDs to the indicated IDs. | “A projection keeps the marks of its field” catches a mark moved to the parent. |
| 2884/F44 | The invalid token round trip now includes a type pattern. | “Conversion of_core keeps an invalid token's text” includes `TyAlias(InvalidTPat("o^o"), IntType, Var("x"))`. |
