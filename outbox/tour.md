# Partial builtin calls and integer power bounds

Every step should preserve the type. A finished result must be a value, have a hole or show why evaluation stopped. The operands must explain the error at the operation. A proposition remains a proof obligation. The generator samples partial builtins and operators, including holes, but does not enumerate all Hazel functions or generate enormous power results.

For `from_lvs`, two equal labels must leave the original call marked with a name that occurs twice. Distinct labels must round-trip. For powers, the size estimate must accept exactly the powers that fit, and its products must fit too.

This tour covers the repairs after merging dev and #3904, relative to `cf6fa7aef6`.

## The changed files <!-- changetour:files -->

### Repeated labels

- `src/language/builtins/BuiltinsTupleOperations.re`: The first name returned by Hazel's duplicate-label check goes into an error around the original `from_lvs` call.
- `src/language/term/InvalidOperationError.re`, `src/language/term/InvalidOperationError.rei`: The error carries the label for both the inspector and the short probe message, with a representative name for enumeration.
- `src/menhirParser/Parser.mly`, `src/menhirParser/Conversion.re`: Validation and conversion read the error's full S-expression so the name survives conversion and invalid input still takes the parser fallback.
- `test/evaluator/Test_LabelSoundness.re`: The pair law checks the name and the original list of pairs on failure and still checks the inverse on success.

### Color operations

- `src/language/builtins/BuiltinsADT.re`, `src/language/builtins/BuiltinsADT.rei`: Reading a color distinguishes a missing component from an RGB integer too large for the host and carries that distinction through nested fades.
- `src/language/builtins/BuiltinsColor.re`: The color operations pass that error to the common builtin error handler with the entire argument, including both colors of a mix.

### Progress and power bounds

- `test/evaluator/Final.re`: The finality check tells the builtin check whether the operands already contain a reason to stop.
- `test/evaluator/FinalOps.re`: The judge checks repeated names and oversized channels against the operands and allows a color to wait for a hole in a channel.
- `test/evaluator/FinalOps.re`: The power estimate bounds its products before refinement and uses a quotient comparison for close cases.
- `test/evaluator/Test_TypeSafety.re`: The operations law draws operand families from one table, the inspector test checks the positional call, and the power law checks intermediate sizes under a simulated bit limit.

### Review notes

- `outbox/report.md`: The report records the audit, counterexamples and verification.
- `outbox/tour.md`: This tour maps the two repairs to their implementation and tests.
