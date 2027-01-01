# Shared property generators

A module should check the same way against a written and a named signature. Each faulty declaration should have its own diagnostic. Naming the argument of a call should preserve its verdict. Pasting part of a keyword should leave the text and reading obtained from the complete word.

The branch widens the inputs to existing properties. It does not change Hazel's type checker, evaluator, editor, stored data or test counts. The transitive type-equivalence property still excludes holes. A history can exercise a paste without checking its immediate reading, so the one-edit law uses the very same input. The comparison of named calls can agree when both clients are refused.

## The changed files <!-- changetour:files -->

### Signatures and calls

- `test/statics/Test_ModuleDesign.re`: The module model renders unit in types and values, draws pairs that share a type and repeats their names under an independently drawn nested signature.
- `test/statics/Test_ModuleEquality.re`: The call generator used in naming and hole tests ascribes a known implementation to a type hole.

### Edits

- `test/Test_EditSequence.re`: The editor histories can begin with a partial signature keyword, a caret move and a paste that supplies the missing letters.
- `test/Test_TypingOrder.re`: The one-edit law feeds the same generated paste to its whole-program reading check.

### Measurements

- `outbox/generators.md`: The survey connects the shared generators to their laws, quantifies sparse inputs and ranks twelve changes.
- `outbox/found.md`: The findings give reduced inputs and the outcomes of replaying them on dev.
- `outbox/tour.md`: This tour maps the properties to the changed files relative to the final modules merge.
