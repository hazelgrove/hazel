# Application sites across edits

A check after an edit must agree with a fresh check at every source site. The direct reduction tests also check that each result came from its own argument. The generated cases cover short chains with either an arrow or a signature and one deleted binding. They leave arbitrary higher-order functions to other tests.

Start with the pair of applications in `Test_Typ`. The call to the inner identity is written once, but its argument changes place. Then follow `Typ.normalize` from `out` through `by_term`. Only the completed expansion goes back to the caller's object table. The last edit in the program tests changes whether the checker sees one application first or both together.

## The changed files <!-- changetour:files -->

### Normalization and its tests

- `src/language/term/Typ.re`: The normalizer confines application answers to one expansion, checks the sites of substituted inputs and reserves lookup by variable name for plain aliases.
- `test/Test_Typ.re`: The normalization tests check abstract variables and repeated arguments directly and inside another application.
- `test/Test_TypesByDefinition.re`: Three edit traces and a generator exercise the existing whole-check comparison with repeated calls through aliases and signatures.

### Review notes

- `OUTBOX/report.md`: The report records the cache rules, failing examples, work counts and checks.
- `OUTBOX/title.txt`: The proposed title describes the change to the normalizer.
- `OUTBOX/tour.md`: This tour connects the application tests to the lifetime of the normal forms they exercise.
