# Readonly sums and private values

Start with the programs in Test_PrivateTypesDesign. Use the prefix spellings,
remove the undecided hidden modifier cases and keep the expected results
executable as each part lands. Keep ordinary variables usable in existing code.
The hidden types branch owns sealing, path identity, escapes and evaluation.

1. Represent the item modifiers in both parsers and preserve them through
   printing, formatting and incomplete edits. Check both parsers on the same
   programs and check that printing preserves the modifiers.
2. Keep readonly constructors on a hidden signature member. Use the expected
   type to get the constructor payloads for patterns and coverage. Keep the
   original path in recursive positions and instantiate parameters at the use.
   Test aliases, independent modules, nested patterns, equality and missing cases.
3. Check a module with its full definitions. Publish readonly members and omit
   private values when inferring its signature. Check written signatures against
   the modifiers where each item is checked. Verify inference, execution,
   probes and steps on plain values.
4. Explain inaccessible constructors after ordinary lookup fails. Suggest an
   exported maker only if its inputs need no value of the type. Diagnose private
   projections and misplaced modifiers at their source.
5. Use the same expected type information for completion. Document the rules,
   add a Count slide and finish the editor checks.

Extend generated module programs to exercise printing and removal of each
modifier. Compare accepted programs' values and, for private lets, client types.
Record seeds that detect deliberately broken behavior. Keep quick samples
small. Run focused checks at each step, then formatting, CI, the quick suite,
performance budgets and the comparison with dev before the last push.
