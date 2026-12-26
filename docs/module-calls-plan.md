# Calls in module paths

Use the programs in test/statics/Test_ModuleCallsDesign.re as the contract.
Keep ordinary functions and ordinary application at run time. A type path
records a name for the result. Checking one must never evaluate the call.

1. Extend Parser.mly and Conversion, and the editor's Form, MakeTerm and
   ExpToSegment for constants and explicit type arguments in paths. Keep
   float comparison available. Share Grammar and Typ's representation of
   applications and projections wherever possible. Exercise the two readers
   and printing, including adjacent closing angle and dot.
2. In Typ, extend projected_from, canonical_path and the comparison of
   hidden paths. Use the context and Naming for aliases. Compare arguments
   by module identity, literal value or type equality as appropriate. In
   Statics, retain paths through applications and transparent ascriptions,
   and give a fresh identity to a seal. Reuse binder exit for all names in
   a path. Leave signature sealing and evaluator erasure to cut/7-hidden-types.
3. In Statics, Mark and ErrorPrint, keep both names for incompatible hidden
   types, even outside a local binding. Point users to a let binding for a
   result without a path. Enable the design cases as their dependencies land.
4. Check CursorInspector and CanonicalCompletion against the same projection
   information. Update docs/modules.md and the reference slides. No implicit
   argument search or new kind of function.

Extend the module generators used by Test_Evaluator_ModuleLaws for aliases,
distinct arguments and exposing representations. Check path printing with
generated paths. Run each law against a broken implementation. Measure
the quick cases and compare performance against the merge base with dev.
