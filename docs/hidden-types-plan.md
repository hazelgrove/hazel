# Hidden types in modules

The current answers in test/statics/Test_HiddenTypesDesign.re are the contract.
The alternative answers stay as examples of what would change with dependent
calls. This work stops at paths made of names and projections. It adds neither
calls in types nor refinement after a signature.

1. Teach Parser.mly, Conversion, Form, MakeTerm, Grammar, Sig and ExpToSegment
   to read and print a type declaration with no definition. Preserve its
   parameter patterns. Check both parsers and the editor round trip.
2. In Typ and Sig, distinguish a signature's bound member from the same
   member selected through a module. Compare selected types through the
   existing names in Naming. Keep aliases alongside the type. Test equality,
   kind, joining signatures and substitution.
3. Use TypeDecl and ModuleHelpers to check a body with definitions filled in
   and publish only the signature. Use the existing ascription and projection
   sites in Statics. Keep argument matching exact. Test independent seals,
   aliases, nested paths, lists, functions and parameterized views.
4. Report escaping paths where Statics finishes a binder. Share that check
   between binding forms. Allow the program's result. Diagnose unnamed
   projections and equality through Mark and ErrorPrint. Exercise these
   boundaries with the design programs and sets made with different orders.
5. In Ascriptions and Transition, retain the check against the body's
   representation and erase the private evidence for evaluation. Check
   results, steps and probes. Enable the full design table and extend the
   random module programs to vary representations, expose definitions, rename
   modules and inspect types of uses.
6. Update CursorInspector, completion, docs/modules.md and the reference
   slides. Check the editor, measure the slides and run the CI checks.

Reuse the syntax and sealing work from tyvars where it still fits the current
closed signatures and naming pass. Keep the existing source of information
for editor features. No new definition pass is planned.
