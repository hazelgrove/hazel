# Printing, parsing and editor laws at 4c98986b4b

35 laws across 12 files, counting quick and slow draws of one predicate once (including Printed 1408–09).
The three worst are TypToSegment 612 (padding checks its own estimate), Abbreviate 1386 (an empty list always passes) and RoundtripFuzz 230 (one stray closer excuses every label).
A minute means one pass through the call and short named helpers to reconstruct the inputs, escape clauses and comparison.
Locations start in test/, with .re understood. Bare numbers stay in that file. Examples are deductions for individual laws, without mutations or test runs.
I traced the decisions on merged dev. I did not audit every generated AST branch, recursive equality or conversion case, QCheck's discard accounting, or the internals of evaluation, editing and rendering.

## Type printing and highlighting

The first three use the same inline display with implicit quantifiers, no alias context, and separate preparation of both arguments. Each checks a different direction or boundary.

### every dynamic id appears in the printed segment (Test_TypToSegment:555)
**Statement.** Every ID reported by the type difference occurs on some piece of the displayed dynamic type.  
**Inputs.** Two independent QCheck_Util.arb_typ draws of size 12 with unrestricted identifier mode.  
**Exceptions.** Segment.ids includes grout, secondary and projector IDs and stops at projectors.  
**For us.** Readable yes | Claims more no | Weak or wrong an empty difference always passes, even for String versus Bool.  
Defined in 17,537–567, TypToSegment 8–49,94–104, Typ 6670, Segment 1428.

### a wholly runtime-derived type has every tile green (Test_TypToSegment:572)
**Statement.** Against an internal unknown, every recursively collected tile ID must occur in the reported difference.  
**Inputs.** One arb_typ of size 12.  
**Exceptions.** Discard outer Unknown at 579–584. Tile collection skips grout, secondary and projectors including their contents.  
**For us.** Readable yes | Claims more no, 577–78 explain the restriction | Weak or wrong all IDs marked passes, as does a print with no tiles, and changing the UI colour is invisible.  
Defined in 171–179,537–591, TypToSegment 94, Typ 6738–40.

### a type identical to the static one dynamic_ids nothing (Test_TypToSegment:596)
**Statement.** Using the same generated type as both arguments must yield an empty difference.  
**Inputs.** One arb_typ of size 12 used twice.  
**Exceptions.** None.  
**For us.** Readable yes | Claims more no | Weak or wrong always returning an empty set passes, and separately parsed equal types with distinct source IDs are missing.  
Defined in 537–546,596–605, TypToSegment 94.

### a prepared type carries every id printing it consumes (Test_TypToSegment:612)
**Statement.** Each visited type node after default preparation has at least the predicted number of IDs.  
**Inputs.** QCheck_Util.arb_typ of size 20, like the preceding curated AST generator without signatures.  
**Exceptions.** Only type nodes, default preparation without as_shown, no printer call.  
**For us.** Readable no, the shared count is two files away | Claims more 608–613 say the printer never mints one | Weak or wrong set the estimate for sums to one and both padding and checking accept it even when separators need more.  
Defined in 612–618, AST 1102–1226, TypToSegment 8–65, PadIds 63–80,171–190.

## Equality after printing

### One normal-form predicate on two domains

Keep both generators. The second concentrates on binder collisions that the first only sometimes reaches. Both already share is_normal_form. Here P means Printed.equal.any, which forms both arguments before structural comparison with selected hole tokens.

### the form of a term is a normal form (Test_Printed:90)
**Statement.** For each original and renamed expression e, with a its names-apart version and F the form operation, P(e,a), P(e,F(e)) and P(F(e),F(a)) must all hold.  
**Inputs.** arb_exp_full with fuel 2 or the full default, plus a seed to redraw type variables and binders from Test_Typ.shadowing_pool.  
**Exceptions.** None.  
**For us.** Readable no, equality applies form again | Claims more 47–49,94 test just one related pair per input and never compare raw forms | Weak or wrong a constant form passes all three comparisons, as do changes only to ignored annotations.  
Defined in 50–97, QCheck_Util 105, Printed 20,286–315.

### the form of a type with shadowing is a normal form (Test_Printed:99)
**Statement.** For each type t and its names-apart version a, P(t,a), P(t,F(t)) and P(F(t),F(a)) must all hold.  
**Inputs.** Test_Typ.gen_shadowing, depth budget 0–7, variables, arrows, poly and recursive binders from six names.  
**Exceptions.** No shadowing required.  
**For us.** Readable no, extra applications of form are implicit | Claims more 47–49,102 have the same restricted pairing | Weak or wrong erasing every type to one unknown passes this law.  
Defined in 50–56,99–106, Test_Typ 1659–1701, Printed 303–315.

### Read-back comparisons

### a type with shadowing equals its print read back (Test_Printed:115)
**Statement.** For each type t with temporary IDs replaced, the expression 1 annotated with t must be printed-equal to the reading of its editable inline text.  
**Inputs.** Test_Typ.gen_shadowing as above.  
**Exceptions.** AtOnce falls back from fast parsing to typing, and failure of both fails the test.  
**For us.** Readable yes | Claims more no | Weak or wrong a shared conflation of two renamed variables in printing and equality could hide capture, since binder targets are never compared directly.  
Defined in 108–124, QCheck_Util 12, AtOnce 10, Printed 303–315.

### equal exactly when the prints read back are (10 pairs or 500 pairs) (Test_Printed:636)
**Statement.** For each prepared pair (a,b) and also (a,read_back(a)), printed equality must have exactly the same truth value as syntactic agreement of the two reread prints with matching hole lexeme lists.  
**Inputs.** Law.gen draws token programs of sizes 1–3 or 1–4 and 8, applies 0–2 drops, replacements, insertions or parenthesis edits to the second and independently disguises both with runtime forms.  
**Exceptions.** Clear incomplete masks, reread up to six times, stop early on agreement, and avoid disguises inside malformed multi-hole types. Collapse doubled expression, pattern and type parentheses, encode sums as ordered arrow chains, ignore parentheses and projectors, collect hole tokens in five sorts.  
**For us.** Readable no, preparation and comparison span over 500 lines | Claims more 126–132 qualify equality but omit the input repairs at 495–504,545–565, where settling can also time out | Weak or wrong a fault confined to incomplete masks disappears before comparison. The rationale at 241–43 is stale since syntactic sums already use equal_ordered.  
Defined in 132–276,297–576,618–653,1408–09, AtOnce 10, Equality 1012–22,1393, ConstructorMap 53.
