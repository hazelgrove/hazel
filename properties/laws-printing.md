# Printing, parsing and editor laws at 4c98986b4b

34 laws, 20 readable in a minute, across 12 files, counting quick and slow draws of one predicate once (Printed 636 runs 10 pairs at 1408 and 500 at 1409).
The three worst are TypToSegment 612 (padding checks its own estimate), Abbreviate 1386 (an empty list always passes) and RoundtripFuzz 230 (one stray closer excuses every label).
A minute means one pass through the call and short named helpers to reconstruct the inputs, escape clauses and comparison.
Locations start in test/, with .re understood. Bare numbers stay in that file. Examples are deductions for individual laws, without mutations or test runs.
I traced the decisions on merged dev. I did not audit every generated AST branch, recursive equality or conversion case, QCheck's discard accounting, or the internals of evaluation, editing and rendering.

## Type printing and highlighting

The first three use the same inline display with implicit quantifiers, no alias context, and separate preparation of both arguments. Each checks a different direction or boundary.

### every dynamic id appears in the printed segment (Test_TypToSegment:555)
**Statement.** Every ID reported by the type difference occurs on some piece of the displayed dynamic type.\
**Inputs.** Two independent QCheck_Util.arb_typ draws of size 12 with minimal_idents=false.\
**Exceptions.** Segment.ids includes grout, secondary and projector IDs and stops at projectors.\
**For us.** Readable — yes | Claims more — no | Weak or wrong — an empty difference always passes, even for String versus Bool.\
Defined in 17,537–567, TypToSegment 8–49,94–104, Typ 6670, Segment 1428.

### a wholly runtime-derived type has every tile green (Test_TypToSegment:572)
**Statement.** Against an internal unknown, every recursively collected tile ID must occur in the reported difference.\
**Inputs.** One arb_typ of size 12.\
**Exceptions.** Discard outer Unknown at 579–584. Tile collection skips grout, secondary and projectors including their contents.\
**For us.** Readable — yes | Claims more — no, 577–78 explain the restriction | Weak or wrong — all IDs marked passes, as does a print with no tiles, and changing the UI colour is invisible.\
Defined in 171–179,537–591, TypToSegment 94, Typ 6738–40.

### a type identical to the static one dynamic_ids nothing (Test_TypToSegment:596)
**Statement.** Using the same generated type as both arguments must yield an empty difference.\
**Inputs.** One arb_typ of size 12 used twice.\
**Exceptions.** None.\
**For us.** Readable — yes | Claims more — no | Weak or wrong — always returning an empty set passes, and separately parsed equal types with distinct source IDs are missing.\
Defined in 537–546,596–605, TypToSegment 94.

### a prepared type carries every id printing it consumes (Test_TypToSegment:612)
**Statement.** Each visited type node after default preparation has at least the predicted number of IDs.\
**Inputs.** QCheck_Util.arb_typ of size 20, like the preceding curated AST generator without signatures.\
**Exceptions.** Only type nodes, default preparation without as_shown, no printer call.\
**For us.** Readable — no, the shared count is two files away | Claims more — 608–613 say the printer never mints one | Weak or wrong — set the estimate for sums to one and both padding and checking accept it even when separators need more.\
Defined in 612–618, AST 1102–1226, TypToSegment 8–65, PadIds 63–80,171–190.

## Equality after printing

**One normal-form predicate on two domains**

Keep both generators. The second concentrates on binder collisions that the first only sometimes reaches. Both already share is_normal_form. Here P means Printed.equal.any, which forms both arguments before structural comparison with selected hole tokens.

### the form of a term is a normal form (Test_Printed:90)
**Statement.** For each original and renamed expression e, with a its names-apart version and F the form operation, P(e,a), P(e,F(e)) and P(F(e),F(a)) must all hold.\
**Inputs.** arb_exp_full with fuel 2 or the full default, plus a seed to redraw type variables and binders from Test_Typ.shadowing_pool.\
**Exceptions.** None.\
**For us.** Readable — no, equality applies form again | Claims more — 47–49,94 test just one related pair per input and never compare raw forms | Weak or wrong — a constant form passes all three comparisons, as do changes only to ignored annotations.\
Defined in 50–97, QCheck_Util 105, Printed 20,286–315.

### the form of a type with shadowing is a normal form (Test_Printed:99)
**Statement.** For each type t and its names-apart version a, P(t,a), P(t,F(t)) and P(F(t),F(a)) must all hold.\
**Inputs.** Test_Typ.gen_shadowing, depth budget 0–7, variables, arrows, poly and recursive binders from six names.\
**Exceptions.** No shadowing required.\
**For us.** Readable — no, extra applications of form are implicit | Claims more — 47–49,102 have the same restricted pairing | Weak or wrong — erasing every type to one unknown passes this law.\
Defined in 50–56,99–106, Test_Typ 1659–1701, Printed 303–315.

**Read-back comparisons**

### a type with shadowing equals its print read back (Test_Printed:115)
**Statement.** For each type t with temporary IDs replaced, the expression 1 annotated with t must be printed-equal to the reading of its editable inline text.\
**Inputs.** Test_Typ.gen_shadowing as above.\
**Exceptions.** AtOnce falls back from fast parsing to typing, and failure of both fails the test.\
**For us.** Readable — yes | Claims more — no | Weak or wrong — a shared conflation of two renamed variables in printing and equality could hide capture, since binder targets are never compared directly.\
Defined in 108–124, QCheck_Util 12, AtOnce 10, Printed 303–315.

### equal exactly when the prints read back are (10 pairs or 500 pairs) (Test_Printed:636)
**Statement.** For each prepared pair (a,b) and also (a,read_back(a)), printed equality must have exactly the same truth value as syntactic agreement of the two reread prints with matching hole lexeme lists.\
**Inputs.** Law.gen draws token programs of sizes 1–3 or 1–4 and 8, applies 0–2 drops, replacements, insertions or parenthesis edits to the second and independently disguises both with runtime forms.\
**Exceptions.** Clear incomplete masks, reread up to six times, stop early on agreement, and avoid disguises inside malformed multi-hole types. Collapse doubled expression, pattern and type parentheses, encode sums as ordered arrow chains, ignore parentheses and projectors, collect hole tokens in five sorts.\
**For us.** Readable — no, preparation and comparison span over 500 lines | Claims more — 126–132 qualify equality but omit the input repairs at 495–504,545–565, where the sixth reading is accepted even without stability | Weak or wrong — a fault confined to incomplete masks disappears before comparison. The rationale at 241–43 is stale since syntactic sums already use equal_ordered.\
Defined in 132–276,297–576,618–653,1408–09, AtOnce 10, Equality 1012–22,1393, ConstructorMap 53.

## Rendering numbers

**Expression results and probe displays**

These check different outputs. One evaluates printed programs and the other compares two display paths.

### a float in an expression prints as text that evaluates to it (Test_ExpToSegment:3316)
**Statement.** Both the original expression and the program parsed from its result-style text must elaborate and evaluate to the context's expected float after stripping ascriptions.\
**Inputs.** Two gen_float draws including signed zeros, subnormals, infinities and NaN in fixed arithmetic, negation, variable and application contexts.\
**Exceptions.** Parse failure fails. Exp.fast_equal ignores parentheses and projectors, compares float bits distinguishing signed zero and equates all NaNs.\
**For us.** Readable — yes | Claims more — no | Weak or wrong — only the result matters, so folding 2.0 -. 1.0 to 1.0 in the printer passes.\
Defined in 3021–3256,3316–3346, Exp 52–60, Atom 31, FloatUtil 4–7.

### with room, a float shows as in the result (Test_Abbreviate:910)
**Statement.** For each float, the probe string with budget 400 equals its result-style print.\
**Inputs.** QCheck.float or an integer from −1000 to 1000 converted to float.\
**Exceptions.** Only budget 400.\
**For us.** Readable — yes | Claims more — no | Weak or wrong — a common float spelling bug can affect both paths identically.\
Defined in 832–859,910–912.

**Width, precision and magnitude**

Numbers below come from gen_number (1013–1035), drawing Nat, nonnegative or negated big Int, SInt and finite decimal Float, including powers of ten and neighbours. The five number_law calls use widths 1–40. The probe display uses ProbeUtil.abbreviated_seg_of. Size means the leading nonzero digit's decimal power after splitting off a lowercase exponent and filtering non-digits from the mantissa.

### a cut number fits its width (Test_Abbreviate:1090)
**Statement.** Every probe display uses at most the requested number of Unicode columns.\
**Inputs.** number_law, including uncut numbers.\
**Exceptions.** None.\
**For us.** Readable — yes | Claims more — no | Weak or wrong — an empty string always fits.\
Defined in 1037–49,1073–92.

### a cut number shows its sign, its size and its first digits (Test_Abbreviate:1093)
**Statement.** Unless the display is just an ellipsis it must match the literal's initial minus and size, with a significant digit prefix if ellipsized, equal digits ignoring trailing zeros otherwise, and exact text for zero.\
**Inputs.** number_law against Atom.to_literal.\
**Exceptions.** A lone ellipsis passes even for zero or a wide budget.\
**For us.** Readable — no, the permissive number reader changes the meaning of sign and digits | Claims more — 1094–95 allow no digits at all | Weak or wrong — even 1x2… passes for 12 because non-digits are filtered out.\
Defined in 1052–1121, Atom 248.

### a number with room is whole (Test_Abbreviate:1122)
**Statement.** Whenever the literal's byte length fits the budget the probe text must equal that literal exactly.\
**Inputs.** number_law against Atom.to_literal.\
**Exceptions.** Longer literals pass unconditionally.\
**For us.** Readable — yes | Claims more — no | Weak or wrong — always printing the full literal passes this implication even when it overflows.\
Defined in 1073–86,1122–25.

### a cut number has all the digits that fit (Test_Abbreviate:1127)
**Statement.** Displays containing …e must have measurable digits on both sides and either keep one fewer than the source's significant count or overflow if another digit and any needed point are added.\
**Inputs.** number_law, with trailing zeros removed only from the source digit count.\
**Exceptions.** All other displays pass, and the second digit costs two columns.\
**For us.** Readable — no, the guard, trimming and last-digit exception interact | Claims more — 1128–39 exclude ordinary cuts and allow the last digit to be missing | Weak or wrong — 1… at width 8 for 123456789 and 1…e2 at width 8 for 120 both pass.\
Defined in 1052–86,1126–43.

### more room never shows less of a number (Test_Abbreviate:1144)
**Statement.** The probe display uses at least as many columns at width w+1 as at w.\
**Inputs.** number_law and a second rendering up to width 41.\
**Exceptions.** None.\
**For us.** Readable — yes | Claims more — 1144–45 measure columns only | Weak or wrong — replacing digits by equally wide padding passes even if every digit vanishes.\
Defined in 1037–50,1073–86,1144–46.

### numbers ten times apart never look alike (Test_Abbreviate:1148)
**Statement.** For a nonzero number either the first display is just an ellipsis or its text differs from that for scaling by ten to a power from 1 to 20 at the same width.\
**Inputs.** gen_number and width 1–40, float multiplication or appending zeros and converting to Int.\
**Exceptions.** Discard zero, accept a lone first ellipsis and change Nat and SInt to Int for the larger number.\
**For us.** Readable — yes | Claims more — 1149,1164–82 allow identical ellipses | Weak or wrong — width 1 can hide both 12 and 120, and a stray space would count as distinguishing them.\
Defined in 1052–71,1148–84, Atom 248.

### every number in probe text shows its size (Test_Abbreviate:1386)
**Statement.** The list's probe text must fit and each nonempty comma field after optional removal of a trailing ... and outer brackets must match its input position's leading decimal power or both must lack a nonzero digit.\
**Inputs.** Lists of 1–8 gen_number values at width 10–60 through ProbeText.format_value.\
**Exceptions.** Empty fields are skipped and missing fields are never visited.\
**For us.** Readable — no, text splitting and digit filtering jointly define what counts | Claims more — 1387,1422–29 require no visible number and accept junk for zero | Weak or wrong — always returning [] passes, as does [9] for [-2].\
Defined in 1052–71,1264–68,1405–33.

## Parsing printed text

The grammar filter (QCheck_Util 120–169) flags sums with at least two entries, adjacent extensions or extension/arrow combinations, and function or fixpoint parameters with ascriptions found through cons after peeling one outer ascription. The curated expressions come from AST 860 and 2173 via QCheck_Util 47–67. The editor's Parser.to_zipper and to_pieces catch insertion exceptions as failure (Parser 76–94,268–280).

**Menhir versus the editor**

Keep both input distributions. The common syntactic comparison could be shared. The two failure policies differ.

### Menhir and maketerm are equivalent (Test_Menhir:145)
**Statement.** For each unflagged expression the editable inline print must parse through the editor and match converted Menhir syntax, subject to the duplicate-constructor exception.\
**Inputs.** Size-7 arb_exp, question marks for holes.\
**Exceptions.** Flagged draws pass outright. Strip parentheses on the editor side and ignore parentheses, projectors and annotations in equality. Editor rejection raises, but Failure with message “Sum type has non-unique constructors” in the Menhir comparison passes.\
**For us.** Readable — no, the filter and asymmetric failure handling are far apart | Claims more — 146,150–51,166–70,186–90 excuse entire classes and one failure message | Weak or wrong — a disagreement on a two-entry sum is invisible even with distinct names.\
Defined in 19–50,149–192, Equality 1382.

### Menhir and MakeTerm agree on whitespace-fuzzed text (Test_MenhirFuzz:114)
**Statement.** For each fuzzed print accepted by the editor, Menhir must succeed and yield the same syntax ignoring parentheses, projectors and annotations.\
**Inputs.** arb_fuzzed redraws flagged size-6 expressions and cycles up to 24 choices of five whitespace replacements outside double-quoted strings, defaulting to single spaces.\
**Exceptions.** Discard editor rejection. Any exception from parse_program becomes None and fails on editor success, with conversion outside that catch.\
**For us.** Readable — yes | Claims more — 115,120–23 test only one direction of acceptance | Weak or wrong — the editor can reject every multiline input without a mismatch on one, and both parsers could change the meaning together.\
Defined in 10–125, Equality 1382.

**Menhir through the printer**

### Menhir through ExpToSegment and back (Test_Menhir:209)
**Statement.** For each Menhir expression converted to core and defensively printed inline, reparsing must recover the same AST after normalizing both sides through core.\
**Inputs.** AST.arb_exp(7).\
**Exceptions.** A parse Failure passes for flagged inputs only. Normalization drops nested expression, pattern and type parentheses, resets annotations and applies both conversions.\
**For us.** Readable — no, the conditional catch and normalization surround a long settings record | Claims more — 196–98,239–42,284–90 allow failed reads and compare normalized originals | Weak or wrong — losing a redundant parenthesis or a distinction already erased by conversion passes. Lines 246–49 illustrate constructor versus label, though the current curated dot generator already draws labels.\
Defined in 213–292, AST 860,2173.

**Verbatim fast parsing**

### what is read at once is the text, each written hole too (Test_FastParse:152)
**Statement.** For each successful fast expression parse, printing its segment with the implicit hole marker and no refractors must reproduce the fuzzed input byte for byte.\
**Inputs.** Test_MenhirFuzz.arb_fuzzed and fuzz_whitespace as above.\
**Exceptions.** Discard FastParse.of_text returning None, including errors converted to None. No minimum success aim supplied.\
**For us.** Readable — yes | Claims more — 5–9 also describe term parity and molds, while this law compares only text | Weak or wrong — a wrong mold with the same spelling passes, and rejecting a troublesome family removes it from comparison.\
Defined in 12–13,152–171, Test_MenhirFuzz 22–70,98–111, FastParse 608, QuickAndSlow 44–49.

**Parsing in pieces versus typing whole**

These six instantiate one law at 124–157. One parameterized list could replace the six calls if it kept all six distributions and roots. None subsumes the others.

“Agree” below means equal optional segments after whole typing, left remolding and regrouting, erasing the buffer and final regrouting versus concatenating and regrouting parser pieces. EditingPrelude 9–27 compares ordered tile labels, children, molds, shards, grout shapes, secondary content and projector kind, model and syntax recursively. It ignores IDs and does not independently compare stored sort or form (Base 17–25). The same mold can hide an Any sort on a misplaced tile.

Only draws producing two or more nonempty pieces count. Draw again on rejection or insufficient cuts, fail after 200 attempts. Two absent results compare equal in reads_as_whole, though the cut gate already required to_pieces success. Minimum 1 tries splitting at each blank where possible, with one parser-selected partition per text (Parser 261–311). It never enumerates alternate partitions.

### any tokens, cut everywhere (Test_ParserPieces:277)
**Statement.** For each admitted expression token text, pieces at minimum 1 and whole typing agree.\
**Inputs.** 2–14 draws from a fixed token and gap menu including open quotes, comments, projectors and CRLF.\
**Exceptions.** Cut gate above.\
**For us.** Readable — yes | Claims more — 5–7,278 promise agreement up to IDs, but the shared comparison also omits stored sorts | Weak or wrong — an incorrect stored sort with the same mold passes.\
Defined in 11–39,124–157,172–235,277–285.

### any tokens in a derivation, cut everywhere (Test_ParserPieces:295)
**Statement.** For each admitted token text at a derivation-of-expression root, pieces at minimum 1 and whole typing agree.\
**Inputs.** Same arb_tokens menu at Drv(Exp).\
**Exceptions.** Same cut gate.\
**For us.** Readable — yes | Claims more — 5–7,296 have the same stored-sort omission | Weak or wrong — disabling splitting near projectors can remove precisely those cases if other texts still split.\
Defined in 11–39,124–157,172–235,295–303.

### any tokens in a module body, cut everywhere (Test_ParserPieces:304)
**Statement.** For each admitted module token text, pieces at minimum 1 and whole typing agree.\
**Inputs.** Same menu with six extra semicolon choices at Mod.\
**Exceptions.** Same cut gate.\
**For us.** Readable — yes | Claims more — 5–7,305 have the same stored-sort omission | Weak or wrong — a shared insertion bug swallowing a comment in both runs passes.\
Defined in 11–39,124–157,172–235,304–313.

### Exp programs, cut everywhere (Test_ParserPieces:314)
**Statement.** For each admitted printed expression, pieces at minimum 1 and whole typing agree.\
**Inputs.** One or two size-5 full AST expressions optionally joined by a binary operator, inline or multiline, quick fuel 2 and full default.\
**Exceptions.** Same cut gate, strip dynamic error wrappers before printing.\
**For us.** Readable — yes | Claims more — 5–7,315 have the same stored-sort omission | Weak or wrong — losing a subexpression in the source printer changes both inputs together.\
Defined in 11–86,124–157,314–323.

### module bodies, cut everywhere (Test_ParserPieces:324)
**Statement.** For each admitted printed module interior, pieces at minimum 1 and whole typing agree.\
**Inputs.** Two or three expression, let, annotated let, type or module members, size-5 expressions and size-3 types, braces removed.\
**Exceptions.** Same cut gate and wrapper removal, quick expression fuel 2.\
**For us.** Readable — yes | Claims more — 5–7,325 have the same stored-sort omission | Weak or wrong — a split bug requiring four top-level generated members escapes.\
Defined in 11–63,88–157,324–333.

### long texts, default pieces (Test_ParserPieces:334)
**Statement.** For each admitted repeated expression text, default pieces and whole typing agree.\
**Inputs.** Repeat exp_text with semicolons until over 100 bytes, then append one more copy.\
**Exceptions.** Same cut gate and wrapper removal, default minimum 100 parser characters.\
**For us.** Readable — yes | Claims more — 5–7 also omit the stored-sort caveat here | Weak or wrong — swapping identical repeated interiors can leave the observed result unchanged.\
Defined in 11–86,124–165,334–343, Parser 261.

## Round trips

**Canonical text**

### TextRoundtrip: parser-canonical exp text round-trips (Test_TextRoundtrip:215)
**Statement.** For every generated print the first marker load must succeed and its marker text must be identical after another successful load and save.\
**Inputs.** Minimal-identifier arb_exp of size 5 rendered inline with question marks.\
**Exceptions.** Both rejections fail. Marker saving erases the buffer and prints manual refractors and hole markers. The initial render is never compared directly.\
**For us.** Readable — yes | Claims more — 4 mentions persist, but 43–44 and 221–224 call only the marker operations | Weak or wrong — a first load that drops the whole input and always yields the same empty zipper passes.\
Defined in 37–44,206–226, MarkerParse 36–50,89–94.

**PreserveExact on parsed segments**

These duplicate the test body. The second body could go if the first took both the unchanged and perturbed text as explicit cases. Keep the marker test above, which requires acceptance and exercises a different load path.

Here “survives” means MakeTerm.go followed by a structural PreserveExact print preserves question-mark text, ordered tile token/ID and projector ID lists, and Segment.equiv_mod_grout. That comparison skips grout, checks tile IDs, labels, molds, shards and children, secondary IDs and content, and only projector IDs and kinds. A second MakeTerm.go must also agree syntactically including lexemes, incomplete masks and sum leading plus (Exp 68, IdTagged 314, Equality 1012,1548). The baseline is already parsed.

### ExpToSegment: PreserveExact segment fixpoint on generated exps (Test_ExpToSegment:2259)
**Statement.** Every successfully parsed inline print must survive the segment and term checks above.\
**Inputs.** Minimal-identifier size-5 arb_exp printed with question marks and no refractors.\
**Exceptions.** Parser.to_segment returning None passes outright.\
**For us.** Readable — no, four comparisons have different omissions | Claims more — 2260,2272 accept every rejection, and 2254–57 conversely understate the unconditional ID check on success | Weak or wrong — returning None everywhere passes.\
Defined in 1083–1102,1161–72,2262–84, EditingPrelude 6, Segment 20–81.

### ExpToSegment: secondary-perturbed segment fixpoint on generated exps (Test_ExpToSegment:2324)
**Statement.** Every successfully parsed perturbed print must survive the same segment and term checks.\
**Inputs.** Same expressions plus nat_small seed to replace spaces outside double quotes by spaces, newlines or comments.\
**Exceptions.** Rejection passes and perturbation can leave all spaces alone.\
**For us.** Readable — no, the same four checks follow a separate quote scanner | Claims more — 2326,2342 excuse parse failures and 2300–12 need no actual edit | Weak or wrong — dropping every comment during initial parsing passes if the resulting segment is stable.\
Defined in 2289–2356,1083–1102,1161–72, Segment 20–81.

**Completion on edited segments**

Keep this separate from the parser cases. It starts empty, exercises completion and uses weaker mold equality. All editor laws below use Test_RoundtripFuzz.apply (23–28), which retains the preceding zipper on either an action error or an exception. The seeded examples use edits_of and edited (124–140), moving up to 24 tokens left and applying 1–8 generated edits.

### editor-action fuzz: completion roundtrip on reachable states (Test_RoundtripFuzz:262)
**Statement.** After erasing the buffer, completion must finish all nested tiles and masked reading and reprinting must preserve grout-hidden text and the relaxed piece comparison.\
**Inputs.** 10–60 action_of edits from empty, inserting from a fixed alphabet or whitespace, moving by character or deleting left.\
**Exceptions.** Failed actions skipped. No projector commands. Ignore grout, accept any mold for incomplete original tiles and either two defined molds for the label or matching nib shapes for complete tiles. Lines 286–305 list past failures including seed 108 losing a parenthesis, without exempting them.\
**For us.** Readable — no, the mold flag changes several branches of recursive equality | Claims more — 12–16 say strict molds but 162 disables that | Weak or wrong — changing an incomplete tile's mold passes, as can switching between defined molds for one label.\
Defined in 23–79,142–178,262–276, Test_ExpToSegment 1083, Segment 20–81,1462.

## Reading edited programs

### editor-action fuzz: a tile molded as a label is read as one (Test_RoundtripFuzz:230)
**Statement.** Unless some found tile lacks shard zero, every found label ID must have a cached Label term and sort and remolding must preserve the set of label IDs.\
**Inputs.** Ten label examples with label_edit insertions, deletions, moves, selections and wraps.\
**Exceptions.** Failed actions skipped. One unmatched closer exempts the whole state, and tile search stops at projectors.\
**For us.** Readable — no, the bypass and the cache and remolding checks are separated | Claims more — 231,239–248 exempt unrelated labels too, as in a program containing the closer discussed at 235–37 | Weak or wrong — a wrong spelling alone passes, and an empty label set before and after remolding suffices.\
Defined in 23–28,124–140,180–255, EditingPrelude 32–81.

### editor-action fuzz: a parse repeats itself, and reuses the right skeletons (Test_MakeTerm:82)
**Statement.** Two parses of the same completed segment with the same masks must structurally match in term, terms, term data, projectors and projector list, and for every sort each collected level with a skeleton must yield the freshly computed skeleton.\
**Inputs.** Label examples plus module, signature, projector and judgment sources edited with Test_RoundtripFuzz.label_edit.\
**Exceptions.** Skip failed edits and discard completion Assert_failure including the wrapped first delimiter in {let} x = 1 in 2. Skip levels without skeletons. For Mod or Sig with concave grout, skel_of recomputes.\
**For us.** Readable — no, the separate level collection and fallback determine which reuse is tested | Claims more — 85,32–43 check results without requiring any reuse | Weak or wrong — always recomputing passes, as does a deterministic wrong term if skeletons agree.\
Defined in 22–106, Test_RoundtripFuzz 124–153,200–225, MakeTerm 288–305,2324–2343.

## Keyboard selection

### with a selection, an arrow or end of line only collapses it (Test_ArrowEscape:91)
**Statement.** Starting afresh from each selected state, each of four PC arrows, PC End and Mac Command-Right must dispatch a Move whose update leaves no selection and preserves printed text.\
**Inputs.** Four programs with wide_action_of edits including projection, probes and selection, then select_of if needed.\
**Exceptions.** Skip failed setup actions and discard still-empty selections. Compare unselected text with question marks and no refractors.\
**For us.** Readable — yes | Claims more — 5–7,94 say only collapse, while 48–63 never check caret destination or other state | Weak or wrong — always moving to the start of the document and clearing selection passes.\
Defined in 14–34,48–69,83–127, Test_RoundtripFuzz 23–28,80–140, EditingPrelude 6.

## Definitions that would make the slower readings shorter

- TypToSegment 612 — `prepared_type_nodes` → `has_predicted_id_count`.
- Printed 90 — `original_and_shadowed` → `equal_after_forming_both` on `normal_form_pairs`.
- Printed 99 — `shadowing_types` → the same `normal_form_pairs` and `equal_after_forming_both`.
- Printed 636 — `edited_pair` → `clear_masks_and_reread_up_to_six` → `disguise_pair` → `agrees_with_readings_and_hole_tokens`.
- Abbreviate 1093 — `decimal_parts` → `ellipsis_or_matching_sign_power_and_digits`.
- Abbreviate 1127 — `exponent_cut` → `one_digit_left_or_next_overflows`.
- Abbreviate 1386 — `nonempty_indexed_fields` → `same_leading_power`.
- Menhir 145 — `in_comparison_domain` → `editor_reading` and `menhir_reading_or_duplicate` → `same_unwrapped_syntax`.
- Menhir 209 — `defensive_print` → `parse_or_excluded_failure` → `same_core_normalized_ast`.
- ExpToSegment 2259 — `if_parse_succeeds` → `keeps_text`, `keeps_tile_ids`, `same_non_grout_pieces`, `same_annotated_reading`.
- ExpToSegment 2324 — `perturb_unquoted_spaces` → the same `if_parse_succeeds` and four comparisons.
- RoundtripFuzz 262 — `complete_and_read_with_masks` → `deeply_complete`, `same_visible_text`, `same_pieces_allowing_mold_changes`.
- RoundtripFuzz 230 — `unless_any_unmatched_closer` → `labels_have_label_terms_and_sorts` and `remolding_keeps_label_ids`.
- MakeTerm 82 — `complete_or_discard_assertion` → `same_five_parse_outputs` and `available_skeletons_match_fresh_by_sort`.
