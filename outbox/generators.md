# What the shared generators miss

A module checked against a signature should have the same value and errors when that signature is named. Each faulty declaration should get its own error. Naming a function or its argument should preserve the verdict. An edit should leave the intended text and a settled reading that agrees with reading the whole program. These are existing laws. The four changes below widen the inputs that reach them.

The gaps depend on **which law sees the sample**. On `finish/modules-round` at `2050aaed4b`, the module design generator already repeated a field type in 171 / 160 / 156 draws. None paired two explicit unit fields. It nested signatures in 594 / 600 / 563 draws, always using different value names at the two levels. The general running-program generator did reuse a value name across levels in 1 / 3 / 1 draws. Module equivalence triples did so in 79 / 86 / 92. Neither exercises the independent member-error check.

Similarly, the abbreviation law saw a zero-width joiner in 741 / 773 / 743 texts. The Menhir whitespace fuzzer saw one in 137 / 121 / 138. The editor's quoted deletion, history and completion streams each saw zero. A pasted string containing a keyword says little about a keyword **formed at the paste boundary**.

## How to read the counts

Each triple gives draws out of 2,000 at seeds **1 / 42 / 338**, in that order. A single zero means zero at all three seeds. Under 1% means fewer than 20 at each seed. A sampled zero alone does not prove impossibility. The structural exclusions above also follow from the constructors, name pools and actions in the generators.

I started a fresh QCheck random state per stream and seed, before assumptions, shrinking or the quick/full partition. I counted presence once per draw and co-occurrence once per unordered pair of distinct features. The local test and individual programs stayed out of git. The table groups related streams and shows selected sparse counts. A fault in the last column is the kind of regression the law can observe, sometimes only after adding the missing input. A hash identifies a December change. An entry there does not claim the law went red.

* For generated trees I used constructor names from the S-expressions, following `test/Test_Grammar.re:154`, including the wrapper on operators. For source-producing generators I counted spellings in the printed program or client. A declaration, a missing item and a faulty implementation can therefore have different counts. For grouped alternatives I counted a draw across the printed alternatives.
* I counted all pairs within those feature sets, then looked for pairs consumed together. Examples include an application and an ascription, a pattern and its annotation, a module and a member hole, selection and paste, and undo and switching editors. Co-occurrence does not establish that two subtrees touch or that execution entered a branch.
* For the target shapes I checked a closer relation. I compared typed names and whitespace-normalized written types within a brace level, then names with the immediate child. I counted literal parenthesized name ascriptions to `?` separately from `f(?)` and `f@<?>`. For single edits I placed the replacement at its offset and checked for a keyword crossing either boundary. For histories I counted actions and payloads, including clipboard reuse, before running any key.
* These choices follow `src/language/term/Sig.re:153–255` (members and holes), `src/language/statics/ModuleHelpers.re:262–363` (missing items, fit and declarations), `src/haz3lcore/zipper/action/Perform.re:436–453` (paste routes), and `src/web/app/Page.re:383–392` and `History.re` (import and restoration). Text counts are lexical, including unfinished fragments, quoted programs and comments. They cannot identify inferred types, resolve names or establish that a clipboard cache hit. I used the joiner as a marker for these emoji samples. I did not count grapheme clusters.

There are 152 baseline streams, 31 checks of additions and supplementary streams, and 15 further checks after merging the final modules head. Each stream has 6,000 counted draws. The latter two sets contain repeats. I counted running and stuck programs as source. I excluded an incomplete additional parse of the same inputs. For the scripted histories I replayed the offsets with the existing `text_after` helper because the normal printer raised an exception. See [the reduced examples](found.md).

**The modules merge changes the answer for consistency.** The last five rows below describe additions from `3f2e3abd53`. Its `Test_ModuleQuestions.gen_drawn` has its own `Sig` model for type comparison. Across the four types printed together it included two unit fields in 1,017 / 1,021 / 1,049 draws and repeated names across levels in 945 / 904 / 926. It constructs types for symmetry, product consistency and meet. `ModuleDesign` also needs a matching implementation, a fault per member, ordering and scope information. I extended that model directly. Joining the two models would require inventing implementations for abstract families and deliberately unknown types. Both now exercise the same short signature.

## How often the additions appeared

Each number counts a complete draw, including draws the law may later discard. The first sample of the new nested branch used the name `N`. The final version uses `X2` for the enclosing module to match the law's case conversion. This changes no choice of type, name at either inner value declaration, or fault.

| Observable in 2,000 draws | Before | With all four |
|---|---:|---:|
| Member list with a repeated written type | 171/160/156 | 441/471/452 |
| Two explicit unit `let` fields at one level | 0 | 208/237/224 |
| Same value name at adjacent signature levels | 0 | 178/198/161 |
| Same value name in the second-name client | 0 | 188/191/217 |
| Naming client containing `(A : ?)` | 0 | 184/219/189 |
| Single paste joining a keyword in a signature, size 6 | 0 | 87/83/79 |
| History starting with that two-paste setup | 0 | 73/92/75 |
| Slide history starting with that setup | 0 | 72/59/67 |
| Completion stream starting with that setup | 0 | 20/21/21 |

The setup can also paste the first part of a word before an existing suffix. The next actions in a history can destroy it. The one-edit law compares the immediate result. An ascribed argument can occur in a projection-only client. The naming law compares verdicts, so two rejected clients can agree. It does not require every anonymous call to be accepted.

## Small additions in order

I ranked by the number of independent comparisons reached, the frequency gap and the amount of new machinery or oracle work. The first four are in this branch.

1. **Share a type between two value declarations and add unit.** Extend the type model in `test/statics/Test_ModuleDesign.re:3273` and its existing type, value and scope functions. Reuse its weighted faults separately for each member. The common type is drawn once. A surplus implementation can take one field out of the signature. The checks include the individual errors and recursive analysis, as well as equality of the displayed results.
2. **Put that pair in a submodule under the same names.** Reuse the pair generator twice with independent types and faults. Existing `gen_members` chose disjoint names beginning with x and y. Reusing the generator also reaches second names and read-back. When both implementations have identical values, a value-only comparison cannot detect an exchange.
3. **Ascribe a module argument to a type hole.** Extend `gen_call` in `test/statics/Test_ModuleEquality.re:3033`. The argument still has an implementation. The naming law and `ModuleHoles.gen` both use it. The separate `gen_arg` used for transitive equality stays hole-free because consistency through a hole need not be transitive.
4. **Join a keyword across a paste boundary.** Generate the text, caret and missing part together in `test/Test_EditSequence.re:835`. History, completion and the one-edit comparison reuse them. The older `finish_let` in `test/Test_TypingOrder.re` types one fixed ending. The delimiter edits in `test/Test_TypingJudge.re:718` do not supply this particular signature and paste. The new helper uses ASCII offsets and both directions of `let`, `type` and `module`.
5. Put one existing family emoji from `Test_AbbreviateCuts.gen_text` in `quoted_deletion`. Use the editor's column conversion for the two endpoints. This reaches selection, deletion, undo and completion. The byte offsets in the text-field reference model cannot be reused for this.
6. Pair a joiner or combining mark with a **cached** paste. Extend `EditSequence.same_forms` and the copy arm of `pastes` to exercise a moved selection, plain paste and reuse on the same text.
7. Target a generated type argument with `ProgramEdits.Write("?")`. The edit and site coincide only 11/8/8 times before a real site even has to exist. Feed the edit to fresh-versus-incremental evaluation and type safety.
8. Put a member hole alongside an application in a small Menhir tree. Combine the existing member and application generators so mapping, marking and printing see both even with little fuel.
9. Draw the same name at two levels of a **running** program, with the two values different. Adapt `Programs.gen_member_read` so a mistaken lookup changes the expected answer. The type-only checks in additions 1 and 2 cannot detect every such swap.
10. Give a path's inner application a hole in its type argument. Use the route builder in `Programs` for the hidden-type clients and the hole-use checks. This is the distinction in `1aa701a750` between an unknown value argument and a hole inside the path itself.
11. Add a signature step to the shared type DAG in `QCheck_Util.shared_forms`. Reuse the existing two prior nodes as member types. Its eight constructors currently omit this shape, so the sharing checks never have to cross a signature boundary.
12. Interleave renaming with explicit save, departure, undo and redo in `Test_SaveLeft`. Reuse the two existing step interpreters. Renames and undo already coincide, but the conversation sequence lacks a save action and the save sequence lacks renaming.

## Coverage by family

Names in the counts column identify individual streams in a family. `&` means both features in one draw. `sameValue` compares typed names at successive levels. `twoUnitLets` requires two written let fields and `unitPair` allows either declaration keyword. `unknownArg` matches a parenthesized name annotated with a hole. `applyHole` counts a call with a bare hole. `ZWJ` is U+200D. `Own2` means two individually selected probes. The table includes targeted absences as well as the rare nonzero examples.

| Shared generator | Laws using it | Under 1% or absent | December fault or relevant limit |
|---|---|---|---|
| Programs.gen, arb (running / one result / stuck + shadows) | Programs termination, evaluator and stepper agreement, incremental reuse, program entries, statics, type safety, proof exercises, TypeProj, Arms, inspector, TypingJudge, ShownReadsBack | `Running · repeatedType` 10/16/14, `Stuck · sameValue` 2/1/1, `Single · twoUnitLets` 0 | Module member scope (034b9fbc68), if the names actually clash |
| Programs.gen_typed | Evaluator type and casts, TypeSafety on the standalone value | `Typed · repeatedType` 0/1/0, `Typed · sameValue` 8/6/6, `Typed · unknownArg` 0/1/1 | Lost type of a constructor payload after sealing (0e8e2fffd6) |
| Programs.gen_member_read | Result of a label read by binding or case is 7 | `Read · twoUnitLets` 0, `Read · typeApply` 0 | Reading a wrong labeled member, provided the other member has a different value |
| Programs.gen_box / gen_route | Computed signature and path laws, hidden clients, module equality and HiddenTypeLaws | `Box · typeHole` 0, `Box · unitPair` 0 | Sibling path escaping its signature (6535a32b66) |
| Programs.hidden_law / SignaturePrograms.examples | Statics and printing of hidden clients, module names and preservation at every step | `Hidden · sameName` 5/2/2, `SigClients · unitPair` 0 | Private types named at the wrong depth (6535a32b66) |
| QCheck_Util.gen_program (both modes), ExpToSegment.arb_module_program | PendingCode batches, finishing, and expression rendering | `Int · doubleHole & repeatedType` 17/11/16, `IntStuck · applyHole & nestedSig` 6/3/4, `ModuleProgram · unitPair` 0 | Repeated work on shared module suffixes (212cd3da4e) requires a cost check too |
| Menhir AST curated expression, type, pattern and type binder via QCheck_Util | Parsing, elaboration, hashes, proof operations, environments, type forms, displays, statics, stepping and evaluation | `Expression · IntOp(Times)` 4/5/4, `Types · EmptyHoleMPat & SigItemModule` 0, `Pattern · SigItemHole` 7/5/3, `TypePattern · SigItemLet` 0 | Missing callback through a nested pattern (#3661) |
| Menhir full expression, type, pattern and rare forms | Grammar coverage, Menhir, Printed, MapTerm, marks, read-back, stepper, evaluator entries and incremental comparison | `ExprFull · ApExp & SigItemHole` 1/0/0, `TypeFull · SigItemModule & TupleTPat` 7/13/15, `PatFull · SigItemModule` 10/14/14, `Rare · SigItemHole` 14/15/8 | Failure to preserve an empty module argument (aba0851760) |
| Menhir gen_item_exp_full, module and signature member | Marks, incremental syntax reuse and Mistyped | `Items · ApExp & BadEntry` 0/0/1, `Module · SigItemModule` 7/7/10, `Signature · ApPat & BadEntry` 0/1/0 | Unfinished signature declarations (463f94d2d7) |
| QCheck_Util.Terms.any, loose rules | MapTerm visitation and incremental comparisons | `Any · Consistent` 0/0/1, `Loose · Ap & SigModule` 0/1/0 | Skipped labels or pieces inside malformed terms (#3661) |
| QCheck_Util.arb_shared_typ | NestedTypes, Part, ExpToSegment | `Shared · Sig` 0 | Shared type traversal explosion (f0adbdc4b2), no signature step |
| TypeScopes.arb_program, Test_Typ.gen_shadowing | Binder resolution including copies, substitution and printed type names | `Scopes · SigHole` 0, `Copies · SigHole` 0, `Shadow · SigHole` 0 | Type binder captured by a nearer name (#2478) |
| ImplicitQuantificationLaws.gen_program, Statics_AlphaRenaming.arb_program | Inferred versus written quantifiers, TypeProj, Programs, renaming | `Implicit · nestedSig & rec` 1/2/0, `Explicit · cons & nestedSig` 2/4/1, `Alpha · repeatedType` 5/5/2 | Quantification of module headers (361b813ae9) |
| Statics_Let.gen_labeled and gen_recursive_lets, FunctionSugar.gen_definition and gen_module_argument | Binder agreement, type safety, shorthand versus explicit functions and both parsers | `LabeledLet · sameValue` 4/4/8, `RecLet · unitPair` 0, `Sugar · typeHole` 0, `ModuleArg · typeHole` 0 | Call arguments in a module header (361b813ae9) |
| Statics_TypeEquality families, holes, closed holes, labels, entries, two definitions and respellings | Comparison, meet, precision, elaboration, casts and binders | `OneFamily · signature` 0, `TypeHoles · signature` 0, `TypeClosed · signature` 0, `TypeLabels · signature` 0, `TypeEntries · implicit & wild` 3/6/1, `TypeThrough · signature` 0, `TwoDefs · declHole & implicit` 1/2/2 | Holes in a path argument (1aa701a750) need a path too |
| Statics_Kinds.Gen.program and entry_program | Kind checking, embedded type marks, coverage and entry spellings | `Kinds · sameName` 3/2/3, `Entries · tupleArg` 12/8/13 | Wrong kind for a recursive reference (1072e85c8b) |
| Statics_TypeSites.gen_triple, gen_edit | Agreement of three signatures and dependencies after edits | `Site · sameName` 0, `SiteKnown · unitPair` 0, `SiteEdit · unitPair` 0 | A type resolved in the wrong member scope (4df4c5eff0) |
| Statics_ModuleNames.gen_binding | Names of modules bound in patterns versus projection | `Binding · twoUnitLets` 0, `Binding · unknownArg` 0 | Tuple pattern alias unavailable in a later type (9c3d92c49e) |
| Statics_Naming.gen_program and gen_meeting | Name retention, consistency of ways to meet types, ShownReadsBack | `Naming · sameName & typeHole` 2/4/2, `Meeting · applyHole & implicit` 8/9/7 | Name under an arrow after the module ends (c414308302) |
| CoverageLaws.gen_type, gen_pat, gen_arm, gen_programs | Exhaustiveness and redundancy against enumeration, typed program and evaluator checks | `Match · Nat & float` 9/8/4, `MatchProgram · typeApplyHole` 0 | A changed constructor payload during matching (0e8e2fffd6) needs a cast |
| Stepper_TypeNames.program, LabelSoundness.program, named and partial calls, sums with holes | Names in steps, label soundness and ShownReadsBack | `Stepper · namedType & wild` 5/6/5, `Labels · tick & typeApplyHole` 4/4/8, `LabelPartial · unitPair` 0, `LabelNamed · unitPair` 0, `Builtin · unitPair` 0, `SumHole · unitPair` 0 | Labels supplied by a cast (#3867) |
| ModuleDesign.gen_members and gen_second_names | Named versus written signatures, alias, module versus let, errors, recursive functions and all four ShownReadsBack laws. Second names also feed HiddenTypeLaws and ModuleCallsDesign | `Members · twoUnitLets` 0, `Members · sameValue` 0, `Second · twoUnitLets` 0 | Two unit fields and shadowed inner values |
| HiddenTypesDesign.draw and client, ModuleCallsDesign.gen_call | Representation change, known types, disclosure, aliasing, equal and distinct calls | `HiddenDesign · unknownArg` 0, `CallsDesign · unknownArg` 0 | Unknown module argument |
| ModuleNameLaws.gen and Abstract.generate | Paths, scope, hiding, casts, equivalent spellings, tuple projections and public observations | `Paths · unitPair` 0, `Abstract · tupleArg & wild` 11/10/6 | A path renamed in the wrong scope (6535a32b66) |
| ModuleEquality.gen_arg, gen_typ_pair, gen_context, gen_wider_pair | Equivalence, congruence, interchangeability, order and no subtyping | `Argument · nestedSig & typeApply` 5/4/4, `Triple · repeatedType` 2/0/2, `Context · unitPair` 0, `Wider · tupleArg & typeApply` 2/0/1 | Identical members in a signature. Equivalence deliberately excludes holes |
| ModuleEquality module, escape, distinct, order and scope pairs | Strengthening, dependency on a parameter, distinctness, order independence, endings of scopes | `Strength · unitPair` 0, `Escape · unitPair` 0, `Distinct · abs & abstract` 0/0/1, `Order · repeatedType` 0/1/0, `ScopePair · eq & fun` 17/13/7, `ScopeTypes · unitPair` 0 | Wrong owner after a scope ends (9349a87dd7) |
| ModuleEquality.gen_call, ModuleHoles.gen | Giving an argument or function a name, replacing parts by holes | `NamedCall · unknownArg` 0, `ModuleHoles · unknownArg` 3/4/2 | Argument with its type hidden |
| Evaluator_ModuleLaws.gen_drawn, gen_cast and gen_sig | Model of every step, printed values and casts through unknown | `Model · unitPair` 0, `Cast · unitPair` 0, `EvalSig · repeatedType & typeHole` 8/14/10 | Cast drops or changes a member (0e8e2fffd6) |
| Evaluator_ModuleLaws.gen_hole_use, gen_stuck, gen_declarations and gen_wide | Hole filling, steps versus evaluation, path and declaration errors, sealing extra members | `ItemHole · repeatedType & typeApplyHole` 3/5/4, `Blocked · unitPair` 0, `Decl · unitPair` 0, `FaultDecl · unitPair` 0, `WideMod · unitPair` 0 | Loss of module sharing during a step (b2abc33b6a) |
| ProgramEdits.gen and gen_probing | Incremental versus fresh evaluation on typed and corpus inputs, type safety after edits and Programs probe coverage | `Edit · Hole & type argument` 11/8/8, `Edit · Hole & annotation` 4/6/8, `Probe · Own2` 0 | A declaration change leaves stale evaluation. One edit cannot perform a sequence |
| RoundtripFuzz.action_of, wide_action_of, select_of, edits_of | Round trip, selection replacement, arrow escape, cursor inspection, MakeTerm, MapPieceIdentity, Tab and TypingOrder | `Action · Paste` 0, `Wide · ZWJ` 0, `Select · Paste` 0, `Edits · Paste` 0, `SelectEdits · rePaste` 8/12/11, `ArrowEdits · rePaste` 8/12/11 | Selection across combined characters (0459f126f9) |
| EditSequence.source, slide_source, block and pastes | Edit Sequence, History Law and Completion Law | `Source · family` 1/0/0, `SlideSource · ZWJ` 0, `Block · ZWJ` 0, `Pastes · ZWJ` 0 | Paste after an existing quote or probe (32a08a4334) |
| EditSequence.histories_of, quoted_deletion, CompletionLaw.cases and TextField.cases | Crash, id, caret, undo, offer and independent text-field checks | `Histories · ZWJ` 0, `SlideHistories · ZWJ` 0, `Quoted · ZWJ` 0, `Completion · ZWJ` 0, `TextField · Copy & let` 10/5/5 | Joined emoji in a selection or paste |
| TypingOrder.gen_tree for expressions, patterns, types, binders, hypotheses, items and derivations | Order, spelling changes, ParserPieces, TypingJudge, action sequences | `TreeE · unknownArg` 2/0/2, `TreeP · multi` 0/0/1, `TreeT · unitLet` 2/1/0, `TreeM · unitLet` 0/3/0, `TreeS · implicit` 2/1/1 | Partial delimiter in a signature (1463737ce0) |
| TypingOrder.gen_case, gen_edit, gen_actions, gen_history, gen_change | Order, single edit compared with settled whole, subsequent edits and word identity | `Local6 · splitKeyword` 0, `Scripted · splitInSignature` 0, `Actions · unitLet` 1/0/0, `Change · unknownArg` 1/0/1 | Pasting a partial keyword (e98ba35bce) |
| TypingJudge.histories and gen_edited_program | Finished text, delimiter ids and evaluation after repair | `Judge · Cut & declHole` 1/0/0, `EditValue · sameValue` 3/4/1 | Keyword joins can occur by chance when the delimiter is split |
| RoundtripFuzz.Written.gen and unfinished_text, PrintReadsBack.OfForms and drawn | Finished and unfinished printing and reading, round trips | `Written · sameValue` 2/1/0, `Unfinished · typeApplyHole` 2/2/5, `Forms · implicit` 1/1/1, `Ungrouped · doubleHole` 1/2/5, `ReadBack · ZWJ` 10/5/13 | An unfinished form drops a token (cd32e56c96) |
| Printed.Law.gen, Mistyped.programs, ParserAgreement.arb_text | Meaning, changes under grouping, read-back of broken items and parser agreement | `Printed · unitLet` 4/6/6, `Mistyped · fold` 1/0/0, `Agreement · implicit` 0/0/1 | Token grouping after a pasted word (e98ba35bce) |
| ParserPieces.arb_tokens, gen_place, arb_lines, arb_exp_text and arb_body_text | Piece joins, recovery, formatting, derivations, mapping edits to pieces | `Tokens · forall` 0/1/0, `Place · unknownArg` 0/1/0, `Lines · signature` 0/1/0, `ExpText · moduleCall` 0/1/0, `BodyText · unitLet` 8/7/8 | Paste inside a quote or a comment (ae7a7123f2) |
| MenhirFuzz.arb_fuzzed and fuzz_whitespace | Menhir versus editor, FastParse, ExportAll share round trip and ProjectorEdits reload | `Fuzzed · signature` 5/2/1, `Fuzzed · cr` 0, `Fuzzed · tab` 0 | Clipboard literals with CR or tabs (aaabaa11e4) |
| AbbreviateCuts.gen_text and value generators | Cut widths, read-back and marks on shortened values | `Abbreviate · tab` 0, `Abbreviate · cr` 0, `Cut · Fun & Nat` 2/3/9, `CutList · SigHole` 0 | Joined emoji width, but no caret |
| SaveLeft.Law.steps and ConversationLaw.steps | Saving the old editor on departure, conversations after rename and undo | `Save · Rename` 0, `Chat · Save` 0, `Chat · Edit` 0 | Wrong conversation after renaming (4e3f3189bd) or save after a mode change (2cd6d245c4) |
| LivePage.gen_steps | Live state through undo, redo, switch, import, crash and restoration | `Live · Log` 0, `LiveLog · Rename` 0 | Restoring a stale culling range on import (d97da82cc2) |
| Menhir small members, minimal paths and small expression and type trees | Module and signature display, marks on items, quick syntax traversal and type paths | `ModuleSmall · SigItemModule` 0, `SignatureSmall · ModItemModule` 0, `Maker · SigItemHole` 0, `QuickExp · ApExp & SigItemHole` 0/1/0, `QuickType · EmptyHoleTPat & SigItemModule` 8/4/8, `Curated · SigItemModule` 8/9/8 | A member below a malformed binder (#3661) |
| Programs.gen_route and paths in gen_box | Sibling alias, recursion and changing-argument checks, including hidden clients | `Route · four signature steps` 0, `Box · unknownArg` 0 | Scope left by an intermediate projection (6535a32b66) |
| CtxIndex.gen_step and Arms.gen_projection_edge | Indexed lookups versus linear search, projections across malformed pieces | `Ctx · signature` 0, `Arms · twoUnitLets` 0 | A nearer binding captured by a stale lookup (#2478). Index actions cover the bindings separately |
| TypingOrder.compact_source, agent_expression, gen_run, other tree sorts | Retyping, agent edits, touching symbols and parser pieces | `Compact · unknownArg` 1/0/0, `Agent · ZWJ` 0, `Symbols · ZWJ` 0, `TreeTP · signature` 0, `TreeMP · theorem` 0/1/1, `TreeH · member` 0, `TreeDE · member` 8/13/9, `TreeDT · member` 0, `TreeDP · doubleHole & rec` 5/3/1 | A symbol or partial delimiter taking a neighbour (e98ba35bce) |
| ParserPieces.gen_line and biased token streams | Recovery at line and operator boundaries, reading misplaced items | `Line · typeApplyHole` 2/4/3, `OpTokens · ZWJ` 0, `Semis · ZWJ` 0 | A semicolon moved across a malformed item (463f94d2d7) |
| EditSequence.fragments, projector fragments, slide slices and blocks | History after paste, undo and redo, tab dispatch on offers, slide edits | `Fragments · ZWJ` 0, `ProjectorFragments · ZWJ` 0, `Slides · ZWJ` 0, `SlideBlock · ZWJ` 0, `SlideQuick · ZWJ` 0 | A caret in a multi-code-point character (0459f126f9) |
| CompletionLaw.scenarios and calls | Agreement of Tab with accepted completions | `Scenarios · list & typeHole` 7/6/12, `CompleteCalls · ZWJ` 0 | A pasted delimiter changing a pending offer (1463737ce0) |
| MapPieceIdentity.Case.arb and ShownReadsBack.source | Identity after local edits and validity of displayed code | `Piece · unknownArg` 0/0/2, `Shown · ZWJ` 3/2/3 | Pasted fragments changing token boundaries (e98ba35bce) |
| HazelDOM.arb_value for Html and Attr | View and attribute interpretation, well-typed generated trees | `Html · ZWJ` 0, `Attr · ZWJ` 0 | Can check a constructor payload (casts in #3867 are absent here) |
| MenhirParser.AST.gen_string_literal | Text and printing laws through syntax generation | `Grapheme · let` 0/1/0, `Grapheme · cr` 0 | Joined emoji count in the abbreviation and caret cases (0459f126f9) |
| ModuleBranches.gen_program / gen_with_holes | Binding hidden modules before choices, branch order, grouping, added holes, abstraction and evaluation | `Branch · twoUnitLets` 0, `BranchHoles · twoUnitLets` 0 | One branch exposes a hidden member (6535a32b66) |
| ModuleQuestions.gen_literals, gen_drawn and gen_use | Literal path equality, symmetry, product consistency, meet, execution of accepted clients | `Literal · unknownArg` 0, `QuestionUse · unknownArg` 0 | Paths ignoring the identity of an argument (35909d3cf3) |
| ModuleScopes.gen_items | Errors in a module versus errors in a sequence of bindings | `ScopesNew · twoUnitLets` 0 | A name resolved through a binding that ended (9349a87dd7) |
| Statics_FamilyMeet.gen_families | A family meet agrees with joining by layers | `Families · signature` 0 | An applied recursive type with parameters in a different order (0c27fc219c) |
| PrettyPrint.gen_multiline_program | Formatting preserves token text across lines | `Multiline · ZWJ` 0, `Multiline · cr` 0 | Literal whitespace was interpreted as layout (aaabaa11e4) |

## What a pair count changes

These are samples of the pair counts behind the ranking. A pair is counted even if the second feature occurs first. For instance, a separate order-sensitive check found import **before** a crash in 415/473/441 live-page histories. The larger number below includes histories with a crash first. The clipboard stream is the paste block with select-all as its supplied selection. The general history stream draws its own selections.

| Stream and features | First | Second | Both |
|---|---:|---:|---:|
| Running program, nested signature and repeated written type | 28/43/34 | 10/16/14 | 0/4/0 |
| Original design members, nested signature and repeated written type | 594/600/563 | 171/160/156 | 76/70/75 |
| Final design members, repeated nested name and two unit fields | 178/198/161 | 208/237/224 | 131/147/128 |
| Final module questions, repeated nested name and two unit fields | 945/904/926 | 1017/1021/1049 | 561/556/592 |
| Full expression, application and signature item hole | 121/122/142 | 73/63/63 | 1/0/0 |
| Full type, tuple type pattern and module signature item | 184/188/212 | 64/79/73 | 7/13/15 |
| Original single edit at size 6, paste and keyword join | 384/359/393 | 0 | 0 |
| Paste block, copy and paste from clipboard | 691/681/646 | 930/894/875 | 691/681/646 |
| History, paste and undo | 1852/1880/1865 | 1062/1033/1107 | 993/966/1026 |
| Text field, copy and paste | 59/45/50 | 1750/1753/1748 | 59/45/50 |
| Abbreviated text, joiner and combining mark | 741/773/743 | 766/742/740 | 356/343/318 |
| Whitespace fuzz, joiner and newline | 137/121/138 | 1639/1613/1626 | 118/106/120 |
| Save on departure, save and undo | 373/390/365 | 1910/1909/1916 | 360/373/354 |
| Conversation, rename and undo | 1672/1646/1701 | 1687/1648/1692 | 1426/1367/1448 |
| Live page, import and crash | 824/923/891 | 1324/1295/1299 | 609/697/658 |
| Live page with log import, import log and undo | 521/523/482 | 1511/1501/1531 | 450/429/407 |

The new keyword generator itself joined a word in 2,000/2,000/2,000 draws. The size-3 quick input mixed that setup into 77/91/63 draws. On the merged branch the hole-law inputs contained a parenthesized name annotated with a hole 54/48/44 times. These numbers describe input to the law before it made further holes.

## Checks on the widened generators

I ran the 22 affected laws with their full counts at each of the three seeds. The requested total was 13,570 cases per seed. Assumptions can require extra draws and a failed part stops early. The five module design laws requested 5,000, the four hidden-type laws 400, the three module call laws 120 and the four display laws 800. Naming a module requested 150 and adding holes 600. The one-edit comparison requested 5,000. Edit Sequence, History and Completion each requested 500. I repeated the affected call and completion runs after shortening the setup.

Seed 42 passed. Giving the function a name changed the verdict at seeds 1 and 338. A deletion left stale molds at 338. The latter came from the old deletion arm after the distribution changed. The two signature additions and the pastes themselves produced no further failing comparisons on the final branch. See [the reduced inputs and dev replays](found.md) for the two failures and two issues in the tests.

I reused the signature renderer and scope checks and factored the three copies of the same arbitrary and printer into `module_cases` at `test/statics/Test_ModuleDesign.re:3987`. The call generator now carries extra declarations with the alternatives that use them, as `gen_arg` does. The local reduction used the parser and statics query from the naming check at `test/statics/Test_ModuleNameLaws.re:169` and the editor's `fault_after` at `test/Test_TypingOrder.re:1568`. The history shrinker at `test/Test_EditSequence.re:958` removes actions. To minimize a single selection I had to shorten its source and move its endpoints together, retaining only candidates with the same stale molds. That search and the census stayed local.

No quick tests were added. The existing 22 took 3.68 processor seconds in total in the 16-shard quick suite. The longest was History at 0.35 seconds. The naming test took 0.22 seconds there and up to 0.69 seconds when run alone in a fresh process after the final edit. The suite numbers measure the whole tests, not a time difference attributable to generation.

To fit the quick budget, the signature checks now sample 1 named signature, 1 alias with 2 of its 9 combinations, 3 module lines, 12 fault cases and 1 recursive case. Alias and recursion use the short pair. Naming and holes each draw one client. Edit Sequence tries two keyword setups, History one history with at most six blocks, and Completion two short inputs with Tab. Longer histories, slide excerpts, the other alias combinations and the broader call and signature distributions remain in the full runs.

`make fmt`, `make ci-check`, `make ci-test-perf` and `make test-quick` passed. The quick run reported 15,170 tests, four skipped and no failures. I did not run the unrelated slow suites.
