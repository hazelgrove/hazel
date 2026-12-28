# User-defined livelits after the September agreement

**Keep `SpliceRef` unindexed.** A single list can hold any number of refs of different splice types. Put each declared type on the code and check the generated function against the particular list at **each Macro use**. This replaces the earlier recommendations based on the paper alone.

[PR #2597](https://github.com/hazelgrove/hazel/pull/2597) names the 23 September 2026 agreement. I used its 28 September status and explicit departures for intent, and its [26 October head](https://github.com/hazelgrove/hazel/tree/c7f9249802633d6ee6c6a6553cddb38d3a127cc2) for behavior. **(a)** means something #2597 had is missing in the split. The part numbers are suggested homes, with no promise that a later part restores it. **(b)** means the follow-up or PR explicitly chose a different design. **(c)** asks for a decision that neither settles. A row can contain more than one issue.

Numbers preserve the original fifteen. In the #2597 column, **Doc** is `docs/livelits.md`, **U** and **S** are `src/language/statics/{UserLivelit,Statics}.re`, **P** is `src/haz3lcore/projectors`, **L** is `P/implementations/LivelitProj.re`. Slide paths start at `hazel-programs/docs/livelits`. N, S and F in the next column refer to the split programs below.

| Paper | #2597 at c7f92498 | Nine parts through #3446 | Verdict |
|---|---|---|---|
| **1. Splice types.** Record the type at creation and check later code against it. | `new_splice((IntT, Some(IntLit(0))))` wrote `(0:Int)`. Set keeps the ascription around fresh code. `true : Int` got a mark. `AnyT` leaves the code to supply its type. P/UpdateCmdRunner.re:36–60, P/SpliceStore.re:138–179,236–271. | #3443 takes source strings and discards `IntT`. S1 got `true + 1` without a mark. | **(a)** #3443 lost ascriptions. **(b)** Keep the uniform handle. The paper too writes plain `SpliceRef`. |
| **2. Provider code.** Check initial and replacement code using only permitted names. | Both take `Exp`. A local `x` in `quote x end` was unbound. Antiquotes compute code in lexical scope. Once written, splice text belongs to the client, even if a builtin is shadowed. Doc:134–145, S:1973–2039. | #3443 parses strings at insertion. The provider's undeclared `"x"` picked up 8 in S2–S3. | **(a)** #3443 restore quotation, unquotation and literal lifts. **(b)** Keep the distinction between inserted client text and closed Macro code. |
| **3. Actions.** HTML handlers emit only the declared Action. | Doc:61–75 and PR “The signature is the paper's” use plain `Html.T`. An Int action definition with `Attr.on_click(true)` checked and sampled `OnClick(true)`. | #3447 parameterizes HTML. #3452 removes the parameter. #3456 wrote `3 + true` after a click (N6). | **(b)** Plain HTML is deliberate. **(c)** What should stop a bad event from changing state? |
| **4. Command types.** Only views read results. Update must produce a Model. | `do p <- c in body` infers the input and output types of bind and checks the command family. An update reading a splice and an Int update returning `Pure(true)` after allocation both got marks. Doc:93–110, S:3046–3130. | #3443 exposes raw `Bind`. S6 got a run-time rejection for the read but wrote the Bool. | **(a)** #3443 restore typed sequencing, including errors in continuations. |
| **5. Model validation.** Check a closed model at its declared type. | Wrong type marked. With `let x = 3`, projected `^n(x)` gave 3 and the sampled view said `3`. The same elaborated model feeds both in that run (S:886–912,2248–2302). | #3453 also accepts the open model. #3456 independently drew `?` (N5). | **(a)** #3456 lost the common evaluation. **(c)** May a model depend on client names outside splices, especially after a click? |
| **6. Functions in models.** Require serialization. | The PR's “Still open” explicitly sets aside that restriction. Function and handler-bearing `Html.T` models ran. An update carrying a closure can stay temporary with a warning instead of overwriting text (L:18–24,1112–1120). | #3453 accepts both (N4). No corresponding closure check in #3456's write path. | **(b)** No ban on function types. **(a)** #3456 restore the safeguard on actual values. |
| **7. Lasting state.** Persist the state in syntax. Resumption assumes purity. | Splice state is in the text (Doc:116–133). The temporary fallback above is explicitly lost on undo or external edits. It does not define replay for cells or foreign queries. | #3445 gave 1 then 9 for identical source. #2873 adds cells and actions (F and Cells). | **(c)** What must save, undo and replay reproduce for these additions? |
| **8. Expansion.** Generate code and an ordered ref list, validate and apply it. | `expand` **is a sum** of `Functional(Model -> Expansion)` and `Macro(Model -> (Exp, List(SpliceRef)))`. Functional errors are at definition. Macro runs on refs with blank payloads. Each decoded use checks its own arrow to Expansion. Only the Int use of `^bang` got `BadMacroExpansion`. Doc:61–91,186–219, U:753–768,798–846,1113–1166, S:2302–2487. | #3453 checks a bare function. #3443 gives it evaluated refs. Neither arm as a constructor, generated code, nor a check per use exists (N9, S4). | **(b)** Keep Functional. **(a)** #3453 restore the sum and signature, #3443 the Macro path and diagnostics. |
| **9. Hygiene.** Client names stay client-bound. Provider dependencies are explicit. | `hygiene/{capture,context,generated-binders,abs}.hz` gave 11, 3, [2,2], [1,2]. Arguments avoid capture, Macro helpers resolve against builtins, `Abs` names binders freshly. Raw named constructors can capture. Provider closedness is only a convention (Doc:80–81,397–443, S:2334–2373,2409–2455). | #3453 allows lexical helpers. #3443 passes client values safely but has no generated binders or closed code check (N7–N8, S5). | **(a)** #3443 restore Macro hygiene. **(c)** Which dependencies should init and update be allowed to use? |
| **10. Live calls.** Collect, resume and let the client select a closure. | One projected call inside `f` gave samples `Text("2")` and `Text("5")` for `(f(2),f(5))`. L:850–891 picks the latest HTML from the run, with all its refs together. | #3443 picks the latest sample independently per splice or reconstructs lets. S7 could show neither argument. | **(b)** Sampling replaces the two phases. **(a)** #3456/#3443 restore a coherent view. **(c)** Is a call selector required? |
| **11. Partial results.** Distinguish no answer, a value and partial code. | P/ViewCmdRunner.re:20–29,150–185 gave `Some(Indet)` for both `?` and `? + 1`, `Some(Val(3))` for 3. No partial syntax payload. A ref already carries a run's answer. | #3443 gave None for the hole, Val for the stuck addition (S7). | **(b)** Value or empty Indet is deliberate. **(a)** #3443 restore the value test. |
| **12. Identity.** A ref names one allocated splice. | A forged ref delivered 42. In `macro-parameter.hz`, listing a nonexistent ref gave two typed holes and no mark. See U:453–479,604–625, S:2314–2333,2494–2503. A whole-model ref could also lose its wrapper (S:897–905). | #3443 also accepts an invented payload and can lose the outer ref (S4, S9). Both versions refresh ids on set. | **(b)** Fresh replacement ids. **(c)** Should handles be opaque? Missing-ref diagnostics and the wrapper defect predate the split. |
| **13. Parameters.** Typed arguments, abbreviations, partial application and missing-argument errors. | Doc:146–183, S:2536–2636. A closed tuple worked directly and by abbreviation. Type parameters work too (`either/either-typed.hz`). Missing arguments, client variables and a partial tuple got marks. | #3453 accepts only a model, rejects the abbreviation (N3). Bare unparameterized `^n` stayed `^n` on both builds. | **(a)** #3453/#3456 restore value and type arguments, direct uses, aliases and missing-argument marks. **(c)** Go beyond the closed single parameter? |
| **14. Packaging.** Export like other definitions. | `module Lib = { let ^n = … } in Lib.^n(4)` gave 4. See test/Test_LivelitMembers.re:51–150 and S:1555,3548. | #3453 rejects the member (N1). | **(a)** #3453 restore qualified names. Like direct application, this landed after the PR's description of the limitation. |
| **15. Display.** Sized editors and optional rendered results. | With a field ref, widths 1 and 70 produced different minima, including for a user `^slider`. For 3 I got a result node, for `? + 1` my fallback. P/ViewCmdRunner.re:32–78,118–185, L:386–407. | #3443 ignores dimensions, can show `?` for a result and loses the shadowing editor (S8–S10). | **(b)** Minimum width with growth. **(a)** #3443 restore sizes, result nodes and lookup through the resolved definition. |

## Decisions for the designer (c)

1. **State after an event.** May an open model such as `^n(x)` become a literal on update? Specify what survives undo and reload when a foreign key, cell or temporary value is involved (5, 7).
2. **Provider dependencies.** Require a closed definition with member helpers, declare captures, or make the same lexical bindings available at events? An outer `x = 8` worked in Functional expansion but init returned the name `x` (9).
3. **Action errors.** With plain HTML retained, should dispatch check the message against Action before writing a model (3)?
4. **Ref authority.** May authors construct or inspect ids and payloads, including inside update? An opaque, still unindexed handle would prevent the fabricated 42 (12).
5. **Open arguments and currying.** Is one closed argument, possibly a tuple, enough? The paper's plot of client-computed averages and partially applied slider need more (13).
6. **Choosing a call.** Is the latest whole view enough, or should the client choose between 2 and 5 (10)?

## For the author, in part order (a)

- **#3453** Restore the single signature with both arms, ordinary member errors, type and value applications, abbreviations, diagnostics and module exports.
- **#3456** Run the view with its own model sample, apply the same arguments in the projector and guard writes of closure-bearing values.
- **#3443** Restore typed `do`, `Exp` operations, durable ascriptions, quotation and fresh binders, per-use Macro checking, consistent live refs, Indet, dimensions and result display.

## Evidence from the paper and the nine parts

The following comparison retains the original program numbers. “Different” below means different from PLDI 2021. The table above gives the verdict after September.

## Does the built-in slider complain on dev?

Yes. On dev 1914ec3d, `let x = 3 in ^slider(x)` gets “Bad internal livelit model”. With no binding it also reports “Variable x is not bound”. CLI `run` leaves the bound example as `^slider(3)`. It also flags `^slider(1+2)` and leaves `^slider(3)`, while a literal `^slider(3)` checks and runs to 3. The built-in slider accepts integer literals and a minus applied to one (`src/language/Livelit.re:19–25`). After checking the argument against the model type, `src/language/statics/Statics.re:2234–2263` passes the written term to the expander and marks failure (`src/web/app/inspector/CursorInspector.re:1167`). In #3453, `src/language/statics/UserLivelit.re:125–130,161` always supplies an expansion for a defined use.

## How to read the evidence

I compared the three supplied chapters. **D** means *Livelit Definitions*, **C** means *A Simply Typed Livelit Calculus*, and **E** means *Livelits by Example*. The paper quotations below use these three chapters. The calculus deliberately drops captures and parameters. I use the fuller interface in D and E where they differ. An absent feature is **not there yet**. **Different** means a working path makes a different choice. “Same” is about the stated behavior, with no claim of a machine-checked theorem for these branches.

Each PR number selects the source tree for the line references beside it. N and S refer to the programs after the rules. These are the heads inspected, in feature order. At these snapshots, #3447 and #3452 each have commits absent from the next head. From #3453 onward each tip is an ancestor of the next.

| Part | Branch | Commit | First contribution |
|---|---|---|---|
| #3447 | livelits-mvp-hazeldom | 424a6081 | HTML trees and event dispatch |
| #3452 | livelits-mvp-htmlproj | 6da3a327 | Standalone HTML projector and unparameterized HTML |
| #3453 | livelits-mvp-defs | 9081b92d | Definitions, checking and application |
| #3456 | livelits-mvp-proj | 65145058 | Editor initialization, drawing and update |
| #3443 | livelits-mvp-core2 | be0a348a | Splices and command interpreter |
| #3444 | livelits-mvp-jit | 1909af35 | Optional compilation |
| #3445 | livelits-mvp-foreign | 67ea78d4 | Foreign store and queries |
| #2873 | cells-and-actions | 338a6dff | Cells and actions |
| #3446 | livelits-mvp-games | 853e018c | Examples and tests only |

Paths below use these directories. For example, `S/Statics.re` means `src/language/statics/Statics.re`. To read a citation use `git show 9081b92d:src/language/statics/Statics.re | nl -ba`.

| Prefix | Directory |
|---|---|
| S | src/language/statics |
| B | src/language/builtins |
| R | src/language/dynamics |
| P | src/haz3lcore/projectors |
| I | src/haz3lcore/projectors/implementations |
| Z | src/haz3lcore/zipper/action |

## Rules and implementation

### Definition and invocation

1. **Scope and packaging.** D says “Livelit definitions are scoped and packaged like any other definition.” **Same** for lexical scope and shadowing from #3453, **different** for packaging. Only the entire pattern of a let expression can bind a livelit, and its right side must be a module literal. A module item, destructuring pattern or module variable gets a mark. See #3453 `S/UserLivelit.re:64–70,132–145,176–204`, `S/Statics.re:3501–3539,4052`. See N1 below and S10 for the exception to shadowing in the editor.
2. **Declaration and lookup.** D says the declaration “defines its name and its expansion type.” C's first EApLivelit premise looks up that name. **Same** from #3453. The caret binder and member `Expansion` supply these facts. The context holds the binding id, model, action and expansion types. A missing name is marked free. See `S/UserLivelit.re:155–168`, `S/Statics.re:1770–1781,2918–2934,2963–2979`.
3. **Implementation.** D adds “a fourth component, expansion generation” to model-view-update. **Same** seven roles from #3453. The required types are `Model`, `Action`, `Expansion`. The signature checks `init : UpdateCmd(Model)`, `update : Model -> Action -> UpdateCmd(Model)`, `view : Model -> ViewCmd(HTML)` and `expand : Model -> Expansion`. Helpers are allowed. The differences in these types matter below. See `S/UserLivelit.re:39–67,85–122`, `S/Statics.re:3501–3522`.
4. **Composition.** D says “Livelit implementations can themselves invoke other livelits.” C allows several staging strategies. **Same** for earlier bindings from #3453. The definition is checked where written, then added to the body context. It can call another expansion at run time. See `S/Statics.re:2918–2934,3501–3539`, `S/UserLivelit.re:124–130`, N2.
5. **Parameters.** E says “Livelit can declare a finite number of parameters of specified types.” It allows application, pipes and partial application by abbreviation. **Not there yet** through #3446. The sole special argument is the model. A subsequent application uses the expansion's ordinary function type if it has one. There are no parameter slots to evaluate or pass through to the view. See #3453 `S/UserLivelit.re:104–121,155–168`, `S/Statics.re:2918–2934`, #3446 `S/Statics.re:3089–3111`, N3.
6. **Missing arguments.** E says “Only livelits with no remaining parameters can be invoked” and specifies a “missing livelit parameter” error. **Not there yet** for parameters. **Different** treatment of a bare name awaiting its model. The paper has no such surface form for entering model state. #3453 gives it the expansion type even without an application and leaves the name in the term. It does not implicitly initialize it. See `S/Statics.re:1770–1781`, #3456 `Z/Triggers.re:234–247`, N3.
7. **State.** D says “The state of a livelit invocation is encoded in its model value.” C adds the splice list. **Same** for ordinary persistence from #3456. The editor writes the model in the application. #3443 stores splice code at ref positions in the same syntax. See #3456 `Z/Triggers.re:248–264`, `I/LivelitProj.re:319–328`, #3443 `P/SpliceStore.re:5–20,81–92`. **Different** for state saved only by reference from #3445 (F below).
8. **Serialization.** D requires that “the model type supports automatic serialization (so, no functions in models).” **Different** from #3453. The required type is copied from the module with no restriction on its shape, even under aliases, records or HTML attributes. See `S/UserLivelit.re:68–98,109–121,152–162`, `B/BuiltinsADT.re:399–429`, N4. Acceptance alone says nothing about a closure surviving save and reload.
9. **Model validation.** C says the second premise ensures “the model value ... is of the specified model type”. EApLivelit writes this as `∅ ⊢ model : Model`. The separate serialization restriction comes from D. **Same** expected type, **different** context from #3453. The argument is checked in the caller's context and may be a computation. The user expander always returns an application. #3456 runs the view on the elaborated model without closing the model over those same lets. See #3453 `S/Statics.re:2920–2934`, `S/UserLivelit.re:161`, #3456 `I/LivelitProj.re:178–191`, `R/UserLivelitEval.re:171–198,215–225`, N5.
10. **Initialization.** D says “The init value ... determines the value of the model when the livelit is first invoked in the editor.” **Same**. Checked in #3453, executed when the user types a space in #3456, with splice effects from #3443. Explicit applications already have a model. See #3456 `Z/Triggers.re:234–264`, #3443 `Z/Triggers.re:237–276`, N5.
11. **Action and view.** D says “The computed view is a value of type Html(Action).” **Different**. #3447 had `Html(m)` and `Attr(m)` with typed messages (`B/BuiltinsADT.re:257–265,360–381,1002`). #3452 uses plain `HTML` with unknown message types (`B/BuiltinsADT.re:259–265,362–391,1009`). #3453 connects Action to update only (`S/UserLivelit.re:109–118`). #3456 dispatches what the handler gives it (`I/LivelitProj.re:319–338`). See N6.
12. **Update.** D says “When the user triggers an event in a livelit view, it emits an Action.” Update computes the next model and a new view follows. **Same** control flow from #3456, with the typing gap in 11. The projector writes back the answer and the view cache compares the definition and model. #3443 also writes splice effects. See #3456 `I/LivelitProj.re:319–354`, `R/UserLivelitEval.re:235–253`, #3443 `I/LivelitProj.re:531–573`, `R/UserLivelitEval.re:567–590`. I checked the outgoing edit. I did not measure browser DOM updates.

### Splices, commands and feedback

Unless marked otherwise, this section cites #3443. The commands first exist as two types with only a `Pure` constructor in #3453 (`B/BuiltinsADT.re:436–446`) and run in #3456 (`R/UserLivelitEval.re:205–226`). Splices for user definitions are **not there yet** before #3443.

13. **Creation and lifetime.** D says new_splice “creates a splice of the given type and, optionally, specifies its initial contents.” E allows the count to change. **Same** allocation and variable number of splices. Init or update allocates fresh ids. Only reachable refs are written, missing code starts as a hole and set replaces code. **Different** representation. Code is a string parsed into syntax at write time. Set gives the replacement a fresh id to avoid retaining the old code. See `R/UserLivelitEval.re:460–499`, `P/SpliceStore.re:5–20,81–144`, S1–S3.
14. **Reference identity.** D says a ref “uniquely identifies that splice.” **Different**. A ref is a public constructor over a string and a value of unknown type. A provider can read the id or construct a ref without allocating a splice. An invented id does not give access to an editor for another use. Only existing or newly allocated ids become splice syntax. See `B/BuiltinsADT.re:548–552`, `S/UserLivelit.re:215–264,299–305`, `P/SpliceStore.re:127–154`, S4.
15. **Expected type.** E says “Hazel surfaces and uses the expected type when the cursor is in the splice.” C records it at creation and checks each splice against it. **Different**. Typ offers IntT, FloatT, BoolT, StringT and AnyT. The runner matches `_typ` and keeps only id and optional string. The ref payload has unknown type. Thus ordinary errors inside the code can be found but there is no retained IntT expectation to surface. See `B/BuiltinsADT.re:533–552`, `R/UserLivelitEval.re:468–483`, `S/Statics.re:2076–2086,2940–2952`. Still discarded at #3446 `R/UserLivelitEval.re:623–638`. See S1.
16. **Provider-written code.** D checks the initial expression and type “assuming only the parameters and explicitly specified set of captured bindings”. Set must obey the same scope and type. **Different**. Both commands take source strings. Neither checks against a capture set or the promised type. The text is parsed, inserted and checked as client code. A parse failure yields a hole. See #3443 `B/BuiltinsADT.re:475–491`, `P/SpliceStore.re:101–144`, `S/Statics.re:2940–2952`, S1–S3. This lets a client binding change the meaning of code supplied by the provider.
17. **Client-written code.** E says “Splices can be filled with Hazel expressions of any form, including other livelit invocations.” C expands them recursively at the use site. **Same** scope and nesting. The model traversal recognizes ref positions through parentheses, tuples, lists and constructor payloads. Arbitrary code can occupy a recognized position. See `S/UserLivelit.re:275–387`, `S/Statics.re:2076–2086,2935–2952`, S5.
18. **Command separation.** D says “The update function does not itself have the ability to request evaluation”. **Same** enforcement at execution. Update receives blank ref payloads and cannot run eval_splice. View cannot run set_splice. **Different** type discipline. Bind admits unknown subcommands and continuation answers. Even a final Pure can carry the wrong model type through a continuation. See `B/BuiltinsADT.re:459–498`, `R/UserLivelitEval.re:378–388,413–454,504–521`, `I/LivelitProj.re:537–543`, `P/SpliceStore.re:77–79`, S6.
19. **Collection.** E says “Hazel performs closure collection in two phases.” C's CCApLivelit evaluates a unique hole applied to the splices and saves the expander separately. **Different**. The ordinary program runs with real expansions. For feedback the projector asks for a sample per splice. Without one the evaluator reconstructs a term from enclosing let dependencies. This extends the #3456 definition runner (`R/UserLivelitEval.re:69–105,125–145,171–199`). See #3443 `I/LivelitProj.re:232–267`, `R/UserLivelitEval.re:107–144,163–182,211–266`, S5, S7.
20. **Resumption.** C says “the second step of closure collection ... is to fill any livelit holes that appear in the proto-environments for other livelit holes.” It resumes closed computations and leaves open ones alone. Post-Collection Resumption says the final answer agrees with full expansion in the pure setting. **Not there yet** as an algorithm or an equivalence guarantee. Ordinary evaluation or re-running a let can still give a dependent splice its value. See the paths in 19 and `S/UserLivelit.re:124–130,170`. S5 checks a dependency. A matching answer on this example does not establish the theorem.
21. **Selection.** E lets the programmer “select between the closures” without changing the expansion. **Different**. `List.max_elt` picks the highest sequence number separately for each splice if samples are available. No shared selected closure is passed to the view. With no sample, a function parameter cannot be supplied by the let fallback. See `I/LivelitProj.re:235–265`, `R/UserLivelitEval.re:110–143`, S7. This code is still present at #3446 `I/LivelitProj.re:232–267`.
22. **Live results.** D says “The None case arises when evaluation is not possible”. It distinguishes unavailable evaluation (`None`), `Val(Exp)` and `Indet(Exp)` so the provider can use partial data. **Different**. Here Indet has no payload. Failed lookup becomes an empty hole. The handler maps an empty hole to None and every other supplied result to Some(Val(v)). It never constructs Indet. See #3443 `B/BuiltinsADT.re:545–547`, `I/LivelitProj.re:257–295`, S7.
23. **Editing and result display.** D says “These editors must support all of Hazel's editing services.” It requires an editing area, a dimension in characters, opaque editor HTML and optional rendered result HTML. **Same** delegation to the sub-editor and term renderer when a ref is found. **Different** for dimensions and opacity. Both handlers ignore Dim, and `Splice` and `SpliceResult` are ordinary HTML constructors. See `B/BuiltinsADT.re:361–364,505–524,543–544`, `I/LivelitProj.re:296–304,495–505`, `P/HazelDOM.re:582–599`. See S8 for a render failure, S9 for a lost ref and S10 for a name collision.

### Expansion, hygiene and errors

24. **Expander.** C's well-formed context has a closed elaborated `Model -> Exp` generator. D says “expand returns a parameterized expansion paired with a list” of references. **Different** from #3453. Statics checks an ordinary `Model -> Expansion` function where defined and constructs `^n.expand(elaborated_model)` at the use. The evaluator runs this application. There is no separate syntax result, decode failure, reference list, or newly generated function to validate. See `S/UserLivelit.re:22–32,117–130,159–162`, `S/Statics.re:2920–2945`, N2, N7.
25. **What expand sees.** D says the system “does not make the contents of a splice available directly as a value of type Exp.” **Same** lack of access to the client's syntax. **Different** access to the evaluated value and id. In #3443 the ref carries both into expand, so expand can match them directly. All exposed splices are inside the argument, including ones the provider never selects. See `S/UserLivelit.re:215–223,275–305`, `S/Statics.re:2940–2956`, S1, S4.
26. **Expansion validation.** C, premise 5, requires that the “parameterized expansion is a function that returns a value of the expansion type” when applied to splices of their recorded types. Typed Expansion promises a well-typed result in the client context. **Different**. #3453 catches an obviously wrong return type at the definition (N9). #3443 never checks the splice-to-expander contract. A value from a ref passes through an unknown type, even when used as an Int (S1). See #3453 `S/UserLivelit.re:109–121`, #3443 `B/BuiltinsADT.re:551–552`, `S/Statics.re:2949–2959`. This is a missing guarantee at the livelit boundary. The calculus explicitly simplifies away Hazel's unknown types and error holes.
27. **Capture avoidance.** E says “variables in splices always refer to the bindings visible to the client”. **Same** for actual client splices. #3443 analyzes them in the caller before passing the model as an argument. No source is pasted under the provider's local binders. See `S/Statics.re:2940–2956`, `S/UserLivelit.re:124–130,275–286`, S5. Parameters remain absent.
28. **Context independence.** E says “Dependencies are bound relative to the livelit definition site.” D limits them to parameters and explicit captures. C takes the closed special case. **Same** lexical binding for helpers. **Different** permission. #3453 has no capture declaration, so expand can read any in-scope binding, including a function argument. #3456 can reconstruct let dependencies for the editor but lacks function arguments. #3443 also puts provider-supplied splice text in client scope (16). See #3453 `S/Statics.re:3501–3539`, #3456 `R/UserLivelitEval.re:69–105,125–144`, N7–N8, S2.
29. **Inspection.** E says “The client can inspect this expansion in Hazel via a toggle” and describes declaration information at the name. **Same** name and expansion type available in the context inspector (#3443 `src/web/view/ContextInspector.re:142–155`, name typing from #3453 `S/Statics.re:1770–1781`). **Not there yet** for a generated-expression toggle. Removing the projector restores the underlying application with model syntax (#3443 `P/ProjectorPerform.re:394–405`, `I/LivelitProj.re:421`). I did not verify cursor placement in the browser.
30. **Errors.** E says erroneous expressions “are automatically placed inside holes and do not prevent other parts of the program from evaluating”. **Same** local recovery on type errors (N9). C specifies successful premises only. It does not prescribe the UI for a failed provider. #3453 marks missing or malformed definitions and uses unknowns for recovery (`S/UserLivelit.re:55–57,132–154`). #3456 leaves a failed init uninserted, displays drawing errors and logs failed updates without writing a model (`Z/Triggers.re:235–247`, `I/LivelitProj.re:319–354`, N10). #3443 also puts update errors in the box when available (`I/LivelitProj.re:424–449,558–561`, S6). A successful command with an ill-typed payload is a separate risk (11, 18).

## Programs and observations

I ran `dune build @check` and built `src/CLI/cli.bc.js` on dev and all nine heads in separate archives with the hazel-js-upgrade switch. On dev and #3453 I ran the CLI's `analyze` and `run` on the same files. For boxes I used a temporary driver in the archives calling the existing static and evaluation helpers (`test/Test_UserLivelits.re:72–86`, `test/evaluator/Test_Evaluator_Prelude.re:381` at #3443) and the projector, space trigger and simulated click used in `test/Test_UserLivelitProj.re:87–102,216–224,459–469`. These helpers see the outgoing edit. The fixture starts with no probe samples and stubs sub-editor drawing (`test/Test_LivelitProj.re:24–34,111–148`). “Draws” refers to the virtual DOM. I did not drive a browser.

### N. Definitions (#3453) and their boxes (#3456)

Start with this program. Each row makes independent changes. For a box, wrap the application in `^^livelit(...)`.

```hazel
let ^n = {
  type Model = Int; type Action = Int; type Expansion = Int;
  let init = Pure(1);
  let update = fun m -> fun a -> Pure(m + a);
  let view = fun m -> Pure(Text(string_of_int(m)));
  let expand = fun m -> m
} in ^n(3)
```

| Case | Change | Observed |
|---|---|---|
| N1 | Put the definition alone in `{ ... }` as a module item. Separately try `let ^p = ^n in ^p(1)` as the body. | “A livelit can't be defined inside a module yet” in the first case. “Expected a module expression” in the second. |
| N2 | Set the expand body to `^slider(4) + m`. | Clean, gives 7. |
| N3 | Use `^n`, then separately `^n(1)(2)`. | Clean and still `^n` for the first. The second expects a function and finds Int, leaving `1(2)`. |
| N4 | Set Model to `Int -> Int`, initialize with `Pure(fun x -> x)`, update with `Pure(m)`, view with `Pure(Text("n"))`, expand with `m(5)` and use `^n(fun x -> x + 1)`. | Clean, gives 6. With `Pure(Text(string_of_int(m(5))))` in #3456 it also draws 6. |
| N4b | Set Model to `HTML`. Put `Input([OnInput(fun s -> 5)])` both inside init's Pure and in the application. Use `Pure(m)` for both update and view, expand to 1. | Clean, gives 1. The handler itself is inside persisted model syntax. |
| N5 | Try `^n(1+2)` and `let x = 3 in ^n(x)`. | Both clean and give 3. In #3456 the latter box shows `?` with title “Expected a value of type HTML”. The space trigger separately inserts `^n(1)`. |
| N6 | Replace view's answer by `Pure(Button([OnClick(true)], [Text("go")]))`. | Clean, gives 3. #3456 draws “go”. Clicking emits `^n(3 + true)`. |
| N7 | Put `let k = 4 in` outside the definition, expand to `m+k`, use `let k = 20 in ^n(1)`. | Clean, gives 5. With model 3 and the view showing `k`, #3456 gives 7 and draws 4. |
| N8 | Put the whole program with expand body `m+k` inside `(fun k -> ...)(2)`. | Clean, gives 5. #3456 says “Variable k is a function's parameter, which has a value only when the function is applied” even though the program applies it. The space trigger leaves `^n`. |
| N9 | Try `(^n(true), 3+4)`. Separately make expand return `true` and use `(^n(3), 3+4)`. | Both report “Expecting type Int but got inconsistent type Bool” and run to `(true:Int, 7)`. |
| N10 | In #3456 replace init, then separately the entire view function, by `?`. | No static errors for the holes. Bad init leaves the typed name, but an existing use draws 3. Bad view draws “Expected view to answer Pure(...)”. Both programs still give 3. |
| N11 | Remove update in #3443. | The definition gets “Module is missing members required by its signature: update”. The box reports “Expected view to answer a command”. |

### S. Splices (#3443)

The tuple keeps the ref inside the model. For the single-ref version below, use `type Model = SpliceRef`, initialize with `new_splice((IntT, Some("1")))`, replace `m.r` by `m` and use `^n((3))`. Extra parentheses around 3 are significant.

```hazel
let ^n = {
  type Model = (r=SpliceRef, n=Int);
  type Action = Int; type Expansion = Int;
  let init = Bind((new_splice((IntT, Some("1"))),
                   fun r -> Pure((r=r,n=0))));
  let update = fun m -> fun a -> Pure(m);
  let view = fun m -> Bind((eval_splice(m.r), fun v ->
    Pure(case v
      | Some(Val(x)) => Text("val")
      | Some(Indet) => Text("indet")
      | None => Text("none")
    end)));
  let expand = fun m -> case m.r | SpliceRef((_, v)) => v end
} in ^^livelit(^n((n=0,r=(3))))
```

For S7–S10 I also ran the projector with the actual splices from `Segment.splices(p.syntax)`. I adapted `test/Test_LivelitProj.re:111–161` in the temporary driver because its empty splices and blank drawing callbacks would hide a successful editor or result. I used a text marker for the editor callback and printed the segment given to the result callback. I separately tested the sample input by supplying two synthetic samples through `info.dynamics_at` (`P/ProjectorInfo.re:140`). This tests how the projector consumes samples. I did not measure browser sample collection.

* **S1. Type.** Change the initial string to `"true"` and the use to `r=(true)`. No static error. The trigger inserts `^n(r=(true), n=0)`. The expansion extracting the payload gives `true` despite Expansion being Int. With the single-ref model and original init, `^n((true)) + 1` also checks cleanly. CLI `run` prints `true + 1`. I checked these expansion results with a view using `EvalSplice` directly (S8).
* **S2. Scope.** Use `Some("x")` and put `let x = 8 in` around just the use. The trigger inserts `r=(x)`. The application with that field evaluates to 8. Neither the definition nor its init has an `x` binding.
* **S3. Replacement.** Make view answer `Pure(Button([OnClick(1)], [Text("set")]))` and update answer `Bind((set_splice((m.r,"true")),fun q -> Pure(m)))`. Clicking emits `^n(r=(true), n=0)`. Repeating with `"x"` under the client let emits `^n(r=(x), n=0)`. Applications with both replacement expressions checked cleanly.
* **S4. Reference.** In the single-ref version `^n(SpliceRef(("abc", 42)))` gives 42. Returning the first component instead, with String expansion, gives `"made"` on `^n(SpliceRef(("made",9)))`. Neither needed a real splice. The elaborated ordinary single-ref application printed as `^n .expand(SpliceRef("<id>", (3)))` with a generated id.
* **S5. Hygiene.** In the single-ref version put `let len = 1 in case m | SpliceRef((_, v)) => v + len end` in expand. Then `let len = 7 in ^n((len))` gives 8. With the original expand body a nested `^slider(5)` gives 5. With the tuple and `let x = ^slider(5) in` around the use, `r=(x+1)` gives 6, also shown by `Pure(SpliceResult(m.r))`.
* **S6. Command checks.** In the single-ref version try `Bind((eval_splice(m),fun q -> Pure(m)))` in update with S3's button. It checks, but clicking writes nothing and logs “eval_splice is a view's command: update can't give it”. A view trying `Bind((set_splice((m,"0")),fun q -> Pure(Text("ok"))))` also checks, then reports the converse. In N's integer example with S3's button for the click, `Bind((Pure(0),fun q -> Pure(true)))` as init or the update answer checks and actually inserts or writes `^n(true)`.
* **S7. Live feedback.** The program above draws “val” for 3, “none” for `?` and “val” for `? + 1`. Returning `Pure(SpliceResult(m.r))` shows `? + 1` itself. With `let f = fun x -> ^^livelit(^n((n=0,r=(x)))) in (f(2),f(5))`, evaluation gives `(2,5)` but the unsampled box draws “none”. Providing 22 at sequence 5 and 11 at sequence 1, in that order, gives “val” and the direct result view shows 22.
* **S8. Editor path.** `Editor(((m.r, FixedWidth(1)),fun h -> Pure(h)))` and width 70 both produce the same `livelit-splice` wrapper and call the editor. So does `Pure(Splice(m.r))`. `ResultView(((m.r, FixedWidth(8)),fun h -> Pure(case h | Some(x) => x | None => Text("missing") end)))` shows the HTML error `?` on 3. Replacing `Bind((eval_splice(m.r), ...))` by `EvalSplice((m.r, ...))` with the same continuation also checks but draws `?`. This is distinct from the live result classification in S7.
* **S9. A ref as the entire model.** With direct `EvalSplice`, `Editor`, `ResultView` or S3's set, even `^n((3))` reports that the command expects a SpliceRef. The projector looks up the original model's id in the elaborated use (`I/LivelitProj.re:327–341`). I printed that lookup alongside S4's elaboration. It picked `(3)`, inside the fresh wrapper. For the tuple it picked the whole tuple with its wrapped ref. This is a projector defect, independent of whether splices should carry values.
* **S10. Shadowing.** Rename the tuple livelit and its use to `^slider` in the `Pure(Splice(m.r))` test. It still checks and elaborates to the user definition's expand with a wrapped ref, but the editor marker becomes `?`. In #3443 `I/LivelitProj.re:205–215` skips splice creation by matching a built-in spelling, whereas drawing uses context lookup at lines 509–532.

Further #3443 controls on N worked. `3 |> ^n` gave 3. Declaring `Expansion = Int -> Int` with expand body `fun k -> m + k` made `^n(3)(4)` give 7. Calling an earlier user livelit `^z` that doubles its argument from expand as `^z(m)+1` also gave 7 for model 3.

## What the stack adds

The paper already has monads and HTML handlers. These are the particular choices and extensions in the PRs.

| Addition | Effect on the rules |
|---|---|
| HTML with handlers, #3447–#3452 | HazelDOM dispatches messages and a standalone HTML projector can rewrite HTML. Dropping the message type affects 11. See #3447 `P/HazelDOM.re:16,821` and #3452 `I/HTMLProj.re:213–238`. |
| Pure and commands, #3453–#3443 | Hazel sums and continuations implement the paper's commands. Unknown types in Bind weaken 3 and 18. See #3443 `B/BuiltinsADT.re:459–525`. |
| JIT, #3444 | Optional compiled views and Pure updates can fall back to interpretation. It adds no binding or typing rule. See `I/LivelitProj.re:307–372,405–420`, `R/HazelJitValue.re:20–35`. |
| Foreign data, #3445 | ForeignRef names an unpersisted value that an expansion can query. This affects 7, 24 and the purity assumption of 20. See `R/ForeignStore.re:1–29`, `B/BuiltinsADT.re:693–715`. |
| Cells and actions, #2873 | JS actions allow transactional writes during init and update, and cannot run in view. This extends 3 and 18 while preserving that separation. See `B/BuiltinsAct.re:1–28`, `src/language/term/Typ.re:6998–7012`, `R/UserLivelitEval.re:449–454,741–771`. |
| Game examples, #3446 | No further language rule. Pinball and Gnome Dig use foreign state and queries. See `hazel-programs/docs/livelits/pinball-aside.hz:341–358,740–745,768–773` and `gnome-dig-aside.hz:350–355,448–452` in the same directory. |

### Checks on the other heads

* **HTML.** #3447 rejects `Button([OnClick(true)], [Text("go")]) : Html(Int)` with an Int/Bool error. #3452 accepts the same button at `HTML`. This change predates user definitions.
* **F. Foreign state.** In N on #3445 use Model `ForeignRef`, init `foreign_new(1)`, model `ForeignRef(("f0",1))`, update answer `Bind((foreign_set((m,9)),fun q -> Pure(m)))`, view answer `Bind((foreign_get(m),fun y -> Pure(Button([OnClick(1)],[Text(string_of_int(y))]))))` and expand body `foreign_query(m,fun y -> y,1.)`. The program and button both showed 1. Clicking returned the same ref. Re-evaluating the original source in the same process gave 9 and the button showed 9. Reload fallback to 1 follows from the store code. I did not test a browser reload.
* **Cells.** On #2873 use `let b = floats32(1) in bind(set(cell(b,0),2.),fun q -> bind(get(cell(b,0)),fun y -> pure(int_of_float(y))))` as N's init, `pure(m+a)` as update's answer and a button sending 1. It checked, the trigger inserted 2 and clicking on model 3 wrote 4.
* **Games.** I ran `bash test/run_node.sh test 'LivelitGames'` on #3446. Both static checks passed. Both interpreter play tests failed before the view. Gnome Dig stopped at `NewGame(7.)`. Pinball applied `Tick(1000.)` then stopped at `Frames(10.)`. Both exceeded the 1,000,000-step update limit. See `test/Test_LivelitGames.re:29–49,142–180,195–262` for its parser workaround and test actions, `R/UserLivelitEval.re:36–55` for limits. The paper specifies no step count.
* **JIT and final head.** With compiled views enabled on #3444 and #3446 the counter click wrote 4, N6 still wrote `3 + true`, S1 still returned true, and S7 still drew “val” on `? + 1` and “none” for the two-call example without samples. Both Node runs logged “the compiled definition did not run” and counted 14 interpreted views including fixture setup. This verifies fallback only. With compilation off at #3446 I also reproduced N5 and S9. I did not establish equivalence of successful compiled runs.
