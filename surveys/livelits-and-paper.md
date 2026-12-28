# User-defined livelits against PLDI 2021

## Decisions for the designer

1. **Which names can a model use?** The paper checks stored state in an empty context, leaving client names to splices and parameters. From #3453 a user-defined integer livelit can take `^n(x)` under `let x = 3`, even though the editor may have no value for `x`. Follow the paper so the editor and the program agree.
2. **What can be saved?** The paper requires automatic serialization and excludes functions. #3453 checks ordinary types, so even `type Model = HTML` can hide event handlers. Follow the paper and check what can occur inside each model type.
3. **What is generated?** The paper decodes and checks a function of the listed splices. #3453 turns `^n(3)` into a call to the module's `expand` on 3, and #3443 puts splice values inside its argument. Ask whether computing the answer directly is enough for Hazel's clients.

## Baseline

On dev 1914ec3d, `let x = 3 in ^slider(x)` gets “Bad internal livelit model”. The built-in slider accepts integer literals and a minus applied to one (`src/language/Livelit.re:19–25`). After checking the argument against the model type, `src/language/statics/Statics.re:2234–2263` passes the written term to the expander and marks failure (`src/web/app/inspector/CursorInspector.re:1167`). In #3453, `src/language/statics/UserLivelit.re:125–130,161` always supplies an expansion for a defined use.

## How to read the evidence

I compared the three supplied chapters. **D** means *Livelit Definitions*, **C** means *A Simply Typed Livelit Calculus*, and **E** means *Livelits by Example*. Quoted words are from those chapters. The calculus deliberately drops captures and parameters. I use the fuller interface in D and E where they differ. An absent feature is **not there yet**. **Different** means a working path makes a different choice. “Same” is about the stated behavior, with no claim of a machine-checked theorem for these branches.

Each number below selects the source tree for the line references beside it. These are the heads inspected, in feature order. The first two adjacent pairs are not literal Git ancestor pairs at these tips.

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

1. **Scope and packaging.** D says “Livelit definitions are scoped and packaged like any other definition.” **Same** for lexical scope and shadowing from #3453, **different** for packaging. Only an expression let's whole pattern can bind a livelit, and its right side must be a module literal. A module item, destructuring pattern or module variable gets a mark. See #3453 `S/UserLivelit.re:64–70,132–145,176–205`, `S/Statics.re:3501–3539,4052`. See N1 below.
2. **Declaration and lookup.** D says the declaration “defines its name and its expansion type.” C's first EApLivelit premise looks up that name. **Same** from #3453. The caret binder and member `Expansion` supply these facts. The context holds the binding id, model, action and expansion types. A missing name is marked free. See `S/UserLivelit.re:155–168`, `S/Statics.re:1770–1781,2918–2934,2963–2979`.
3. **Implementation.** D adds “a fourth component, expansion generation” to model-view-update. **Same** seven roles from #3453. The required types are `Model`, `Action`, `Expansion`. The signature checks `init : UpdateCmd(Model)`, `update : Model -> Action -> UpdateCmd(Model)`, `view : Model -> ViewCmd(HTML)` and `expand : Model -> Expansion`. Helpers are allowed. The differences in these types matter below. See `S/UserLivelit.re:39–67,85–122`, `S/Statics.re:3501–3522`.
4. **Composition.** D says “Livelit implementations can themselves invoke other livelits.” C allows several staging strategies. **Same** for earlier bindings from #3453. The definition is checked where written, then added to the body context. It can call another expansion at run time. See `S/Statics.re:2918–2934,3501–3539`, `S/UserLivelit.re:124–130`, N2.
5. **Parameters.** E says “Livelit can declare a finite number of parameters of specified types.” It allows application, pipes and partial application by abbreviation. **Not there yet** through #3446. The sole special argument is the model. A subsequent application uses the expansion's ordinary function type if it has one. There are no parameter slots to evaluate or pass through to the view. See #3453 `S/UserLivelit.re:104–121,155–168`, `S/Statics.re:2918–2934`, #3446 `S/Statics.re:3089–3111`, N3.
6. **Saturation.** E says “Only livelits with no remaining parameters can be invoked” and specifies a “missing livelit parameter” error. **Not there yet** for parameters. **Different** for a bare name awaiting its model. #3453 gives it the expansion type even without an application and leaves the name in the term. It does not implicitly initialize it. See `S/Statics.re:1770–1781`, #3456 `Z/Triggers.re:234–247`, N3.
7. **State.** D says “The state of a livelit invocation is encoded in its model value.” C adds the splice list. **Same** for ordinary persistence from #3456. The editor writes the model in the application. #3443 stores splice code at ref positions in the same syntax. See #3456 `Z/Triggers.re:248–264`, `I/LivelitProj.re:319–328`, #3443 `P/SpliceStore.re:5–20,81–92`. **Different** for state saved only by reference from #3445 (F below).
8. **Serialization.** D requires that “the model type supports automatic serialization (so, no functions in models).” **Different** from #3453. The required type is copied from the module with no restriction on its shape, even under aliases, records or HTML attributes. See `S/UserLivelit.re:68–98,109–121,152–162`, `B/BuiltinsADT.re:399–429`, N4. Acceptance alone says nothing about a closure surviving save and reload.
9. **Model validation.** C, EApLivelit premise 2, checks the model at its declared type in the **empty** context. **Same** type check, **different** context from #3453. The argument is analyzed in the caller's context and may be a computation. The user expander always returns an application. #3456 runs the view on the elaborated model without closing the model over those same lets. See #3453 `S/Statics.re:2920–2934`, `S/UserLivelit.re:161`, #3456 `I/LivelitProj.re:178–191`, `R/UserLivelitEval.re:171–198,215–225`, N5.
10. **Initialization.** D says “The init value ... determines the value of the model when the livelit is first invoked in the editor.” **Same**. Checked in #3453, executed on the space trigger in #3456, with splice effects from #3443. Explicit applications already have a model. See #3456 `Z/Triggers.re:234–264`, #3443 `Z/Triggers.re:237–276`, N5.
11. **Action and view.** D says “The computed view is a value of type Html(Action).” **Different**. #3447 had `Html(m)` and `Attr(m)` with typed messages (`B/BuiltinsADT.re:257–265,360–381,1002`). #3452 uses plain `HTML` with unknown message types (`B/BuiltinsADT.re:259–265,362–391,1009`). #3453 connects Action to update only (`S/UserLivelit.re:109–118`). #3456 dispatches what the handler gives it (`I/LivelitProj.re:319–338`). See N6.
12. **Update.** D says “When the user triggers an event in a livelit view, it emits an Action.” Update computes the next model and a new view follows. **Same** control flow from #3456, with the typing gap in 11. The projector writes back the answer and the view cache compares the definition and model. #3443 also writes splice effects. See #3456 `I/LivelitProj.re:319–354`, `R/UserLivelitEval.re:235–254`, #3443 `I/LivelitProj.re:531–573`, `R/UserLivelitEval.re:567–590`. I checked the write, not the browser's DOM diff.

## Programs and observations

I built the named heads in separate archives, using the hazel-js-upgrade switch and `dune build @check` before compiling. For dev and #3453 I ran the CLI's `analyze` and `run` on the same files. For boxes I used a temporary driver in the archives calling the existing static and evaluation helpers (`test/Test_UserLivelits.re:72–86`, `test/evaluator/Test_Evaluator_Prelude.re:381` at #3443) and the projector, space trigger and simulated click used in `test/Test_UserLivelitProj.re:87–102,216–223,459–469`. The latter sees the outgoing edit. The fixture starts with no probe samples and stubs sub-editor drawing (`test/Test_LivelitProj.re:24–34,111–148`). “Draws” refers to the virtual DOM. I did not drive a browser.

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
