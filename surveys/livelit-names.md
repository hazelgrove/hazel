# Names on a click in a user-defined HTML livelit

I checked #3456 at `65145058b1069bc21aff1b5ffdb346e4bde3002e` (both the pull head and `livelits-mvp-proj`). All line numbers below refer to that tree, relative to `src/` unless indicated.

**The preview loses access to use-site names during the click and redraw.** The names survive in source and still work in the program result. The definition's own captured helpers survive as values.

## Headless preview

The hosted URL returned 403. I built the web app locally with the instructor settings and opened scratchpad share URLs in fresh headless Chromium contexts on loopback. The build stamp was `5909ca5980` on the survey branch. Its only change from the head above was this Markdown file. I clicked the button in the defined livelit, read the editor via “Encode Scratchpad in URL”, and checked the box and the separate result below. These are browser observations. I used the supplied harness observation for comparison.

For (a)–(c) I used this template. The table gives the entire argument M of `^^livelit(^page(M))`. The surrounding program stayed in place.

```
let ^page = { type Model = HTML; type Action = HTML -> HTML; type Expansion = HTML; let init = Pure(Text("hi")); let update = fun m -> fun f -> Pure(f(m)); let view = fun m -> Pure(m); let expand = fun m -> m } in
HERE
^^livelit(^page(Div([], [Text("0"), Button([OnClick(HANDLER)], [Text("+")])])))
```

| Case | Click | Editor M | Box | Result below |
| --- | --- | --- | --- | --- |
| (a) `let x = "hello" in`, handler `fun h -> Text(x)` | 1 | `Text(x)` | `?` | `Text("hello")` |
| (a) | 2 | No button remains | `?` | `Text("hello")` |
| (b) `let greet = fun h -> Text("hello") in`, handler `greet` | 1 | `greet(Div([], [Text("0"), Button([OnClick(greet)], [Text("+")])]))` | `?` | `Text("hello")` |
| (b) | 2 | No button remains | `?` | `Text("hello")` |
| (c) counter | 1 | `Div([], [Text("1"), Button([OnClick(H)], [Text("+")])])` | 1 and + | `Div([], [Text("1"), Button([OnClick(<anon fun>)], [Text("+")])])` |
| (c) counter | 2 | `Div([], [Text("2"), Button([OnClick(H)], [Text("+")])])` | 2 and + | `Div([], [Text("2"), Button([OnClick(<anon fun>)], [Text("+")])])` |

H stands for the retained handler below. The result displays the function as `<anon fun>`. All three boxes began at 0 with a + button. Case (a) matches the reported harness behavior at `d7eabe3e0`. In (b) even the application remains unevaluated. The original button is still in its argument in the editor, but the outer application cannot draw.

```
fun h -> case h | Div(a, [Text(n), b]) => Div(a, [Text(string_of_int(int_of_string(n) + 1)), b])| _ => h end
```

For (d) I chose integer action 1, identity as the starting model and expansion by application to 1 so that the result independently tests the written function. Both displays began at 1.

```
let helper = fun n -> n + 10 in
let ^page = { type Model = Int -> Int; type Action = Int; type Expansion = Int; let init = Pure(fun n -> n); let update = fun m -> fun a -> Pure(fun n -> helper(n)); let view = fun m -> Pure(Button([OnClick(1)], [Text(string_of_int(m(1)))])); let expand = fun m -> m(1) } in
let helper = fun n -> n + 100 in
^^livelit(^page(fun n -> n))
```

| (d) Placement | Editor M after click 1 | Box and result | Editor M after click 2 | Box and result |
| --- | --- | --- | --- | --- |
| As shown | `fun n -> (fun n' -> n' + 10)(n)` | 11 and 11 | `fun n -> (fun n' -> n' + 10)(n)` | 11 and 11 |
| Omit the second helper | `fun n -> (fun n' -> n' + 10)(n)` | 11 and 11 | `fun n -> (fun n' -> n' + 10)(n)` | 11 and 11 |
| Only +10, immediately before Pure inside update | `fun n -> (fun n -> n + 10)(n)` | 11 and 11 | `fun n -> (fun n -> n + 10)(n)` | 11 and 11 |

No free helper reaches the editor in any of these runs. The shadow cannot capture it. The binding could change only if a reference survived substitution.

## Which lets run

* **Definition.** `language/dynamics/UserLivelitEval.re:69–145,171–202` follows the definition's free variables through statics, using each binding's own context. It wraps the definition in the needed lets, outermost first, and evaluates that closed term. A later shadow at the use has no say in this lookup.
* **Box.** `haz3lcore/projectors/implementations/LivelitProj.re:162–195,319–340` finds the elaborated model by its source ID inside the expansion. It passes that subtree alone to view and again to update with the action. `UserLivelitEval.re:215–223,238–253` builds member applications in `run`. Its `evaluate` (40–56) starts with `Builtins.env_init`. There is no corresponding closure over the use's lets. A missing variable is indeterminate (`language/dynamics/transition/Transition.re:714–736`), so a completed evaluation can contain an unresolved term. Lines 205–212 need only unwrap `Pure`.
* **Event and edit.** `haz3lcore/projectors/HazelDOM.re:302,166` dispatches the OnClick argument itself to inject. It does not apply it to the HTML there. In page, update does that application. On success `LivelitProj.re:323–328,282–295,81–99` replaces the model, lifts to syntax and sends SetSyntax. It makes no free-name check. On redraw a Text argument that cannot be read as a string fails the decoder (`HazelDOM.re:509–534,576–583`), giving the marked question mark.
* **Result.** `language/statics/Statics.re:2918–2944` and `language/statics/UserLivelit.re:125–130,170` elaborate the use to `^page.expand(model)` in the program. Ordinary evaluation there has the surrounding lets. It can give a concrete result for the same text the box cannot draw.

## What is already shared

The standalone HTML projector draws syntax (`haz3lcore/projectors/implementations/HTMLProj.re:6–14,61–81,96–100`). It calls `HazelDOM.msg_of` (141–162), which applies the message to that HTML under builtins and requires a value. Both paths already write captured values into terms. `language/dynamics/Evaluator.re:569–570,619–640` finishes limited evaluation with `Substitution.in_exp` and fresh IDs. `language/dynamics/Substitution.re:82–101` expands closures in their saved environments and leaves missing variables alone. It cannot supply a let that was never in the environment.

`HTMLProj.unbound_names` (HTMLProj.re:30–59,69–76) checks free spellings in the result minus those in the original HTML. Its separate `program_names` diagnostic explains failures. The guard allows a name already free in the input, even if unresolved. See `test/Test_HTMLProj.re:471–515` for a surviving helper and a refused new name. This check cannot tell two binders named helper apart.

There is no model splice case (e) on this head. `UserLivelitEval.re:24–29` explicitly excludes splices. The model is an ordinary expression checked against Model and passed to expand above. A variable there exercises ordinary scope.

## Matthew's trial, by inspection

Keep the editable model as syntax. To draw, evaluate a copy of the elaborated model with the needed lets from the **use**, using the same dependency walk as the definition. Give that value to the independently closed definition. A view that calls the outer helper on 1 should give 11 even when a model that calls the inner helper on 1 gives 101. Putting the whole definition under the use's lets would get the first call wrong. The view cache (`UserLivelitEval.re:235–249`) must see changes to those dependencies too. Editing just x leaves the model text unchanged.

For page this would let view produce a closed click action, so a captured x could give literal hello. Update also consumes the model. If it reads other parts of the old model, closing only the argument to view leaves those reads exposed. Keep the source for editing, and resolve model inputs to both calls where the model was written.

Now suppose a function returned by update still mentions the definition's helper. Printing it at a shadowing use would change 11 to 101. Evaluating that new source in the use's environment faithfully displays the wrong binding. With no shadow the same spelling can safely refer to the same outer binder. A helper local to update is out of scope at the destination even if another helper is visible there.

**Yes, share one write check** for both projectors. First reuse evaluator substitution. For every remaining free reference that will print, require its original binding to be the one visible at the insertion site, including builtins. Refuse the edit if that cannot be established. This is separate from supplying the right inputs to view and update. It needs origin information before substitution refreshes IDs. A pair of bare output and input terms is insufficient. Reuse statics' binder lookup as in `UserLivelitEval.re:111–145` and the scope walk in `language/term/Exp.re:983–1009,1088–1106`. Plain `free_vars` deduplicates spellings and omits `BuiltinFun` even though it can print as a name.

A useful regression property would compare the intended update value with re-evaluation of the actual written model in its destination, observing functions by application, and check a second draw after changing only a surrounding let. The existing `test/Test_UserLivelitProj.re:84–113` helper records sent syntax separately from the initial drawing. Neither an isolated send nor equality of printed names checks the next binding. This investigation adds no tests or quick-suite time.
