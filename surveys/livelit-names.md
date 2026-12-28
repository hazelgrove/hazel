# Names on a click in a user-defined HTML livelit

I checked #3456 at `65145058b1069bc21aff1b5ffdb346e4bde3002e` (both the pull head and `livelits-mvp-proj`). All line numbers below refer to that tree, relative to `src/` unless indicated.

## Which lets run

* **Definition.** `language/dynamics/UserLivelitEval.re:69–145,171–202` follows the definition's free variables through statics, using each binding's own context. It wraps the definition in the needed lets, outermost first, and evaluates that closed term. A later shadow at the use has no say in this lookup.
* **Box.** `haz3lcore/projectors/implementations/LivelitProj.re:162–195,319–340` finds the elaborated model by its source ID inside the expansion. It passes that subtree alone to view and again to update with the action. `UserLivelitEval.re:215–223,238–253` builds member applications in `run`. Its `evaluate` (40–56) starts with `Builtins.env_init`. There is no corresponding closure over the use's lets. A completed evaluation can contain an unresolved term. Lines 205–212 need only unwrap `Pure`.
* **Event and edit.** `haz3lcore/projectors/HazelDOM.re:302,166` dispatches the OnClick argument itself to inject. It does not apply it to the HTML there. In page, update does that application. On success `LivelitProj.re:323–328,282–295,81–99` replaces the model, lifts to syntax and sends SetSyntax. It makes no free-name check. On redraw a Text argument that cannot be read as a string fails the decoder (`HazelDOM.re:509–534`), giving the marked question mark.
* **Result.** `language/statics/Statics.re:2918–2944` and `language/statics/UserLivelit.re:125–130,170` elaborate the use to `^page.expand(model)` in the program. Ordinary evaluation there has the surrounding lets. It can give a concrete result for the same text the box cannot draw.

## What is already shared

The standalone HTML projector draws syntax (`haz3lcore/projectors/implementations/HTMLProj.re:6–14,61–81,96–100`). It calls `HazelDOM.msg_of` (141–162), which applies the message to that HTML under builtins and requires a value. Both paths already write captured values into terms. `language/dynamics/Evaluator.re:569–570,619–640` finishes limited evaluation with `Substitution.in_exp` and fresh IDs. `language/dynamics/Substitution.re:82–101` expands closures in their saved environments and leaves missing variables alone. It cannot supply a let that was never in the environment.

`HTMLProj.re:30–59,69–76` checks free spellings in the result minus those in the original HTML. Its separate program_names diagnostic explains failures. The guard allows a name already free in the input, even if unresolved. See `test/Test_HTMLProj.re:471–515` for a surviving helper and a refused new name. This check cannot tell two binders named helper apart.

There is no model splice case (e) on this head. `UserLivelitEval.re:24–29` explicitly excludes splices. The model is an ordinary expression checked against Model and passed to expand above. A variable there exercises ordinary scope.
