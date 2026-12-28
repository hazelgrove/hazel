# #3447 • What a livelit draws

## For the maintainer

1. **A view checked at Html(Int) sends an unusable action.** I tried `let a = OnClick("bad") in Button([a], []) : Html(Int)`. No marks. Clicking sent `"bad":Int`, a failed cast. With `let a = OnKeyDown(fun e -> e.key) in Button([a], []) : Html(Int)`, pressing A sent `"a":Int`. The handler failure exception is too wide in the tests and the implementation misses this failure entirely. Fix both paths before relying on this boundary.
2. **A different type's constructor is mistaken for an event.** I tried `type Foo = + OnClick(String) in let x : Foo = OnClick("x") in let y : ? = x in Button([y], []) : Html(Int)`. No marks. Clicking sent the plain string `"x"`. Discarding the cast and recognizing the name alone is unjustified. A failed conversion must not grant an unrelated value the behaviour of a builtin.
3. **The main laws lose the action type.** 166 of 300 generated trees had marks at Html(Int), including 126 mixing result families. `Img([OnMouseUp(fun x -> x), OnBlur(1)])` came out of the generator. The tests passed even after I let Node accept a child with any action, or let OnChange return any type. Require the same action from the whole tree and check the message after dispatch.
4. **A selection can change on an identical redraw.** I mounted `Node("select", [Value("b")], [Option([], "a"), Option([], "b")])` with virtual-dom in jsdom. It showed a, then b. The named Select showed b twice. A missing match silently showed the first choice. A nested SVG script also changed which option HazelDOM selected. The tests inspect the tree before insertion. Check the live control after each update.
5. **Three other mistakes passed all three seeds and the quick suite.** I replaced Ctrl by Alt, stripped a handler's environment and kept custom children of foreignObject in SVG. Try one modifier at a time, a handler that reads an enclosing binding, and `Node("div", [], [])` as the child. The old named Div resets its children to HTML on its own.
6. **“Every value” is false as written.** I tried `Node("math", [], []) : Html(())`. No marks, then an error saying Html was expected. Conversely `Div([Class("hazel-dom-error")], [])` is a real div with the class the law treats as evidence of failure. Checking for any trace of any attribute is too weak. Give each rejected name, omitted flag and invalid part a specific outcome and still check the rest of the drawing.

## What has to hold

I read the complete changes to all 16 source files, including the new renderer and interface in full, the changed tests, the stack description and the view contract at `424a6081a5dd` over `1914ec3d7c52`. The posted description predates the checked branch.

**Promise.** A view is a Hazel value whose elements draw as specified and whose handlers send actions of the one type its update consumes, so an interaction writes the corresponding new model back into the program.

In [Filling Typed Holes with Live GUIs, §§3.2.2–3.2.4](https://hazel.org/papers/livelits-pldi2021.pdf#page=7), the view returns `Html(Action)` and update consumes that same Action. Compare slider and emotion. Both actions carry an integer, yet emotion expands to a string. Confusing the action with either the model or the expansion would break this contract. The paper's expansion results do not prove a browser implementation correct. Splices and commands are outside this cut.

Read in `BuiltinsADT.re:245–389,999–1075`, `Html` binds a recursive type function and `Attr` a type function. The same m reaches ordinary parents, custom nodes, leaves and labeled elements. Seven attributes take m directly, eleven take functions ending in m. Key and mouse products have no such parameter. The old spelling `HTML` and the mixed-handler “ok” in the description are unsuitable examples. `Html(())` fixes m even for a page without handlers.

Read in `Livelit.re:7–66`, `LivelitCtx.re:17–85` and `LivelitProj.re:197–244`, the built-in path constructs untyped terms, uses unknown list types and gives SetModel an arrow ending in unknown. The OCaml view variant carries an expression. The callback checks neither m nor the declared action type. An undecodable action reaches `Option.value_exn`. This is a trusted boundary. A proof by checking an annotated Hazel program alone misses it.

I would require these observations together.

* At each constructor boundary accept a concrete action and refuse a different one, including under aliases, module shadowing, children and let bindings. Inspect the actual mismatch. Then parse, elaborate, evaluate and fire the same accepted program. Compare the complete ordered list of messages with the result of applying the Hazel function to an independently supplied payload.
* Check each observable tag, namespace URI, text, attribute, property and child in order. A bad part must give its specified local diagnostic and leave its siblings and their handlers alone. After mounting and changing a control, the next draw must show the new model even if update declined the input.
* Follow the actual projector callback to exactly one edit. Reparse that whole program and compare its expansion, then undo it in the editor. Check bubbling and default prevention separately. A failed event contributes zero edits and leaves other handlers live.
* Preserve dev's wrapper semantics and JSON data. Read a known external spelling as well as round-tripping the two converters. One encoder and its own inverse can agree on a private spelling.

## What the tests ask

I counted the following fixed cases by reading the tables in `test/Test_HazelDOM.re`. They run in both modes. There are no assumptions or skipped comparisons in these tables.

| Lines | Cases | Actual comparison |
|---|---:|---|
| 10–47 | 2 | Sorted lists of 41 and 48 names. A wrong payload, tag or common deletion on both sides survives. Both readers discard BadEntry. Neither sum has one. |
| 50–106 | 16 | 8 clean, 8 with any mark. Just 9 element and 9 attribute names occur, including only 4 event constructors. |
| 109–129 | 3 | Case results against explicit literals. No handler applied. |
| 131–365 | 44 | Fixed shapes covering all 41 tags and 30 non-event attributes. The abbreviated string loses namespaces, hooks and handlers. |
| 367–469 | 11 + 5 | Eleven walks call the renderer's two decisions directly. Five inspect the raw tree, lowercase the tag and treat any string namespace as SVG. |
| 471–530 | 7 + 3 | Three precise results and four failures collapsed to None. Two successes and one failure check only whether a result exists. |
| 550–796 | 16 + 3 + 1 | Sixteen event rows, editable input, paired input/change, bad input and absent currentTarget. Expected event lists are compared in order. |
| 798–914 | 4 + 5 | Four hook calls, three prevent-default checks, two no-message programs in one row and one exact error. |
| 916–1096 | 7 | Bad model, JS input, slider shape, face counts, two mouth endpoints, slider update and click. The last two observe bubbling. |
| 1098–1234 | 6 + 6 | Five wrappers plus nesting, and six fake key events. |

The name tests and shape tests overlap on constructor membership. The namespace walk and actual namespace observations overlap on SVG paths. The plain click row and the bubbling row both check dispatch, only the latter checks propagation. The two hole-result tests overlap, only one distinguishes the reason. The fixed newline object repeats the random round trip with extra backslashes. Keep independent answers where they differ.

I also read the 10 direct JSON conversions and one added fixed round trip, and the two new projector rows. The old negative-model row already fires both controls through SetSyntax. It keeps only the last edit. The new Compute row counts edits. The fake box and projector keyboard rows do not type Z or perform undo. The unchanged `Test_CtxIndex.re:589–599` uses `module Attr` but ends with `Some(concat)`. It compares lookup to a scan in the same contexts. It never asks whether a view still accepts just the right actions. The general program generator (`test/Programs.re:25–49,370`) has a recursive family of its own, with no Html event semantics.

## Full counts before planting

I ran `QCHECK_SEED=42 bash test/run_node.sh test 'HazelDOM|HazelJson.JsonADT|LivelitProj|Ctx.Index'` after @check and the test build. All 210 rows ran and passed, with 143 DOM, 39 JSON, 19 projector and 9 index rows. No whole full suite. QuickAndSlow registers two rows per law. Repeated inputs count as separate comparisons. I read the predicates for early exits and checked the slow counts in the run.

| Predicate | Quick row | Additional full row tried / compared | Discarded |
|---|---:|---:|---:|
| No element selected by `.hazel-dom-error` | 100 | 300 / 300 | 0% |
| At least one thing left on a span | 100 | 300 / 300 | 0% |
| Two newline/escape keys and crossed string values survive JSON conversion | 100 | 300 / 300 | 0% |
| Context lookups equal scans after each operation, unchanged on dev | 100 | 1,000 / 1,000 | 0% |

There is no assume, counterexample whitelist or pass on a failed precondition in those four laws. JSON conversion errors fail. The index generator starts from empty or builtins with weights 9 and 1, then performs 1–8 operations. An empty start cannot exercise builtin aliases. The three new laws together type-check **zero** generated programs, dispatch **zero** events, mount **zero** controls, select **zero** editor ranges and try **zero** modules, probes, unfinished edits, Delete, Backspace or undo sequences. Inputs are values and prefixes, with no action order at all. Editing tests belong at the projector boundary.

Read at `Test_HazelDOM.re:1255–1389`, lists draw 0–3 entries at three levels then stop, standalone attribute lists within payloads draw 1–3, integers 0–9, booleans only true, strings only a, b1 and svg. All action variables become 1. Every arrow becomes identity. Type application discards its argument. The generator follows the production sum, so if the declared type itself is wrong it can manufacture precisely that mistake. The JSON prefix has length 0–16 from four characters, always the same two-entry object. No parser, file or text projector participates.

## What actually came out

I instrumented the same predicates temporarily, with all mutations off, seed 42. I printed the generated terms with `QCheck_Util.show_core_exp`, appended the relevant `(Int)` ascription, reparsed with `AtOnce` and counted programs with any mark using `statics_unchecked` and `errors`. I counted constructor occurrences in the printed programs. I counted handler result families from their literal bodies and payloads, separating Int, String, KeyEvent, MouseEvent and the coordinate pair. These observations did not change what passed.

| Draw | Quick 100 | Slow 300 |
|---|---:|---:|
| HTML with marks at Html(Int) | 47 | 166 (55.3%) |
| Trees with two or more different action families | 36 | 126 |
| Trees with any handler / multiple handlers | 61 / 39 | 197 / 138 |
| Trees with one element / no attributes | 43 / 14 | 117 / 43 |
| Elements / attributes / event occurrences | 457 / 452 / 148 | 1,623 / 1,520 / 542 |
| Largest tree / distinct root constructors | 20 / 39 | 26 / 41 |
| Standalone Attr with marks at Attr(Int) | 20 | 60 (20%) |
| Standalone event attributes / distinct attribute constructors | 30 / 41 | 104 / 48 |

Every marked program contained an identity handler and vice versa. A shortest one was `Button([OnChange(fun x -> x)], [])`. A mixed draw was `Img([OnMouseUp(fun x -> x), OnBlur(1)])`. Some marked trees would work at a different m. A mixture cannot have a single precise action type. Only 134 trees and 240 attributes of the 300 each were clean at the chosen Int. Even the 134 include 103 trees without handlers.

There were 278 distinct printed trees and 99 distinct printed standalone attributes in the slow draws. Style and Disabled each occurred once standalone. 31 trees repeated an event constructor somewhere. Five contained both Select and Option. Of 40 Select nodes, one had Value and it had no matching option. The 46 custom tags were b1 (18), a (16), svg (12). No custom foreignObject, custom form, file input or custom option. The slow JSON row used 263 distinct prefixes, including 15 draws of the empty prefix, 230 containing backslash and 228 containing newline.

I also tried 24 small programs with statics, evaluation and drawing. Both a module and a type named Attr left the two inline Button checks intact (clean at 1, marked at "bad"). A user sum `type Foo = + Text(String) in Text("else") : Foo` drew the text when passed directly to render. `constructor_of` reads a spelling and shape, never declaration identity. This questions “anything else draws as a marked hole”. Decide whether render requires a proven Html input. For arbitrary terms, check their type at entry or preserve the owner. No such check follows from the two table comparisons.

## Experiment fixed before the first run

Seed 42 first, then 137 and 3447 only for survivors. I chose ten switches, including removals of earlier repairs, before running anything. They erase the Node child parameter, erase the OnChange result parameter, discard a handler closure, read Alt for Ctrl, drop the emotion update, forget file protection via Create, select duplicate matches, include script text, ignore foreignObject when descending and omit JSON key decoding. I pushed the initial reading and counts as `865741d599` before planting.

## Can the laws have no exceptions?

Yes. Quantify over all outcomes. Define what a malformed node, bad name, omitted flag, indeterminate action and exhausted budget must do, and compare the remainder of the same drawing or edit as usual. Keep the input. Give each failed case a reason. Test a positive neighbour so that a missing listener, an empty tree or a broken parser cannot satisfy a negative test.

### Where the judge gives things away

I read these conditions in the tested revision. Counts below are affected rows or branches in the run above. **None** was an explicit QCheck discard. “Too wide” concerns the test even where the behaviour is right.

| Condition or test | How many | Verdict and repair |
|---|---|---|
| `List.is_empty(errors(...)) == false` | 8 of 16 typing rows | Too wide. Any mark anywhere, including an unbound type, earns credit. Require the intended mismatch or missing argument and a clean paired program. |
| `TypParamAp(head, _)`, `"m" => ...1`, `Arrow(_) => ... x` | All 300 HTML and 300 attribute slow cases lack a type check | Unjustified. Identity returns the payload, so a tree intended for Int can contain a string action. Generate handlers returning the chosen m and have statics check the tree. |
| `Atom(Bool) => ...true` | Zero false flags drawn in either law | Too wide. Presence for true, absence for false is right for Disabled, ReadOnly, Required, AutoFocus and BoolAttr. Checked and Selected must set false as a property too. Test both on the same initially opposite control. Fixed rows try both truth values. |
| `~shortest=1` because `Classes([])` can draw nothing | Zero empty lists in standalone attribute payloads | Too wide. Also loses empty Style. Compare the specified empty result with an unchanged sibling. |
| `List.is_empty(H.select(...))` | All 300 HTML slow cases | Unjustified as a general drawing test. Dropping children, actions or attributes can remove evidence. Check tag, child count, text, namespace and properties at their paths. Do not use a user class alone as a diagnostic. |
| `leaves_a_trace` | All 300 attribute slow cases | Unjustified as evidence that the right attribute was read. Any hook, handler, class or even a marked span can pass. Compare with the bare host and the expected field, then fire handlers. |
| `Result.ok` | 4 of 7 direct applications expect None | Too wide. A loop, invalid integer, division by zero and hole can all raise the same exception or time out. Check the budget result separately and the precise failure kind on each finite program. |
| `Result.is_ok` | 3 of 3 function rows | Too wide. Two arbitrary values pass the positives. Any error passes the tuple failure. Apply the returned function, inspect the other tuple field and check the failure reason. |
| `ignore_function_types`, `ignore_list_types`, ignored parens, function names, explicit unlabelling and unknown provenance | Read in `Test_Evaluator_Prelude.re:7–25`. No successful event comparison asks for a function or list message's type. | Tolerable for evaluating literal answers. Insufficient for checking m. Independently type the source and test functions by application. Constructor types and dynamic errors are compared by default. |
| `(sent, _)` with propagation ignored in event rows | All 16 one-handler rows, also the three text rows and offsets | Too wide for the bubbling claim. The two separate positives only guard slider input and click. Assert both effects on the same event, including failure and submit. |
| `matches` returns a supplied answer for a hard-coded selector | 6 isolated and 1 projector row | Justified for testing routing alone. Wrong as a test of undo. No real field is queried. Mount the box, drag, press the shortcut and compare the whole source before and after undo. |
| `BadEntry(_) => None` | Zero entries in either declared sum | Too wide for future changes. Fail on a bad declaration where the type is enumerated, even when the two filtered name lists coincide. |

### What the implementation declines to draw or send

Read in `HazelDOM.re`. I counted fixed examples separately from random draws. No whole example is excused by any of these production cases.

* **Missing, wrong or indeterminate element** (lines 17–60, 567–594, 804–818). Five whole non-elements or missing arguments and one SVG child hole in the shape table. A local visible mark is right. A broken child list can replace the parent. Test a list with good neighbours and a bad item rather than forgiving the whole tree.
* **Rejected tag spelling** (368–389, 770–775). Three HTML names and two colon tags under SVG. Preventing a DOM exception is justified. Applying the same ASCII and colon restriction in every namespace is too wide for a claim about all DOM names. Specify the subset explicitly or validate per namespace. The marker should name the bad tag.
* **`math`** (773–775). One shape row. Tolerable as an explicit unsupported namespace. A well-typed page with valid markup gets a misleading type diagnostic. Declare this outcome in the law and show the limitation in the diagnostic.
* **Named HTML under SVG** (544–564, 717–728). I tried `Node("svg", [], [Anchor([], [])]) : Html(())`. No marks, then `svg:SVG(a:HTML)`. I read that custom `Node("a", [], [])` inherits SVG there. None of the five original raw-tree rows compares those spellings. Named parents always make HTML. This is tolerable if only custom nodes inherit the parent namespace. Say so explicitly or use the parent rule for both. The code also explicitly leaves custom children of SVG desc and title in SVG, unlike the parser. I did not mount these cases.
* **Bad attribute or indeterminate part** (404–444). Four bad names together and one `Class(?)` in two rows. Keeping siblings is right. A console-only omission leaves the author guessing and cannot distinguish an invalid name from a missing reader. Preserve the drawing and report the exact part on the host. Check each omission singly as well.
* **File input with Value** (619–631, 694–701). Two rows, named Type and custom Create. Suppressing a nonempty assignment is justified. Testing whether *any* declaration ever said file instead of resolving the final type is too wide. Resolve duplicate attributes once and use that same result when drawing. Empty string is a separate clearing decision.
* **Controlled Select** (633–679, 730–755, 779–795). Nine fixed matching rows. Replacing the parent's Value by child selection is tolerable only if the mounted result agrees. The option label reader collapses ASCII spaces, skips HTML script text and gives precedence to Value. Use the actual options after insertion as the judge, including missing and duplicate values, and update options and model together.
* **Failed action, hole, runaway or exception** (63–118). One nonterminating program, three failed finite calls in dispatch_table, one bad tuple, one exact hole diagnostic, one unsuccessful text input and two failed direct clicks. Intentional overlap. Dropping a non-value and bounding work are justified. Treating every internal exception identically is too wide. Distinguish unexpected failures, test a finite call just within budget and check the adjacent handler still fires. The exact 100,000 boundary is untested.
* **Browser-owned text and submit** (188–246, 323–330, 446–458, 825–854). One direct editable hook input, one paired control test, three prevent-default rows. Keeping text undo local and suppressing built-in submission are justified. Hook installation, update, removal, repeated listeners and a submit with both effects are unmeasured. Test a redraw with a different handler, then remove it. The hook keeps a mutable ref, replaced on update, and removes its listener on destruction. The selection predicate is fresh per Select and each custom option gets its own label buffer.
* **Invalid model and JS view** (`LivelitCtx.re:76–85`). One invalid slider, JS input and Compute. A visible error and the separate JS route are justified for this cut. No test of losing a subsequent valid update after an invalid model.

## Focused mutation results

I compiled all ten choices once with one environment switch. Each process enabled one mistake. I used Alcotest `--bail` (the installed first-failure option), two processes at a time. Row numbers below are zero-based. I ran the survivors again at seeds 137 and 3447. No new failure in either run.

| Switch and change | Seed 42 first failure or survivor | Rows started |
|---|---|---:|
| 1. Node takes children at Html(?) | survived HazelDOM, BuiltinsADT, Ctx.Index | 162 |
| 2. OnChange returns ? | survived same groups | 162 |
| 3. Strip the handler's outer wrappers before applying it | survived HazelDOM | 143 |
| 4. Read ctrl from altKey | survived HazelDOM | 143 |
| 5. Keep the old emotion model after input | LivelitProj 18, negative model sent unchanged | 19 |
| 6. Stop recognizing file type via Create | HazelDOM 42, custom file input kept value x | 43 |
| 7. Select every match | HazelDOM 43, third option also true | 44 |
| 8. Include script text in the option label | HazelDOM 50, ab no longer selected | 51 |
| 9. Descend with the current namespace, bypassing foreignObject | survived HazelDOM | 143 |
| 10. Do not decode JSON keys | HazelJson.JsonADT 0, newline law | 1 |

I treated the ten-mistake ceiling as including repair reversals. 1 and 2 locally remove F44, 5 breaks the new callback, 6–8 undo file, first-match and script repairs and 9–10 undo namespace handoff and key unescaping. I did not revert every historical commit. No independent switch for wrapper splitting, negative Float, checkbox soft setting, SetModel typing, key routing, bubbling, form prevention, editable hooks, invalid name checks, SVG marker placement, tag tables, grouped options, whitespace or boolean option values, or step limits. The fixed checks above are evidence by reading and baseline execution, not measured sensitivity for those changes.

Each of 1, 2, 3, 4 and 9 also passed all 10,043 quick rows in its own process at seed 42. I ran the original tests with counting disabled for every mutation. I tried the stricter observations at seed 42 against the same switches.

| Survived | Smallest change I tried that detected it | Why missed |
|---|---|---|
| 1 | Put a Button sending 7 inside Node. Change only Html(Int) to Html(String). | Neither the type of a Node's child nor a negative case for that edge was checked. |
| 2 | Use `Input([OnChange(fun s -> 7)])` with the same pair of annotations. | OnInput and OnChange are separate declarations. Only one was checked negatively. |
| 3 | Apply a closure binding answer to 42, whose argument is 7. | The wrapper tests strip an empty environment from a literal. Evaluation normally substitutes captures at `Evaluator.re:584`. This is a direct test of the msg_of interface. |
| 4 | Fire a key event with Ctrl alone. The new test tries each modifier alone and observes all four fields. | The one fixture had Ctrl equal to Alt and Shift equal to Meta. |
| 9 | Put a custom div immediately under foreignObject in the drawn namespace table. | The raw-tree example used named Div, while the path table called the right helper even when rendering bypassed it. |

All five new observations failed on the respective switch and passed without it. I then strengthened the two negative checks to compare the exact expected and actual types, gave the keyboard case an explicit type and checked its marks. I did not replant after these refinements. Switching only the generator back to identity failed both new typing laws in both their quick and slow rows. With result-directed generation, all 152 HazelDOM rows passed, including 300/300 slow comparisons on each of the two rendering and two typing laws.

## Why an invalid action gets out

I fired synthetic events on the evaluated programs in the first two findings using the real renderer and a recording host. This is the renderer API. The current slider and emotion do not let a user supply an arbitrary handler. I did not demonstrate a crash in either built-in. An exploratory attempt to fire at the outer div instead of its nested button raised “No handler found”. I counted no dispatch observation for that probe.

* Inline `Button([OnClick("bad")], []) : Html(Int)` has one mark, expected Int, got String. Giving the attribute or the entire button an unannotated let binding removes the mark. Writing `Attr(String)` or `Html(String)` on that binding restores it. A named button with 5 at `Html(Msg)`, where `type Msg = + Inc + Dec`, sent `5:(Inc + Dec)`. Valid Inc and Add(5) actions arrived intact. One click with two handlers gave [7, 8], and [8] with a hole instead of 7.
* I read the reason in `ConstructorStaticsHelpers.re:320–365` and `Statics.re:2162–2218`. Without an expected result the constructor gets an unknown type argument. This is a deliberate feature of gradual typing. A later use at a precise type can need a dynamic check. The design question is whether an unannotated view should infer more. Dropping failed actions is required either way.
* `Transition.re:1559–1593` returns Constructor for a cast with no step, and `ValueChecker.re:31–42` keeps the operand's classification for that case. The comment in `HazelDOM.re:66–71` assumes failed casts are excluded. Both msg_of and on_msg rely on that assumption. `test/evaluator/Test_TypeSafety.re:159–196` already calls out the distinction and checks for stuck casts inside data, leaving function bodies alone. Its general law excludes unknowns in elaboration. Reuse the dynamics' notion of callable casts and value parts (`Ascriptions.re:210–245`) for a shared check of usable results, including nested failures. Keep the two dispatch paths in step. Do not reject every function with a cast.
* The user-defined OnClick is a second route. A failed conversion **around the attribute** is stripped at `Exp.re:129–131,178` before `HazelDOM.constructor_of` matches just the name. Checking only the message would accept the string as a value. Reject a failed cast before reading the constructor or unboxing its parts. Keep legitimate transparent wrappers and preserve the marks on bad data. Check the host's action decoder before update. The tests should compare the good sibling as well.

## Mounted selection

I serialized the raw trees from the checked renderer, restored their value/selected SoftSetHook objects and reconstructed VNodes with the installed virtual-dom library. I used its own createElement and then diff/patch of a fresh copy in jsdom 26.1.0. Chromium could not initialize its nested sandbox. These measurements are a DOM simulation, without browser layout, live editing or undo. In the same harness the range with Value 500 before Max 999 showed 500 both times. The exact keyboard selector matched text, number and date, and missed range, file, submit, checkbox, color and button in jsdom only.

| Program, with `a` and `b` denoting `Option([], "a")` and `Option([], "b")` | First / identical redraw | Verdict |
|---|---|---|
| `Node("select", [Value("b")], [a, b])` | a / b | Wrong. `Select([Value("b")], [a, b])` gave b / b. A custom select goes through html_element with a value property applied before inserting the children. |
| `Select([Value("z")], [a, b])` | a / a | Wrong for controlled Value. Both options say selected=false but insertion can choose the first. Specify the no-match result, e.g. selectedIndex −1 as after assigning an absent value. |
| `Select([Value("ab")], [Option([], "x"), Node("option", [], [Text("a"), Node("svg", [], [Node("script", [], [Text("0")])]), Text("b")])])` | x / x | Wrong. The live option values were x and ab. Only the HTML branch clears the text buffer for script. The [HTML option text algorithm](https://html.spec.whatwg.org/multipage/form-elements.html#get-html-aware-text-content) skips SVG script too. |
| `Select([Value("b")], [Option([Value("a"), Value("b")], "A")])` | b / b | The serialized property was b but selected=false. The single-option fallback masked disagreement. `value_in` takes the first value while the virtual DOM keeps the last. Define one duplicate rule. |

I also assigned the requested value to a clone of each mounted select after insertion. The absent z gave the empty string and index −1. The SVG case gave ab and index 1. Both b controls gave b at index 1 and the one-option duplicate gave b at index 0. Forcing index 0 on the originals and patching again without changing the model reproduced the redraw column. This isolates the difference between the selected flags in the tree and the value a user would read.

Read `HazelDOM.re:606–679,730–798` and virtual-dom's installed `virtualdom.compiled.pretty.js:487–518`. Prefer one post-children synchronization for both spellings, using the actual option values in tree order, after mount and patch. The [select algorithms](https://html.spec.whatwg.org/multipage/form-elements.html#the-select-element) make insertion and setting value distinct operations. That would remove the duplicate interpretation of labels, whitespace, scripts and custom value attributes. Include the model rejecting an edit and a changed option list with unchanged Value.

## Comparison with dev

I built a temporary copy of `1914ec3d7c52` and ran 14 small statics/evaluation probes. Dev has no HazelDOM. It reported three marks for each let-bound click and key example (free event constructor, free Button and unknown Html), two for the foreign OnClick example, five for custom select and the missing match, ten for the nested SVG example and six for the duplicate Value example. Node math had two. The user's Text sum alone had zero. I checked the gradual behaviour independently. Dev gave one mismatch to `Some("bad") : Option(Int)` and none to `let a = Some("bad") in a : Option(Int)`. It reported no marks for `let s : ? = "bad" in s : Int` and ValueChecker returned true. This PR adds a consumer that takes “finished” for “safe to pass to update”. I trashed the dev copy.

## Tests for the repair

The branch changes only this report and `test/Test_HazelDOM.re`. I reversed the temporary counters and all ten switches before the final checks. These commits separate the checks that already pass from the cases that need a repair.

* `88bb756acb` adds the five observations above and checks the type of generated actions. In the final numbering the new namespace example is in the raw-tree table and 142–145 check Node, OnChange, capture and modifiers. The four laws occupy 150–157 including their slow rows.
* `c731ba5914` adds 146–149. The control sent [1, 7]. The other three sent [`"bad":Int`, 7], [`"a":Int`, 7] and [`"x"`, 7]. Each should send only [7]. All four sources were free of marks and all four events bubbled. Rejecting all events or dropping the surrounding node would fail too.
* `968278a92a` adds 51 and 52. They demand the same selected flags that named Select uses for an equivalent choice today. They reproduce the custom select and SVG disagreements before insertion. A repair that assigns value after insertion should replace these shape assertions with mounted observations. They cannot check an absent match, which already has the expected flags.

To reproduce the five failures and the positive control after building the test program, run `QCHECK_SEED=42 bash test/run_node.sh test HazelDOM 51-52,146-149`. The row numbers here refer to the unsharded suite.

### Reuse and limits

I extended the existing type-directed `gen_value` in the original `Test_HazelDOM.re:1261`. It already draws the variants and their fields. The general generator in `Programs.re:25–49,370` has no typed handler slots. An arrow now draws its result using the existing recursion. All m still stand for Int. The ordinary rendering checks and the new typing checks draw separately. The latter add an ascription to the generated syntax and use `Test_Statics_Prelude.re:379,406` to count marks. They do not check a printed round trip, unresolved probes, inferred principal types, arbitrary action types or what the handler sends. The direct paired tests use `equal_mark` at line 52 and compare the full list of marks, including the type mismatch, without comparing positions.

The one longer helper, `modifier_bits` at line 1301, reuses `fire`, `event_fields` and the event trigger from the original lines 552, 585 and 645. The old event table supplies one fixed pattern to every case. This test changes one field at a time, observes all four result positions and checks bubbling for each event. The sibling tests use the same recording host. I extended the existing drawing and namespace tables. No new traversal of a view, event decoder or selection algorithm went into the tests.

### Final runs

I ran formatting, `dune build @check`, `make ci-check`, the test build and `make ci-test-perf`. All exited successfully. I ran the four laws at seeds 42, 137 and 3447. At each seed each drawing law compared 100 quick and 300 slow draws, and each typing law 6 quick and 300 slow, with zero discards. Seed 42 was on the passing test commit before adding the five failures and their control. The other two runs used the final test file.

The final quick suite at seed 42 ran 10,056 cases in two shards. 10,051 passed. Only 51, 52, 147, 148 and 149 failed, deliberately left red on this survey branch. The 13 added quick rows used 0.326 processor seconds in total, at most 0.127 for one row, from `SuiteRunner.re:15–43`. This excludes four renamed rows. I used at most four cores and 6 GB. I did not run the whole full suite, try real browser interactions or change production code on either branch.
