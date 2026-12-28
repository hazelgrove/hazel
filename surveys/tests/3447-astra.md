# #3447 • What a livelit draws

## For the maintainer

1. **The action type disappears from the two random laws.** In `Div([OnClick(1), OnInput(fun s -> s)], [])` the click sends an integer and input sends a string. Both handlers are exactly what the generator builds. It asks only whether a CSS selector finds a mark. Give the whole tree one action type, have Hazel check it, then change just the action type and require the mismatch where the action is made. Check the message on firing too.
2. **What the option says and what the browser shows are different questions.** Compare `Select([Value("b")], [Option([], "a"), Option([], "b")])` with the same view using `Node("select", ...)`. Only the first path tells the options which one to pick. The tests never mount either tree. The redraw helper calls a hook itself on an object containing one boolean. It cannot establish what happens when the browser inserts the options.
3. **“Every value” is false as written.** `Node("math", [], []) : Html(())` deliberately draws the error marker. Conversely `Div([Class("hazel-dom-error")], [])` is a real div that the law can mistake for a hole. `Create("", "x")` draws nothing. Give every input an expected outcome, including the precise mark or omission. A raw tag or attribute name is still just a String.
4. **The event table can lose a modifier or a captured variable without changing any expected output.** Ctrl and Alt are both down, Shift and Meta both up. No table row needs a binding from outside the function. Compare independently varied fields and apply the returned function to a second argument.

## What has to hold

I read all 16 changed source files' changes, including the new renderer and interface in full, the changed tests, the stack description and the view contract at `424a6081a5dd` over `1914ec3d7c52`. The posted description predates the checked branch.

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

The name tests and shape tests overlap on constructor membership. The selector walk and actual namespace observations overlap on SVG paths. The plain click row and the bubbling row both check dispatch, only the latter checks propagation. The two hole-result tests overlap, only one distinguishes the reason. The fixed newline object repeats the random round trip with extra backslashes. Keep independent answers where they differ.

I also read the 10 direct JSON conversions and one added fixed round trip, and the two new projector rows. The old negative-model row already fires both controls through SetSyntax. It keeps only the last edit. The new Compute row counts edits. The fake box and projector keyboard rows do not type Z or perform undo. The unchanged `Test_CtxIndex.re:589–599` uses `module Attr` but ends with `Some(concat)`. It compares lookup to a scan in the same contexts. It never asks whether a view still accepts just the right actions. The general program generator (`test/Programs.re:25–49,370`) has a recursive family of its own, with no Html event semantics.

## Full counts before planting

I ran `QCHECK_SEED=42 bash test/run_node.sh test 'HazelDOM|HazelJson.JsonADT|LivelitProj|Ctx.Index'` after @check and the test build. All 210 rows ran and passed, with 143 DOM, 39 JSON, 19 projector and 9 index rows. No whole full suite. QuickAndSlow registers two rows per law. These are comparisons, not necessarily distinct inputs. I read the predicates for early exits and checked the slow counts in the run.

| Predicate | Quick row | Additional full row tried / compared | Discarded |
|---|---:|---:|---:|
| No element selected by `.hazel-dom-error` | 100 | 300 / 300 | 0% |
| At least one thing left on a span | 100 | 300 / 300 | 0% |
| Two newline/escape keys and crossed string values survive JSON conversion | 100 | 300 / 300 | 0% |
| Context lookups equal scans after each operation, unchanged on dev | 100 | 1,000 / 1,000 | 0% |

There is no assume, counterexample whitelist or pass on a failed precondition in those four laws. JSON conversion errors fail. The index generator starts from empty or builtins with weights 9 and 1, then performs 1–8 operations. An empty start cannot exercise builtin aliases. The three new laws together type-check **zero** generated programs, dispatch **zero** events, mount **zero** controls, select **zero** editor ranges and try **zero** modules, probes, unfinished edits, Delete, Backspace or undo sequences. Inputs are values and prefixes, with no action order at all. Editing tests belong at the projector boundary.

Read at `Test_HazelDOM.re:1255–1389`, lists draw 0–3 entries at three levels then stop, standalone attribute lists within payloads draw 1–3, integers 0–9, booleans only true, strings only a, b1 and svg. All action variables become 1. Every arrow becomes identity. Type application discards its argument. The generator follows the production sum, so if the declared type itself is wrong it can manufacture precisely that mistake. The JSON prefix has length 0–16 from four characters, always the same two-entry object. No parser, file or text projector participates.

## Experiment fixed before the first run

Seed 42 first, then 137 and 3447 only for survivors. I chose ten switches, including removals of earlier repairs, before running anything. They erase the Node child parameter, erase the OnChange result parameter, discard a handler closure, read Alt for Ctrl, drop the emotion update, forget file protection via Create, select duplicate matches, include script text, ignore foreignObject when descending and omit JSON key decoding. This first reading precedes all planting.
