# Keyboard observations for the follow-up issue
Run `python3 compare.py show` here for the archived TSV. ¦ is the focus and § the anchor. Hazel shows holes with ? and ~.
`D=$(mktemp -d) && export D && python3 compare.py extract "$D"` unpacks the inputs and stored outputs. Reruns below overwrite those outputs.
`clang -fobjc-arc -framework Cocoa field.m -o "$D/field" && "$D/field" "$D/native.json" direct > "$D/field.json"` replays 4,238 key sequences on macOS (recorded on 27.2.1).
`node textarea.mjs "$CHROME" "$D/cases.json" > "$D/textarea.json"` needs a headless Chromium executable. We used 159.0.8154.6 on Mac. The last 101 cases omit AppKit.
For Hazel, use disposable checkouts of 1914ec3d7c (dev) and 2dfd808ba5 (branch). Copy `Test_KeyboardProbe.re.in` here to `test/Test_KeyboardProbe.re` in each.
In each checkout, insert `Test_KeyboardProbe.tests,` after `Test_Undo.tests,` in `test/haz3ltest.re`, then set `rev=dev` or `rev=branch` and run from its root.
`PROBE_INPUT="$D/probe.json" PROBE_OUTPUT="$D/$rev.json" ./run_tests test KeyboardProbe -q` records actions, initial text and result. Typing and pasting use editor actions directly.
Back here, `python3 compare.py join "$D" | gzip -n > "$D/results.json.gz"` creates the combined archive. The selectors and Chromium commands are recorded with the results.

A yank must follow a successful Ctrl+K in the same case. The archive retains the cut-and-yank sequence and omits 49 isolated yanks that depended on earlier rows.
A null Hazel result means the sequence needs page-level undo or redo. The editor probe cannot replay those keys. The Text Field and Undo suites exercise page history.
