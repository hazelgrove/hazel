# One checker, three repair policies

This is an experimental overlay for the pinned js_of_ocaml bundle. The ordinary browser editor captures prepared settings, probe IDs and terms for each visible action. It then replays identical inputs through the DefStatics entry point in the page. No engine times term preparation, worker requests or drawing. Earlier graph schedules and input shortcuts are disabled. The visible editor default is unchanged.

From this overlay's parent directory, use the parent README to extract the pinned experiments-037 archive. Before running any other experiments, use

```sh
cp -r first shared37 replay37 experiments-037/
cd experiments-037
python3 reproduce.py verify
python3 reproduce.py setup
bash replay37/sweep.sh
bash replay37/mutation.sh
python3 replay37/collect.py
```

Fresh directories are required. Use the report's measurement host for comparable timings. Set REPORT_PORTABLE=1 only for off-host diagnostics. With the portable kit that switch relaxes AC and platform checks. Setup downloads the pinned Playwright browser. Keep loopback ports 8419 and 8420 available. The stress capture may time out. Each job leaves its own browser.log and rows.jsonl. Check failures individually before reducing. The collector omits empty jobs and saves source hashes, key sequences, environment, site IDs, parity and individual samples. Use item_models.py from the report for validation.

## Reading the code

* shared37/chain.js replaces calc_chain for fixed sequences of simple value bindings and a terminal expression. The root schedules work over a binary tree. Its return value is unit. Rerunning leaves update item slots and produce ordinary map deltas. Unchanged joins may be cleaned without their bodies executing. Join executions are not a measure of all graph work.
* shared37/patch records Bg value lookups. Each spelling has a change counter, including a lookup with no binder. Actual answers still come from the ordinary context. DefStatics export_delta increments counters on changes. Prefix contexts are rethreaded in source order as needed. The input scan and output materialization are intentional costs of this component. The previous specialized dirty-name filter has been removed for the selected chain.
* replay37/patch instruments the shared scratch and summary sites. replay.js retains the reported body and summary counts, with per-site arrays only in the separate verification pass. The same prepared references are used for each policy. Timed runs reset history and charge construction of a new graph. The compilation of the Wasm helper and page load are warm. No settings changes, modules, changing probes, source moves or structural insertions are supported.
* mutate.py checks the consequences of omitting b0 from one reuse test or one lookup hook. This command runs no timing trials. A missed diagnostic is expected only in these deliberate mutations.
* Context queries sample six names. Stored contexts can diverge from a history-cleared calculation in both incremental arms. These are diagnostic component costs. Do not claim parity for completion, editor presentation or the whole static result.
