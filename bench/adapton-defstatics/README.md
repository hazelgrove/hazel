# DefStatics with dynamic value dependencies

This is the browser experiment from [Report 37](https://adapton.github.io/adapton-reports/037/).
It runs against a pinned compiled Hazel fixture. It leaves the editor build unchanged.
The generated names below are specific to that fixture.

## Run the two-reader test

On Linux with Bash, curl, sha256sum, tar, Python 3 with venv and Chromium's system
libraries, run from the repository root on a machine without system google-chrome.

    bash bench/adapton-defstatics/run.sh

The runner downloads and verifies the base archive, installs Playwright 1.55 and
Chromium in a temporary workspace, then serves the fixture on loopback ports
8419 and 8420 in sequence. It prints the workspace path and retains the results.
To reuse existing resources, set REPORT_ARCHIVE to an absolute archive path,
or set REPORT_PYTHON and PLAYWRIGHT_BROWSERS_PATH to the matching interpreter
and browser directory. The runner uses a new workspace each time.

Inspect chain400-smoke/rows.jsonl and chain400-omit2/rows.jsonl there.
The audit compares ordered diagnostics and elaboration with Fresh, then checks
the incremental engines visit identical body and summary sites. The timed
replays use all six engine orders. Each omission test suppresses a dependency
on b0 in one engine and must lose the diagnostic on paste and redo.

**Known failure** — Both incremental engines retain 1,193 stale expression
contexts on those two actions. check.py records this witness so a future fix
will prompt a review of the expected count. Undo restores the sampled lookups.

## Read the implementation

1. first/prepare.py prepares the common release driver. Ordinary-Stable selects
   the baseline settings. The optional Wasm hash path is inactive in this run.
2. shared37/patch intercepts value lookups (Bg), including misses, and switches
   the chain calculation (bZ_) only for the Adapton arm. shared37/chain.js
   contains the graph. Follow the changed input through the single demand,
   export comparison and context rethreading. The input scan and complete
   item list materialization remain linear.
3. replay37/patch and replay37/replay.js replay the same prepared inputs.
   The timers measure statics calls. Browser editing and validation happen
   outside those calls. See replay37/mutate.py for the negative controls.

The scope is fixed item positions with unchanged settings and no modules or
probes. Structural edits need separate validation. To repeat the larger study,
run these commands inside the printed workspace with the same environment.

    bash replay37/sweep.sh
    python3 replay37/collect.py

Check browser.log for each case. The sweep continues after failures and the
collector skips empty traces. The published flat 6,400-binding case timed out.
The four WebP prints in artwork are illustrations from the report.
