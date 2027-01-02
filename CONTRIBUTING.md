# Contributing to Hazel

## ReasonML / OCaml

Hazel is written in [ReasonML](https://reasonml.github.io), which is a syntactic sugar atop OCaml.

This link lets you type OCaml and see what the corresponding ReasonML syntax is:
<https://reasonml.github.io/en/try>. You can also convert between OCaml and ReasonML syntax at the terminal using
`refmt` at the terminal. See `refmt --help` for the details.

## Editor Setup
### Visual Studio Code

Most of our team uses Visual Studio Code (VS Code) to write code. 
If you use VS Code, here are a few extensions that might be helpful.

- This extension provides full support for editing OCaml and ReasonML source code and relevant tools:

  - [ocaml-platform](https://github.com/ocamllabs/vscode-ocaml-platform)

- Due to Reason's poor parse errors, unbalanced parentheses can be difficult
  to find. The following extensions help with that.

  - [Bracket Pair Colorizer 2](https://marketplace.visualstudio.com/items?itemName=coenraads.bracket-pair-colorizer-2)
  - [Indenticator](https://marketplace.visualstudio.com/items?itemName=sirtori.indenticator)
  - [indent-rainbow](https://marketplace.visualstudio.com/items?itemName=oderwat.indent-rainbow)

In addition to these extensions, enabling the breadcrumbs bar can make
navigating a large code base easier. There are multiple ways to make the
breadcrumbs bar visible:

- Click **View** / **Show Breadcrumbs** from the menu bar.
- Press `Ctrl+Shift+P` (macOS: `Cmd+Shift+P`), start typing `breadcrumbs`, and
  select `View: Toggle Breadcrumbs` from the dropdown menu to toggle breadcrumbs
  on and off.
- Press `Ctrl+Shift+.` to start breadcrumbs navigation.

### NeoVim

If you enjoy your Vim setup, the following may help you set up your Reason IDE in NeoVim. If you use vi/vim/gvim, I recommend you to switch to NeoVim since it has a better support for multi-threading, and thus is less likely to block you when you are programming.

To set up the LSP (Language Server Protocol), you need to set up your Language Client for Neovim and Language Server for ocaml.
- [ocaml-language-server](https://www.npmjs.com/package/ocaml-language-server)
- [LanguageClient-neovim](https://github.com/autozimu/LanguageClient-neovim)

After installing the previous two, you may want to copy the following to your neovim config file. 
(assuming `npm` has `ocaml-language-server` installed under `/usr/bin`)
```
let g:LanguageClient_serverCommands = {
    \ 'ocaml': ['/usr/bin/ocaml-language-server', '--stdio'],
    \ 'reason': ['/usr/bin/ocaml-language-server', '--stdio']
    \ }
" LanguageClient-neovim
nnoremap <F5> :call LanguageClient_contextMenu()<CR>
" Or map each action separately
nnoremap <silent> K :call LanguageClient#textDocument_hover()<CR>
nnoremap <silent> gd :call LanguageClient#textDocument_definition()<CR>
nnoremap <silent> gr :call LanguageClient#textDocument_references()<CR>
nnoremap <silent> gf :call LanguageClient#textDocument_formatting()<cr>
nnoremap <silent> <F2> :call LanguageClient#textDocument_rename()<CR>
```

### Other Editors
If you use another editor (Emacs??) and want to add your setup suggestions here, please submit a PR!

## Build System Details

Hazel is compiled to Javascript for the web browser via the `js_of_ocaml` compiler.

Though `make` targets are provided as a convenience, they mostly translate to `dune` commands.

Invoking `make` by itself is equivalent to invoking `make dev`. 

The `make dev` and `make release` commands do three things:

1. Auto-format Reason source files using `refmt`.
2. Generate some internal parsers using `menhir`.
3. Compile the Reason code + parsers to OCaml bytecode using the OCaml compiler.
4. Compile the OCaml bytecode to JavaScript
   (`_build/default/src/web/www/hazel.js`) using `js_of_ocaml`.

## Git Hooks

`make deps` installs a `pre-commit` hook (under `scripts/git-hooks/`) by setting `core.hooksPath`. On every commit the hook runs `dune fmt --auto-promote` and re-stages any *fully staged* files the formatter touched, so commits never contain unformatted code.

- `dune fmt` formats the whole tree, but only staged files are ever re-staged — your unrelated unstaged WIP won't be swept into the commit. Committed code is already formatted, so if the formatter changes a file you didn't stage, the commit is aborted: either the formatter's behavior changed (e.g. a different `ocamlformat` or `refmt` version) or that file has unformatted edits of yours. The changes are left in your working tree to review with `git diff`.
- If the formatter changes a *partially staged* file (one with both staged and unstaged edits), the commit is aborted instead: re-staging it automatically would sweep your unstaged edits into the commit. The formatting fixes are left unstaged in your working tree; stage what you want (`git add` or `git add -p`) and commit again.
- If you ever need to bypass the hook (e.g. to share a WIP refactor that you don't want autoformatted yet), pass `--no-verify` to `git commit`.
- If your clone predates this and the hook isn't running, run `make deps` (or `make install-hooks`) once to install it.

## Live Building 
For a smoother dev experience, use `make watch` rather than `make dev` to automatically watch 
for file changes and rebuild immediately. You can also run `make watch-release` to continuously build the release
build (takes longer per build).

This can be combined with using `make hot` rather than `make serve` to add hot reloading to your browser instance of Hazel.

## Debugging


### Troubleshooting dependency updates and build failures

- If Hazel fails to compile after you update or pull new dependencies, first run:
  
  ```sh
  make deps
  ```

- If that doesn't work, your opam switch may be out of sync. Remove and recreate it, then reinstall deps:
  
  ```sh
  # Replace hazel with the name of your switch (INSTALL.md creates one named hazel)
  opam switch remove hazel
  ```
  
  Then recreate the switch following the steps in this guide (see "Install OCaml" and "Install Library Dependencies"), run `eval $(opam env)`, `make deps`, and rebuild.


### Printing
You can print to the browser console using the standard `print_endline` function. This is probably the easiest method to debug right now.

Most datatypes in the codebase have something like `[@deriving (show({with_path: false}), sexp, yojson)]` on them. This generates
helper functions for printing and serializing this data (as strings (show), S-expressions, and JSON, respectively). 

For a type named `t`, the `show` function will be named `show`. Otherwise,
for a type named something else like `q`, it will be `show_q`.

If you are working with an anonymous type, e.g. a tuple or list type, you can locally derive a show function, e.g. in the following example we derive a show function for lists of expressions:

```reason
[%derive.show: [Exp.t]]([e1, e2, e3])
```

### Developer Sidebar
To turn it on, open Settings (the gear) and switch on "Debug sidebar" under Developer, or run "Toggle Debug Sidebar" from the command palette, then pick the Debug Info tab on the sidebar's rail. It shows what is known about the term and syntax at the cursor, and below that some metrics. A click on a title opens a metrics section: Worker Messaging, Evaluation, Statics, Editor & Memory, Frame Timing and Loading (the phases of this page's load, their times, and how much was downloaded). All but Loading record only while their section is open.

### Inspecting Elements
A right click on code opens Hazel's own menu. Hold Ctrl to get the browser's menu instead, with "Inspect" in it: Ctrl + right click, or on a Mac also Ctrl + click. In Chrome, Ctrl + Shift + C (on a Mac, Cmd + Option + C) also lets you pick an element to inspect.

### Source Maps
Source maps for `js_of_ocaml` are generated when making locally with the dev profile (`make`). This is configured using the env stanzas present in the `dune` files for each top-level directory.

Since source maps are generated, browser developer tools should show reason code in the debugger and source tree. Stack traces should also include reason line numbers. This isn't always perfect.

### Debug Mode
If Hazel is hanging on load or when you perform certain actions, you can load into Debug Mode by appending `#debug` to the URL and reloading. From there, you have some buttons that will change settings or reset local storage. Refresh without the `#debug` flag and hopefully you can resolve the situation from there.

### Manual Reset
If you want to do a fully clean reset and debug mode isn't working, you need to manually clear local storage by going into your browser development tools. In Chrome devtools, you do so via Application > Storage > Local Storage. You may also want to clear the IndexedDB, which holds saved state and logs edit actions. Each git branch's build has its own IndexedDB database, named `hazel:<branch>` (`dev` and builds outside a git checkout use plain `hazel`), so delete the one for the build you're resetting.

## Testing
You can run all of the unit tests located in `test` by running `make test`. Unit tests are written using the [Alcotest framework](https://github.com/mirage/alcotest). The performance tests run separately, with `make test-perf`. See more documentation in the [test README](test/README.md).

### Test Coverage
Code coverage is provided by [bisect_ppx](https://github.com/aantron/bisect_ppx). To collect coverage statistics from tests run `make coverage`. After coverage statistics are generated, running `make generate-coverage-html` will generate a local webpage at `_coverage/index.html` that can be viewed to see line coverage per module.

### Coverage From Browser Sessions
Unit-test coverage can't see what a person exercises in the editor. To get coverage of a manual (or scripted) browser session, build with `make coverage-web`, use Hazel, and download the counters from the sidebar; [docs/browser-coverage.md](docs/browser-coverage.md) walks through it. When **reviewing a PR that changes behavior**, `make coverage-web-diff` lists which of the PR's changed lines your session never ran; see "Reviewing a PR with it" in that doc.

### When a property test fails
QCheck properties run in `Full tests` (the merge queue) and the nightly Extended Tests. `Full tests` and local runs use seed `42` unless `QCHECK_SEED` is set, so a failure there comes from the change under test (though a change to a generator draws new cases, which can meet an old bug). Extended Tests draws new seeds to find such bugs.

1. **Reproduce:** for `Full tests`, `./run_tests`. For Extended Tests, `QCHECK_LONG=1 QCHECK_LONG_FACTOR=<factor> QCHECK_SEED=<seed> ./run_tests`, as printed in the run's job summary and its issue: it runs `<factor>` times as many cases, so without long mode the run can stop before the counterexample.
2. **Check `dev`:** add the shrunk counterexample as a regression test and run it on `dev`. Use the counterexample, not the seed: the seed draws different cases once the generators differ.
3. **Your change caused it:** fix it.
4. **`dev` fails too:** file an issue (seed, counterexample, property), keep the regression test as a known bug, skip the property with a case naming the issue, and requeue.

Extended Tests files one issue per failing property itself; close it once the property is fixed.

## Finding unused definitions

Run `make dead-code` with the instructor or student settings you want to
check. It builds the dev indexes and lists unused values in `src/` separately
from values referenced only by `test/`. A declaration in a `.rei` or `.mli`
doesn't count as a use. Calls from executables and benchmarks do.

After that build, run `python3 scripts/find_dead_code.py --no-build
--include-tests --show-suppressed` to see unused test helpers and excluded
candidates. Check for functor arguments, generated code and names in emitted
source before deleting a binding. Build both settings and rerun the search
after deletions. See the script for the limits of the check.

## Continuous Integration

The workflows below run against `hazelgrove/hazel`; see the [Actions tab on
GitHub](https://github.com/hazelgrove/hazel/actions).

`.github/workflows/ci.yml` checks ordinary branch pushes and merge queue entries.
**Working branches** (`finish/**`, `**.partial-*`, `mm/suggested/**`, `tyvars*`,
`small-merge-*`) get automatic checks and previews only with an open PR in
this repository. Opening, reopening or pushing to the PR runs CI on its head
commit, including for drafts and PRs into branches other than `dev`.
`working-branch.yml` separately starts Deploy under the branch name.
Both jobs ignore events for a closed PR or an outdated head. Only after
**Plan checks** accepts the head can its checks and coverage cancel older
jobs for the same PR. Re-runs have their own groups.

For an ordinary branch the PR event skips the call to `checks.yml`. GitHub
then shows only `checks` as skipped. Skipping the jobs inside that workflow
would give the PR two passing required checks even if the push never ran.

GitHub [starts no `pull_request` runs during a merge conflict](https://docs.github.com/en/actions/reference/workflows-and-actions/events-that-trigger-workflows#pull_request)
until you push the resolution. A bot pushing with
[`GITHUB_TOKEN`](https://docs.github.com/en/actions/concepts/security/github_token#when-github_token-triggers-workflow-runs)
starts no push workflows, and its PR update needs a writer to approve the
workflows. Mergemageddon uses its own token, so its merges of `dev` trigger
the usual runs.

`ci.yml` calls
`.github/workflows/checks.yml` and `coverage.yml`, which define five checks that
run in parallel:

- **Static checks** — `scripts/check-interfaces.sh`, formatting and
  `make ci-check`, a `release`-profile build where unused variables and the like
  are errors (under `dev` they are warnings).
- **Fast checks** — the suite without `Slow`-tagged tests (so without QCheck
  properties), then the performance tests, which count work
  (`make test-perf`; see [docs/performance.md](docs/performance.md)).
- **Coverage** — the quick tests again, instrumented, for the Codecov upload and
  the coverage artifact (see the
  [test README](test/README.md#continuous-integration)). Optional. CI requests it
  on `dev` and branches with an open PR into `dev`, including working branches.
  On open or reopen, `coverage-pr.yml` fills gaps for ordinary same-repository
  PRs into `dev` unless the head already has a Coverage run. A change of base
  to `dev` waits for the next push.
- **Full tests** — the [whole suite on four machines](test/README.md#3-running-in-parallel),
  with one report. It runs in the merge queue, on `dev` if the queue didn't
  already pass the commit, and on demand via `.github/workflows/pre-land-full-tests.yml`.
  When several pull requests land in a row, the run in progress on `dev`
  finishes, then the newest commit's run starts; runs waiting in between are
  dropped.
  A new push to the PR branch cancels the pre-land runs of its older commits.
  Use `make test` to run the suite locally.
- **Browser tests** — headless Chromium layout and fold checks
  (`test/layout_browser.js`, `test/fold_browser.js`) against the release web
  build, with each part running in its own fresh browser context. Runs
  alongside Full tests in the merge queue, on `dev` (unless already passed on
  the commit), and via `.github/workflows/pre-land-full-tests.yml`. Not
  required by the `dev` ruleset, though any failure turns the check red
  everywhere. Use `make test-browser` locally, or `node test/run_browser.js
  [PART...]` (`--list` to list parts) to run individual parts alone.

Each check runs once per commit: one whose latest completed, non-skipped run on
the commit passed is skipped, and the run's **Plan checks** job logs which. Only
the latest completed, non-skipped run of each check counts, so an older pass
never hides a newer failure, while a skipped run neither passes nor hides an
earlier pass. Only *completed* passes are reused: a run still in progress
elsewhere (say, the merge queue's run of the commit that is about to land on
`dev`) is neither waited for nor counted, so unless the commit already has a
latest completed pass, the check runs here too. "Re-run all jobs"
runs everything again, for failures outside the code such as the network. The
rules are in `.github/scripts/plan-checks.js`, tested by
`node --test .github/scripts/plan-checks.test.js` (part of Static checks). Test
results are in each job's summary.

Trial merges of the landing queue (`mm/queue/**`) skip **Plan checks**: no check
can have passed on such a commit before, so both required checks start at once.
While the repository variable `LANDING_RUNNER` is set (a JSON array of labels,
set only while enough of our runners are idle), they use those machines for
`mm/queue/own-*`. A trial merge gets that name only if none of its pull requests
comes from a fork. All others, and every re-run, use GitHub's machines.

On the first run of a push, the same job's **Choose runner** step gives GitHub's runner
API five seconds to list our machines. It picks the first pool with enough
online, idle runners for the planned Static and Fast checks: `iphito` (X64), then
`batcat` (ARM64), then `fplab` (X64). The runners on `iphito` have Hazel's opam
packages installed; a commit with other packages (another lock file, overlay or
toolchain action) finds none there. If no pool qualifies or the lookup
fails, both checks use GitHub's `ubuntu-24.04-arm`. Before a landing, the four parts
of Full tests choose in the same way between four runners of their own on `iphito`
and GitHub. Working-branch PRs, fork PRs, merge groups, re-runs, Coverage,
Browser tests and the Full tests of `dev` always use GitHub. The choice is made by
`.github/scripts/choose-runner.js`; the planner's test command above also runs its tests.

If a runner disappears during a check, the job can fail early or time out
45 minutes after it started (60 for Full tests). GitHub does not move the
running job to another machine. The lookup reserves no runner, so a job can
also get stuck
[in the queue for up to 24 hours](https://docs.github.com/en/actions/reference/limits)
before it starts. Cancel a stranded run and re-run it on GitHub.

`.github/workflows/fork-ci.yml` runs the same checks for **pull requests from
forks**, without coverage (forks get no secrets for the Codecov upload).

`.github/workflows/deploy.yml` builds in `release` mode on ordinary branch
pushes and on dispatch. It publishes to `https://build.hazel.org/<branch name>/`
(see [docs/deployment.md](docs/deployment.md)) independently of the checks.
Anyone with write access can start Deploy manually on a branch, including
`dev`. Tags and merge queue refs are excluded. Merge `dev` into older branches
to pick up the Deploy trigger.

`.github/workflows/extended-tests.yml` runs **nightly against `dev`**, replaying
the whole suite with new seeds and QCheck's counts multiplied (see the [test
README](test/README.md)) to shake out properties that fail only on rare seeds.
It gates nothing; `.github/scripts/report-extended.js` files an issue per failing
property.

`.github/workflows/perf-report.yml` runs on **ready-for-review pull requests
into `dev`**: the advisory **Performance report** check, comparing the head
with its merge base. See [docs/performance.md](docs/performance.md).

All of them share `.github/actions/setup-hazel-toolchain`, which is where the
OCaml version and the opam switch cache live.

Builds from before July 2024, once a separate archive, are served alongside the
rest at `https://build.hazel.org/<branch name>/`; old
`hazel.org/build-pre-july2024/…` and `hazel.org/build/…` links redirect there.
Branch names starting with `_` are reserved and never deployed:
`build.hazel.org/_archive/` holds builds cited in published material, such as
the PLDI '21 livelits build behind `hazel.org/livelits`, so no push can
overwrite them.

## Developer Documentation
Start with [docs/overview.md](docs/overview.md), which maps the `src/` directories and follows a keystroke through the editor, statics and evaluator to the screen. More developer documentation on specific topics is in the `docs` directory, though it is far from complete and comprehensive.

If you are planning to work extensively on Hazel, we recommend getting in touch with Cyrus Omar (comar@umich.edu) and joining the Slack channel, where you can ask questions.

We welcome pull requests that improve the documentation!
