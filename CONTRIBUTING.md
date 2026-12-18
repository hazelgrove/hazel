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
  # Replace 5.2.0 with the name of your switch
  opam switch remove 5.2.0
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

### Source Maps
Source maps for `js_of_ocaml` are generated when making locally with the dev profile (`make`). This is configured using the env stanzas present in the `dune` files for each top-level directory.

Since source maps are generated, browser developer tools should show reason code in the debugger and source tree. Stack traces should also include reason line numbers. This isn't always perfect.

### Debug Mode
If Hazel is hanging on load or when you perform certain actions, you can load into Debug Mode by appending `#debug` to the URL and reloading. From there, you have some buttons that will change settings or reset local storage. Refresh without the `#debug` flag and hopefully you can resolve the situation from there.

### Manual Reset
If you want to do a fully clean reset and debug mode isn't working, you need to manually clear local storage by going into your browser development tools. In Chrome devtools, you do so via Application > Storage > Local Storage. You may also want to clear the IndexedDB, which holds saved state and logs edit actions. Each git branch's build has its own IndexedDB database, named `hazel:<branch>` (`dev` and builds outside a git checkout use plain `hazel`), so delete the one for the build you're resetting.

## Testing
You can run all of the unit tests located in `test` by running `make test`. Unit tests are written using the [Alcotest framework](https://github.com/mirage/alcotest). See more documentation in the [test README](test/README.md).

### Test Coverage
Code coverage is provided by [bisect_ppx](https://github.com/aantron/bisect_ppx). To collect coverage statistics from tests run `make coverage`. After coverage statistics are generated, running `make generate-coverage-html` will generate a local webpage at `_coverage/index.html` that can be viewed to see line coverage per module.

### Coverage From Browser Sessions
Unit-test coverage can't see what a person exercises in the editor. To get coverage of a manual (or scripted) browser session, build with `make coverage-web`, use Hazel, and download the counters from the sidebar; [docs/browser-coverage.md](docs/browser-coverage.md) walks through it. When **reviewing a PR that changes behavior**, `make coverage-web-diff` lists which of the PR's changed lines your session never ran; see "Reviewing a PR with it" in that doc.

## Continuous Integration

Five workflows run against `hazelgrove/hazel`. You can view them in the [Actions
tab on Github](https://github.com/hazelgrove/hazel/actions).

`.github/workflows/ci.yml` runs on **every branch push**, draft PR or not, and
in the merge queue. It calls `.github/workflows/checks.yml`, which defines three
checks that run in parallel:

- **Static checks** — formatting and the strict-warning gate (`make ci-check`),
  which builds in the `release` profile, where unused variables and the like
  are errors rather than the warnings they are under `dev`.
- **Fast checks** — the suite under alcotest's `-q` filter, which skips the
  `Slow`-tagged cases, plus the Codecov upload of that run's coverage.
- **Full tests** — the full suite including the `Slow` QCheck property tests.
  Runs only in the merge queue (`merge_group`) and on `dev` so active feature
  branches do not saturate the runner limit.

Each check runs once per commit. A check that already passed on the commit —
in the merge queue before `dev` moved to it, or on another branch at the same
commit — is skipped; the run's **Plan checks** job logs which. Re-running the
workflow run from the Actions tab runs everything again, for when a check
failed for a reason outside the code, such as the network.

`Full tests` takes an order of magnitude longer than `Fast checks`, because the
`Slow`-tagged cases are the large majority of the suite's runtime. If you want
that signal before opening a PR, run `make test` locally.

`Fast checks` and `Full tests` render a table of results into their own job summary, reachable from
the run page. They deliberately create no `Test Report` check of their own: a
check run belongs to a commit rather than to a workflow, and GitHub picks which
of the commit's check suites it joins, which used to file the test results under
`Deploy branch preview`.

`.github/workflows/fork-ci.yml` runs the same checks for **pull requests
from forks**, which push no branch here and so never reach `ci.yml`. It skips
only the Codecov upload, since a fork gets no secrets.

`.github/workflows/deploy.yml` runs on **every branch push** and builds in
`release` mode, deploying to `https://build.hazel.org/<branch name>/` (see
[docs/deployment.md](docs/deployment.md)).
Deliberately not gated on the checks: a red suite should not stop you looking at
your branch.

`.github/workflows/extended-tests.yml` runs **weekly against `dev`**, replaying
the whole suite with QCheck's counts multiplied (see the [test
README](test/README.md)) to shake out properties that fail only on rare seeds.
It gates nothing, and a failure there reproduces from the seed printed in its
job summary.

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
There is some developer documentation available in the `docs` directory, though it is far from complete and comprehensive. 

If you are planning to work extensively on Hazel, we recommend getting in touch with Cyrus Omar (comar@umich.edu) and joining the Slack channel, where you can ask questions.

We welcome pull requests that improve the documentation!
