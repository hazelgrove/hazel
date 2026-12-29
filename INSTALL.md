# Hazel Installation Guide

This guide contains step-by-step instructions for building and running Hazel.
If you are unfamiliar with `ocaml` or `opam` or get stuck, we recommend you
follow these instructions instead of the shorter instructions in 
[README.md](README.md).

## Prerequisites

- If you are on Windows, [install the Windows Subsystem for Linux (WSL)](https://learn.microsoft.com/en-us/windows/wsl/install).

- If you are on MacOS, you probably want to have [Homebrew](https://brew.sh/) installed.

- Make sure `gcc`, `git`, `make`, `nodejs` (version 22 or newer), and `m4` are installed.

  - If you are on Ubuntu or WSL + Ubuntu, you can do this by running the following
    commands:

    ```sh
    sudo apt update
    sudo apt install gcc git make m4 pkg-config
    ```

    Hazel's JavaScript build (including `make hot`) requires **Node 22 or newer**,
    but the `nodejs` package in Ubuntu's default repositories is older (Ubuntu 24.04
    ships Node 18), so install Node separately, using either
    [nvm](https://github.com/nvm-sh/nvm) (`nvm install 22`) or
    [NodeSource's Node 22 setup](https://github.com/nodesource/distributions)
    (`curl -fsSL https://deb.nodesource.com/setup_22.x | sudo -E bash -` followed by
    `sudo apt install nodejs`).

  - If you are on MacOS, we recommend using the built-in `m4` (i.e., not the one from Homebrew).

    You can install the remaining programs (i.e., `gcc`, `git`, `node`, and `make`) by
    running the following commands:

    ```sh
    brew update
    brew install gcc git make node pkg-config
    ```

    Homebrew's `node` is current enough for Hazel.

- Check that Node is new enough by running `node --version`. It must print `v22.0.0` or later; older versions fail when running `make hot` or the JS build.

## Install and Initialize `opam`

- Install the most recent version of `opam` (which must be at least 2.0):

  - If you are on Ubuntu Linux 19.04 (disco) or later, you can do this
    by running the following commands:

    ```sh
    sudo apt update
    sudo apt install opam
    ```

  - If you are on MacOS, you can do this by running the following commands:

    ```sh
    brew update
    brew install opam
    ```

- Check that you have the correct version of `opam` by running the following
  command:

  ```sh
  opam --version
  ```

  This should report version 2.0 or greater. If it does not, the following
  instructions may not work.

- Initialize `opam`, by running:

  - If you are on WSL:

    ```sh
    opam init github git+https://github.com/ocaml/opam-repository.git
    ```

  - If you are on Linux or MacOS:

    ```sh
    opam init
    ```

- Enable `opam` for the current shell with the following:

  ```sh
  eval $(opam env)
  ```

 - You may want to put that line into your `~/.zshrc` file (default on recent Macs) and `~/.bashrc` (used by the VS Code shell) so you don't have to run it again every time you open a new shell.

## Install OCaml
You can use either a global opam switch or a switch local to the Hazel source directory.

### Global Switch

- Update the list of available `opam` packages:

  ```sh
  opam update
  ```

- Install OCaml 5.4.1 in a switch named `hazel` (see the
  ["Current version" section of `Updating-OCaml-Version.md`](docs/Updating-OCaml-Version.md) for
  why we may not use the newest version of OCaml).

  ```sh
  opam switch create hazel ocaml-base-compiler.5.4.1
  ```

- Update the current switch (OCaml environment):
  ```sh
  opam switch hazel
  eval $(opam env)
  ```

### Local Opam Switch

If you are working on multiple OCaml projects, it may be helpful to set up a local Opam switch. You can do so as follows:

  ```sh
  opam update
  opam switch create ./ ocaml-base-compiler.5.4.1
  eval $(opam env)
  make deps
  ```

## Clone the Source Code


- Pick a directory that you want to be the parent of the directory that contains
  the Hazel source code and use the `cd` command to change to that
  directory.

- Clone a copy of the source code.

  You should first make sure you have [GitHub SSH keys setup](https://docs.github.com/en/authentication/connecting-to-github-with-ssh/adding-a-new-ssh-key-to-your-github-account). Then you can run the following command to clone Hazel:

  ```
  git clone git@github.com:hazelgrove/hazel.git
  ```

  NOTE: We do not recommend cloning using https, because this will not allow you to contribute back to Hazel without going through some even more awkward hoops. If you want to quickly get Hazel cloned without setting up SSH keys, we recommend using the [GitHub Desktop application](https://github.com/apps/desktop) or the Visual Studio Code command "Git Clone", which will set things up for you in the background.

## Install and Set Up the GitHub CLI (`gh`)

The build uses `gh` to find the open pull request for your current branch and
link to it from the build label in the top bar. It's optional (without it, the
build just leaves the PR link off), but it's also handy for working with PRs
(e.g. `gh pr checkout <number>`), so we recommend it.

- Install `gh`:

  - If you are on MacOS:

    ```sh
    brew install gh
    ```

  - If you are on Ubuntu or WSL + Ubuntu, follow the
    [official instructions for Debian/Ubuntu](https://github.com/cli/cli/blob/trunk/docs/install_linux.md#debian).

- Log in to GitHub, choosing `GitHub.com` and `SSH` when prompted:

  ```sh
  gh auth login
  ```

- Check that it worked:

  ```sh
  gh auth status
  ```

## Install Library Dependencies

- Use the `cd` command to change to the directory containing the Hazel source
  code. If you just ran the `git clone` command, you can do this by running the
  following command:

  ```sh
  cd hazel
  ```

- Run the following to install the necessary OCaml library dependencies:

  ```sh
  make deps
  ```

  It is a good idea to run `make deps` whenever you pull new versions of the code from GitHub so you can be sure that you have the latest dependencies installed.

  `make deps` first runs `scripts/opam-repos.sh`, which checks that the current
  switch has OCaml 5.4.1 and selects two extra opam repositories for that switch
  only: Jane Street's (pinned to a commit; it has the `v0.18~preview` packages
  Hazel needs for js_of_ocaml 6, which are not on opam.ocaml.org yet) and
  `opam-overlay/` from this repository (a few small patches, see
  [opam-overlay/README.md](opam-overlay/README.md)). None of Hazel's
  dependencies need OpenSSL.

- Optionally, to build the evaluator worker with wasm_of_ocaml as well (the
  page uses it when its URL has `?wasm`), install `cmake` and `ninja` and run:

  ```sh
  make deps-wasm
  dune build src @src/web/www/wasm-worker --profile release
  ```

  `make deps-wasm` builds Binaryen from source (opam's `binaryen-bin`). If
  that fails (version 119 does not link with GCC 16), put a prebuilt
  [Binaryen 134](https://github.com/WebAssembly/binaryen/releases/tag/version_134.a) on
  your `PATH` instead and run
  `opam install --assume-depexts wasm_of_ocaml-compiler`. Binaryen has to
  stay on `PATH` when you build, because wasm_of_ocaml runs `wasm-opt` and
  `wasm-merge`.

  Serve `_build/default/src/web/www` as usual and add `?wasm` to the URL.
  JavaScript remains the default. If the browser lacks Wasm GC or the
  Wasm worker fails to start, Hazel logs a warning and uses JavaScript.
  The worker determines the range of `SInt`. Try `(min_sint, max_sint)`
  with and without the flag. On both engines, conversion to `SInt` rejects
  non-finite and out-of-range values after truncating floats toward zero
  and reading strings (including hexadecimal) with their written sign.
  `Int` and `Nat` keep their arbitrary precision.

  To try the experimental Wasm editor, build the whole site with

  ```sh
  dune build --profile release @src/web/www/wasm-page
  ```

  Serve the same directory, including both `.assets` directories. Use
  `?wasm=page` for the Wasm editor and worker together. Use `?wasm` to
  compare the JavaScript editor with the same Wasm worker. Both editors
  use the same saved scratchpads. If either Wasm component fails to start
  in the first configuration, Hazel reloads the page in JavaScript to
  keep the editor and worker in agreement about the range of `SInt`.

  For the same startup and evaluation check as CI, use a Node with Wasm GC
  and run

  ```sh
  dune build @src/web/www/wasm-worker bench/wasm/smoke.bc.js
  node bench/wasm/smoke.js
  ```

  To compare the two evaluators in Node with the same benchmark, run

  ```sh
  dune build --profile release bench/hazel_bench.bc.js bench/wasm/hazel_bench.bc.wasm.js
  for bundle in hazel_bench.bc.js wasm/hazel_bench.bc.wasm.js; do
    node --expose-gc --stack-size=8192 "_build/default/bench/$bundle" \
      --filter eval-bench --eval-bench bench/eval-bench.hz --reps 5
  done
  ```

## Build and Run Hazel

You can now go back to 
[README.md](README.md) and follow the instructions there to build and run Hazel.
