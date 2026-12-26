# Hazel ![Build Status](https://github.com/hazelgrove/hazel/actions/workflows/ci.yml/badge.svg) [![codecov](https://codecov.io/gh/hazelgrove/hazel/graph/badge.svg?token=lOGAH9Shqe)](https://codecov.io/gh/hazelgrove/hazel)

Hazel is a live functional programming environment rooted in the principles of
type theory. You can find the relevant papers and more motivation at [the Hazel
website](https://hazel.org/).

You can try Hazel online: the 
[dev](https://build.hazel.org/dev/) branch is the main branch at the
moment. Every other branch that has been pushed to GitHub and successfully builds
can also be accessed at:

  `https://build.hazel.org/<branch_name>/`

How hazel.org and these previews are hosted (Cloudflare Pages and R2) is described in
[docs/deployment.md](docs/deployment.md).

<!-- TODO: include some screenshots / animated GIFs once the UI stabilizes -->

## Building Hazel

### Short version

If you already have an opam switch with `ocaml` version 5.4.1, at least version 2.1 of `opam`, and Node 22 or newer (with `npm`) installed, and you have your GitHub SSH keys set up, you can build Hazel by running the following commands.

- `git clone git@github.com:hazelgrove/hazel.git`
- `cd hazel`
- `make deps`
- `make dev`

To make that switch: `opam switch create hazel ocaml-base-compiler.5.4.1`, then `eval $(opam env --switch=hazel)`.

`make deps` adds two opam repositories to the current switch (only): Jane Street's, for the `v0.18~preview` Bonsai/virtual_dom packages that js_of_ocaml 6 needs, and this repository's `opam-overlay/` (see [opam-overlay/README.md](opam-overlay/README.md)). It also installs a pre-commit git hook that auto-formats your staged code on every commit. See [CONTRIBUTING.md](CONTRIBUTING.md#git-hooks) for details.

We also recommend installing the [GitHub CLI](https://cli.github.com/) (`gh`) and logging in with `gh auth login`: the build uses it to link the build label in the top bar to your branch's open PR. See [INSTALL.md](INSTALL.md#install-and-set-up-the-github-cli-gh).

### Long Version

If the above pre-requisites don't apply, please follow the step-by-step installation instructions contained in [INSTALL.md](INSTALL.md).

### Build Warnings
You may see the following harmless warnings when building.

#### missing-effects-backend
```
Warning [missing-effects-backend]: your program contains effect handlers; you should probably run js_of_ocaml with option '--effects=cps'
```

Jane Street's `basement` library contains an effect handler, but Hazel's
build patches it (see [opam-overlay/README.md](opam-overlay/README.md)) so
that it is never used under js_of_ocaml. This warning can be ignored.

## Running Hazel

### Locally
To run Hazel, you have to serve it on localhost or at some other non-file URL (you can't run it from a `file:///` URL due to browser restrictions e.g. on web workers.) 

If you have `python3` on your path, you can use the built in Python server via 
`make serve`, then navigate to `http://localhost:8000/` in your browser.

Alternatively, if you would like hot reloading, you can use `make hot` instead of `make serve`. It serves on the same port, so use the same URL.

Always open Hazel via `localhost` (or `127.0.0.1`), not `0.0.0.0` or a LAN IP. Browsers only treat HTTPS and `localhost` origins as secure contexts, and some features, notably reading the clipboard for Paste, are unavailable otherwise. The same applies to `make serve2`, which serves on port 8001 (`http://localhost:8001/`).

Otherwise, run `make echo-html-dir` which will echo the directory that needs 
to be served using some other server of your choice.

### Build Server
Every branch that has been pushed to GitHub and successfully builds
can also be accessed at the following URL (once the GitHub action is finished building and deploying it):

  `https://build.hazel.org/<branch_name>/`

### Hazel CLI
Although Hazel is primarily designed as an integrated development environment, we do have a Hazel CLI executable called `hazel` available for basic tasks at the terminal. Further information is available in the [CLI README](src/CLI/README.md).

### Hazel in JavaScript: `hazeljs` (experimental)
[`hazeljs`](https://www.npmjs.com/package/hazeljs) is an experimental npm package that makes Hazel available as a JavaScript library: from Node or a web page, you can analyze and run Hazel programs and call the functions they define. Its source and issues are at [hazelgrove/hazeljs](https://github.com/hazelgrove/hazeljs).

```sh
npm install hazeljs
```

It is a prototype (0.0.x), and its API may change in any release. The plan is for the package to track `dev`, but it does not do that yet: it is built from the draft library in [#2711](https://github.com/hazelgrove/hazel/pull/2711) and [#2719](https://github.com/hazelgrove/hazel/pull/2719), not from this branch, and `Hazel.build` names the commit it came from.

## Running Tests
You can run Hazel's unit tests with `make test`. Further details on testing are in the [test README](test/README.md).



## Contributing to Hazel
We welcome open source contributions to Hazel! If you are planning to contribute, please review the information in [CONTRIBUTING.md](CONTRIBUTING.md), which details how to run tests. You may also want to contact Cyrus Omar (comar@umich.edu) about your plans. We have a team Slack that might be helpful for you to join if you are planning to make non-trivial contributions and are happy to invite (and assist) external contributors!