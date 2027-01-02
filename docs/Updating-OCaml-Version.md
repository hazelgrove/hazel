# Instructions for Updating Various Components

## Current version

The most recent version that we use is OCaml 5.4.1.
If there are known issues with more recent version of OCaml, we will list them here.

- The OCaml version is also named in `scripts/opam-repos.sh` (`OCAML_VERSION`,
  which `make deps` and `make change-deps` check) and in `.github/` (see the
  list of places below).
- Reason 3.18 supports OCaml < 5.6.

## How to update Hazel to use a new version of ocaml

There are new releases of OCaml 2-4 times per year.

To update do the following:

- `opam update`

- `opam switch list-available`

- Choose the most recent version, but no later than the public release on 
  ocaml.org (e.g., `5.2.0`).

- Create a new branch called `update_ocaml_VERSION` where VERSION is the 
  version of OCaml you intend to upgrade to. 

    `git checkout -b update_ocaml_VERSION`

- `opam switch create VERSION`, where `VERSION` is the most recent OCaml version
  that does not contain a `+` character (e.g., `5.2.0`).

- Set `OCAML_VERSION=VERSION` in `scripts/opam-repos.sh`. Until then both
  `make deps` and `make change-deps` stop with "Hazel needs OCaml ...".

- `make change-deps`, which installs dune (the new switch has only the
  compiler) and then the newest dependencies that support VERSION, and
  regenerates `hazel.opam.locked` for it. (Not `make deps`: that installs from
  the lock file, which still pins the old compiler.)

- `make repl`

- Make sure the REPL loads correctly.

- `make release`

- Test in Firefox and Chrome.

- Update the version everywhere CI names it:
  - `.github/actions/setup-hazel-toolchain/action.yml` (used by `checks.yml`,
    `deploy.yml` and the other workflows): the `ocaml-compiler` input, the
    switch cache key (`...-opam-VERSION-...`), the `restore-keys` prefix
    (`...-opam-VERSION-`), and the `description`.
  - `.github/workflows/update_deps.yml`: the `ocaml-compiler` input.
  - `.github/workflows/macos-arm64.yml`: the `restore-keys` prefix its header
    comment quotes.

  - Push to github and check the `CI` and `Deploy` workflow status

- Update the version numbers in `README.md`.

- Update the version number and instructions in `INSTALL.md`.

- Update the "Current Version" section at the top of this file.

- Announce the version change on the `#hazel-dev` channel of the `hazelgrove`
  Slack by sending the following message, with the appropriate VERSION:

      @channel
      We have switched `dev` to OCaml version VERSION. You can update to VERSION by doing the following things.
      
      - Merge your branch with either `dev` or `update_ocaml_VERSION` if that is tricky.

      - Update your `opam`.

        ```
        opam update
        ```

        If you get the following warning:

        ```
        [WARNING] opam is out-of-date. Please consider updating it (https://opam.ocaml.org/doc/Install.html)
        ```

        You may want to update opam by following the instructions for your platform at that link.

      - Update your OCaml installation by running the following:

        ```
        opam switch create VERSION
        eval $(opam env)
        make deps
        ```
     
     - Verify that the latest version builds by running `make clean; make`.
