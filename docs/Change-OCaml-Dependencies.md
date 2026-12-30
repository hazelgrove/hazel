# Instructions for Changing Ocaml Dependencies

## How to update dependencies

- Update the dune-project file to reflect the new dependency constraints
- `make change-deps`
  - This should generate the hazel.opam file from dune.
  - If `hazel.opam.locked` changes, this also repins `.github/opam-repositories.yml`; commit both.
  - Depending on your installed dependencies you may need to make a new clean switch
- Interrogate the `hazel.opam.locked` file to see what dependencies have changed
- `make release`
- Test in Firefox and Chrome. 
- Commit changed files and push
## Jane Street packages

Bonsai, virtual_dom, Core and the rest of Jane Street's packages come from
Jane Street's own opam repository (their `v0.18~preview` releases), pinned to a
commit in `scripts/opam-repos.sh`; v0.17, the newest on opam.ocaml.org, caps
js_of_ocaml below 6. To move to a newer preview:

- Bump `JANESTREET_COMMIT` in `scripts/opam-repos.sh`.
- `make change-deps` (in a switch you don't mind rebuilding).
- Check the entries in `opam-overlay/`: each patches one exact package version,
  so move (or drop) any whose package version changed.
- Expect API changes in virtual_dom/Bonsai between previews.
