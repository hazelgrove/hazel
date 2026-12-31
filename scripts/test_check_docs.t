Only filenames matter. The empty modules have no values or constructors.
The overview need not list every source directory or document.

  $ mkdir -p docs src/util src/language/term src/web/www
  $ touch src/util/Id.re src/language/term/Exp.rei src/web/Page.re docs/other.md
  $ echo '(library (name language) (libraries util))' > src/language/dune
  $ echo '(library (name util))' > src/util/dune
  $ echo '(rule (copy ../main.bc.js hazel.js))' > src/web/www/dune
  $ cat > docs/topic.md <<'EOF'
  > # Topic Doc
  > ## Details (`foo`)
  > ## Café — Test
  > ## Repeat
  > ## Repeat-1
  > ## Repeat
  > EOF
  $ cat > CONTRIBUTING.md <<'EOF'
  > [Unicode](docs/topic.md#caf%C3%A9--test)
  > [topic details](docs/topic.md#details-foo) and
  > [second repeat](docs/topic.md#repeat%2D2).
  > Inline code `[broken](missing.md)` and fenced blocks are ignored.
  > ```md
  > [also broken](does-not-exist.md)
  > ```
  > EOF
  $ cat > docs/overview.md <<'EOF'
  > # Overview
  > | Directory | Library | Description |
  > |---|---|---|
  > | `src/language` | `language` | `Exp.t`, `Language.Exp`, `Id.mk`, `Page.Model` |
  > `term/`, `term/Exp.rei`, `Page.re`, `hazel.js`, `Exp*`, `update`, `Exp.Missing`
  > [topic](topic.md#details-foo) and [directory](../src/util/).
  > ```mermaid
  >   unknown --> wrong
  > ```
  > EOF
  $ ./check_docs.exe .

Check local links, including reference links and fragments on the same page.

  $ cat > README.md <<'EOF'
  > # Repo
  > Example `id="nope"`.
  > [gone](no-such-file.md)
  > [bad](docs/topic.md#no-such-heading)
  > [self](#nope)
  > [external](https://example.org/missing)
  > [another][ref]
  > EOF
  $ printf '\n[ref]: missing.md\n' >> README.md
  $ ./check_docs.exe .
  README.md:3: broken link no-such-file.md
  README.md:4: broken anchor docs/topic.md#no-such-heading in docs/topic.md
  README.md:5: broken anchor #nope in README.md
  README.md:9: broken link missing.md
  Update the links or names to match the tree and rerun dune exec scripts/check_docs.exe.
  [1]
  $ echo '# Repo' > README.md

The wrapper must contain the named module. Id exists only in util.

  $ echo '(library (name web) (libraries gone))' > src/web/dune
  $ cat >> docs/overview.md <<'EOF'
  > | Directory | Library | Description |
  > |---|---|---|
  > | `src/util` | `gone` | `Language.Id` |
  > `missing_dir/`
  > `Ghost.re`
  > `NoSuchModule.value`
  > `Language.Ghost`
  > `GhostPrefix*`
  > EOF
  $ ./check_docs.exe .
  docs/overview.md:12: unknown library `gone`
  docs/overview.md:12: unknown module `Language.Id`
  docs/overview.md:13: unknown directory `missing_dir/`
  docs/overview.md:14: unknown file `Ghost.re`
  docs/overview.md:15: unknown module `NoSuchModule.value`
  docs/overview.md:16: unknown module `Language.Ghost`
  docs/overview.md:17: unknown module `GhostPrefix*`
  Update the links or names to match the tree and rerun dune exec scripts/check_docs.exe.
  [1]
