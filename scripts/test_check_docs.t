Build a small valid repository fixture and verify check_docs passes on it.

  $ mkdir -p docs src/util src/language/term src/slides_a src/slides_b src/web/www src/CLI src/ppx_fuse_fun

  $ cat > src/util/dune <<'EOF'
  > (library (name util) (libraries core ext_dep))
  > EOF
  $ cat > src/util/Id.re <<'EOF'
  > type t = int;
  > let mk = () => 0;
  > EOF

  $ cat > src/language/dune <<'EOF'
  > (library (name language) (libraries core util))
  > EOF
  $ cat > src/language/term/TermBase.re <<'EOF'
  > module Exp = {
  >   type t = | Var(string) | Insert;
  > };
  > EOF
  $ cat > src/language/term/Exp.re <<'EOF'
  > include TermBase.Exp;
  > EOF
  $ cat > src/language/Evaluator.re <<'EOF'
  > let evaluate = e => e;
  > EOF
  $ cat > src/language/ConstructorMap.re <<'EOF'
  > type t = int;
  > EOF

  $ cat > src/slides_a/dune <<'EOF'
  > (library (name slides_a) (libraries core language))
  > EOF
  $ cat > src/slides_b/dune <<'EOF'
  > (library (name slides_b) (libraries core language))
  > EOF

  $ cat > src/web/dune <<'EOF'
  > (library (name web) (libraries core util language slides_a slides_b))
  > (executable (name main) (libraries web))
  > EOF
  $ cat > src/web/Page.re <<'EOF'
  > module Model = { type t = int; };
  > module Update = { let update = x => x; };
  > module View = { let view = x => x; };
  > EOF
  $ cat > src/web/www/dune <<'EOF'
  > (rule (copy ../main.bc.js hazel.js))
  > EOF

  $ cat > src/CLI/dune <<'EOF'
  > (executable (name cli) (libraries core language web))
  > EOF

  $ cat > src/ppx_fuse_fun/dune <<'EOF'
  > (library (name ppx_fuse_fun) (kind ppx_rewriter) (libraries ppxlib))
  > EOF

  $ cat > docs/topic.md <<'EOF'
  > # Topic Doc
  > ## Details (`foo`)
  > ## Repeat
  > ## Repeat-1
  > ## Repeat
  > Other
  > -----
  > ## MakeTerm (concrete → abstract)
  > ## **École** `foo_bar`
  > EOF

  $ cat > CONTRIBUTING.md <<'EOF'
  > # Contributing
  > See [the overview](docs/overview.md) and
  > [topic details](docs/topic.md#details-foo) and
  > [second repeat](docs/topic.md#repeat%2D2).
  > [line](src/util/Id.re#L1)
  > [underlined](docs/topic.md#other)
  > [arrow](docs/topic.md#maketerm-concrete--abstract)
  > [accent](docs/topic.md#%C3%A9cole-foo_bar)
  > Inline code `[broken](missing.md)` and fenced blocks are ignored:
  > ```md
  > [also broken](does-not-exist.md)
  > ```
  > EOF

  $ cat > README.md <<'EOF'
  > # Repo
  > See [contributing](CONTRIBUTING.md#contributing).
  > EOF

  $ cat > docs/overview.md <<'EOF'
  > # Overview
  > ```mermaid
  > flowchart LR
  >   util --> language
  >   language --> slides["slides_a / slides_b"]
  >   language --> web
  >   slides --> web
  >   web --> CLI
  > ```
  > Dirs: `src/util`, `src/language`, `src/slides_a`, `src/slides_b`, `src/web`,
  > `src/CLI`, `src/ppx_fuse_fun`, `term/`, `www/`.
  > Names: `Id.mk`, `Exp.t`, `Language.Evaluator`, `Evaluator.evaluate`,
  > `Constructor*`, `Insert`, `Model`, `Update`, `View`, `update`,
  > `term/TermBase.re`, `Page.re`, `hazel.js`, `ext_dep`, `main`, `cli`,
  > `ppx_fuse_fun`.
  > Docs: [topic.md](topic.md#details-foo), [CLI](../src/CLI/).
  > EOF

A valid repository passes silently.

  $ ./check_docs.exe .

Code spans can wrap. Unmatched delimiters leave links in prose.

  $ cp README.md README.bak
  $ printf '%s\n' '`a' '[b](m)`' '``one `' '[x](hidden)' \
  >   '[ref]: hidden' 'two`` [y](visible)' '' '`open' \
  >   '' '[z](also-visible)`' > README.md
  $ ./check_docs.exe .
  README.md:6: broken link `visible` (`visible` does not exist)
  README.md:10: broken link `also-visible` (`also-visible` does not exist)
  Update the listed links, names or diagram to match the tree, then run `dune exec scripts/check_docs.exe`.
  [1]
  $ mv README.bak README.md

A query is not part of a filename. A network-path reference is external.

  $ cp README.md README.bak
  $ cat >> README.md <<'EOF'
  > [raw](docs/topic.md?raw=1#details-foo)
  > [self](?plain=1#repo)
  > [site](//hazel.org/)
  > EOF
  $ ./check_docs.exe .
  $ echo '[bad](docs/topic.md?plain=1#gone)' >> README.md
  $ ./check_docs.exe .
  README.md:6: broken anchor `docs/topic.md?plain=1#gone` (`#gone` not found in `docs/topic.md`)
  Update the listed links, names or diagram to match the tree, then run `dune exec scripts/check_docs.exe`.
  [1]
  $ mv README.bak README.md

Escaped punctuation is literal, including an unmatched closing parenthesis.

  $ cp README.md README.bak
  $ touch 'x(1).md' 'x).md' 'x>.md'
  $ printf '%s\n' '[inline](x\(1\).md) [close](x\).md) [angle](<x\).md>)' '' '[ref]: x\(1\).md' '[angle]: <x\>.md>' > README.md
  $ ./check_docs.exe .
  $ mv README.bak README.md

Explicit links can enter directories skipped by discovery, with exact case.

  $ cp README.md README.bak
  $ mkdir -p .github/workflows
  $ touch .github/workflows/ci.yml
  $ echo '[workflow](.github/workflows/ci.yml)' >> README.md
  $ ./check_docs.exe .
  $ echo '[wrong case](.github/workflows/CI.yml)' >> README.md
  $ ./check_docs.exe .
  README.md:4: broken link `.github/workflows/CI.yml` (`.github/workflows/CI.yml` does not exist)
  Update the listed links, names or diagram to match the tree, then run `dune exec scripts/check_docs.exe`.
  [1]
  $ mv README.bak README.md

A footnote contains prose and may itself have links.

  $ cp README.md README.bak
  $ printf '%s\n' 'See note[^1].' '' '[^1]: Note [gone](missing.md).' '' \
  >   '[ref]: absent.md' > README.md
  $ ./check_docs.exe .
  README.md:3: broken link `missing.md` (`missing.md` does not exist)
  README.md:5: broken link `absent.md` (`absent.md` does not exist)
  Update the listed links, names or diagram to match the tree, then run `dune exec scripts/check_docs.exe`.
  [1]
  $ mv README.bak README.md

Libraries without internal dependencies or users can stand alone.

  $ cp docs/overview.md overview.md.bak
  $ mkdir src/solo
  $ echo '(library (name solo))' > src/solo/dune
  $ sed '/flowchart LR/a\
  >   solo
  > ' overview.md.bak > docs/overview.md
  $ echo '`src/solo`' >> docs/overview.md
  $ ./check_docs.exe .
  $ sed '/flowchart LR/a\
  >   node["solo"]\
  >   ghost
  > ' overview.md.bak > docs/overview.md
  $ echo '`src/solo`' >> docs/overview.md
  $ ./check_docs.exe .
  docs/overview.md:5: unknown library `ghost` in dependency diagram
  Update the listed links, names or diagram to match the tree, then run `dune exec scripts/check_docs.exe`.
  [1]
  $ mv overview.md.bak docs/overview.md
  $ unlink src/solo/dune
  $ rmdir src/solo

A destination can start on the next line. Report the line that introduced it.

  $ cp README.md README.bak
  $ printf '%s\n' '[x](' 'a' ') [real](c)' '' '[y][z]' '' '[z]:' 'b' '' '[last](d' ')' > README.md
  $ ./check_docs.exe .
  README.md:1: broken link `a` (`a` does not exist)
  README.md:3: broken link `c` (`c` does not exist)
  README.md:7: broken link `b` (`b` does not exist)
  README.md:10: broken link `d` (`d` does not exist)
  Update the listed links, names or diagram to match the tree, then run `dune exec scripts/check_docs.exe`.
  [1]
  $ mv README.bak README.md

An apparent binding in a quoted Reason string is not a declaration.

  $ cp docs/overview.md overview.md.bak
  $ echo 'let msg = {id1| let phantom = 2; |id1};' >> src/language/Evaluator.re
  $ echo '`Evaluator.phantom`' >> docs/overview.md
  $ ./check_docs.exe .
  docs/overview.md:17: `phantom` in `Evaluator.phantom` not found in `Evaluator`
  Update the listed links, names or diagram to match the tree, then run `dune exec scripts/check_docs.exe`.
  [1]
  $ mv overview.md.bak docs/overview.md

Code and comments can contain examples. Quoted prose and list text still count.

  $ cp README.md README.bak
  $ printf '%s\n' '> ```md' '> [x](a)' '> ```' '' \
  >   '    [x](b)' '' '<!-- [x](c) -->' '' \
  >   '> [x](d)' '' '- list' '' \
  >   '    [x](e)' '' '<!--' '[x](f)' \
  >   '-->' '' '```' '> [x](g)' \
  >   '```' '[after](h)' > README.md
  $ ./check_docs.exe .
  README.md:9: broken link `d` (`d` does not exist)
  README.md:13: broken link `e` (`e` does not exist)
  README.md:22: broken link `h` (`h` does not exist)
  Update the listed links, names or diagram to match the tree, then run `dune exec scripts/check_docs.exe`.
  [1]
  $ mv README.bak README.md

The first Mermaid block is the library diagram. Longer fences can
contain shorter ones, including Markdown examples and backticked names.

  $ cp docs/overview.md overview.md.bak
  $ cat >> docs/overview.md <<'EOF'
  > ~~~~md
  > ~~~
  > [example](no-such-file.md) `NoSuchModule`
  > ~~~~
  > ```mermaid
  > flowchart LR
  >   other --> chart
  > ```
  > EOF
  $ ./check_docs.exe .
  $ mv overview.md.bak docs/overview.md

A broken relative link and a broken heading anchor are reported with file and line.

  $ cat > README.md <<'EOF'
  > # Repo
  > Example `id="nope"`.
  > Broken file: [gone](no-such-file.md).
  > Broken anchor: [bad](docs/topic.md#no-such-heading).
  > Same-file bad anchor: [self](#nope).
  > EOF
  $ ./check_docs.exe .
  README.md:3: broken link `no-such-file.md` (`no-such-file.md` does not exist)
  README.md:4: broken anchor `docs/topic.md#no-such-heading` (`#no-such-heading` not found in `docs/topic.md`)
  README.md:5: broken anchor `#nope` (heading not found in `README.md`)
  Update the listed links, names or diagram to match the tree, then run `dune exec scripts/check_docs.exe`.
  [1]

Restore README.md.

  $ cat > README.md <<'EOF'
  > # Repo
  > See [contributing](CONTRIBUTING.md#contributing).
  > EOF

Wrong names in docs/overview.md are caught with exact line numbers: missing
directory, file, module, member, library-qualified module, glob, and lowercase
function name.

  $ cp docs/overview.md overview.md.bak
  $ cat >> docs/overview.md <<'EOF'
  > Bad dir: `missing_dir/`.
  > Bad file: `Ghost.re`.
  > Bad module: `NoSuchModule`.
  > Bad member: `Evaluator.no_such_fn`.
  > Bad lib module: `Language.Ghost`.
  > Bad glob: `GhostPrefix*`.
  > Bad name: `no_such_lower_fn`.
  > EOF
  $ ./check_docs.exe .
  docs/overview.md:17: directory `missing_dir/` does not exist
  docs/overview.md:18: file `Ghost.re` does not exist
  docs/overview.md:19: module or constructor `NoSuchModule` not found in src/
  docs/overview.md:20: `no_such_fn` in `Evaluator.no_such_fn` not found in `Evaluator`
  docs/overview.md:21: module `Ghost` in `Language.Ghost` not found in `src/language`
  docs/overview.md:22: no module in src/ matches `GhostPrefix*`
  docs/overview.md:23: name `no_such_lower_fn` not found in src/
  Update the listed links, names or diagram to match the tree, then run `dune exec scripts/check_docs.exe`.
  [1]
  $ mv overview.md.bak docs/overview.md

An unmentioned top-level src/ directory and an unlinked file in docs/ are caught.

  $ mkdir src/extra
  $ echo "# Extra" > docs/unlinked.md
  $ ./check_docs.exe .
  docs/overview.md:1: add `src/extra` to the Libraries table
  docs/overview.md:1: link `docs/unlinked.md` from Topic docs
  Update the listed links, names or diagram to match the tree, then run `dune exec scripts/check_docs.exe`.
  [1]
  $ rmdir src/extra
  $ unlink docs/unlinked.md

A wrong arrow, reversed arrow, and unknown library in the diagram are caught
with their line numbers.

  $ cp docs/overview.md overview.md.bak
  $ cat > docs/overview.md <<'EOF'
  > # Overview
  > ```mermaid
  > flowchart LR
  >   util --> language
  >   language --> slides["slides_a / slides_b"]
  >   language --> web
  >   slides --> web
  >   CLI --> web
  >   util --> slides
  >   util --> bogus
  > ```
  > Dirs: `src/util`, `src/language`, `src/slides_a`, `src/slides_b`, `src/web`,
  > `src/CLI`, `src/ppx_fuse_fun`.
  > Docs: [topic.md](topic.md).
  > EOF
  $ ./check_docs.exe .
  docs/overview.md:8: `web` does not depend on `CLI` in `src/web/dune`
  docs/overview.md:9: `slides_a` does not depend on `util` in `src/slides_a/dune`
  docs/overview.md:9: `slides_b` does not depend on `util` in `src/slides_b/dune`
  docs/overview.md:10: unknown library `bogus` in dependency diagram
  docs/overview.md:2: dependency `language --> CLI` (from `src/CLI/dune`) is missing from dependency diagram
  docs/overview.md:2: dependency `web --> CLI` (from `src/CLI/dune`) is missing from dependency diagram
  Update the listed links, names or diagram to match the tree, then run `dune exec scripts/check_docs.exe`.
  [1]

A missing non-transitive dependency in the diagram is caught (whereas a
transitively-implied dune edge such as util --> web or language --> CLI is
allowed to be omitted, as in the valid fixture above).

  $ cat > docs/overview.md <<'EOF'
  > # Overview
  > ```mermaid
  > flowchart LR
  >   util --> language
  >   language --> slides["slides_a / slides_b"]
  >   language --> web
  >   web --> CLI
  > ```
  > Dirs: `src/util`, `src/language`, `src/slides_a`, `src/slides_b`, `src/web`,
  > `src/CLI`, `src/ppx_fuse_fun`.
  > Docs: [topic.md](topic.md).
  > EOF
  $ ./check_docs.exe .
  docs/overview.md:2: dependency `slides_a --> web` (from `src/web/dune`) is missing from dependency diagram
  docs/overview.md:2: dependency `slides_b --> web` (from `src/web/dune`) is missing from dependency diagram
  Update the listed links, names or diagram to match the tree, then run `dune exec scripts/check_docs.exe`.
  [1]

Restore and confirm passing again.

  $ mv overview.md.bak docs/overview.md
  $ ./check_docs.exe .

Wrapped destinations in quotes exclude the quote markers.

  $ cp README.md README.bak
  $ printf '%s\n' '> [inline](' '> missing.md' '> )' '' '> [ref]' '>' '> [ref]:' '> README.md' > README.md
  $ ./check_docs.exe .
  README.md:1: broken link `missing.md` (`missing.md` does not exist)
  Update the listed links, names or diagram to match the tree, then run `dune exec scripts/check_docs.exe`.
  [1]
  $ mv README.bak README.md

Spaces and tabs both separate a reference destination from its title.

  $ cp README.md README.bak
  $ printf '[ref]\n\n[ref]: README.md\t"title"\n' > README.md
  $ ./check_docs.exe .
  $ mv README.bak README.md

An escaped backtick cannot open a span. Two backslashes escape each other.

  $ cp README.md README.bak
  $ printf '%s\n' '\` [live](bad.md) \`' '' '\\`[example](hidden.md)`' > README.md
  $ ./check_docs.exe .
  README.md:1: broken link `bad.md` (`bad.md` does not exist)
  Update the listed links, names or diagram to match the tree, then run `dune exec scripts/check_docs.exe`.
  [1]
  $ mv README.bak README.md

Wrapping or quoting a link preserves its target and the line of the opener.

  $ cp README.md README.bak
  $ for prefix in '' '> '; do
  >   for wrap in '' yes; do
  >     for start in '[x](' '[x]:'; do
  >       case "$start" in
  >         '[x](') end=')' ;;
  >         '[x]:') end='' ;;
  >       esac
  >       {
  >         printf '%s%s\n%s\n' "$prefix" '[x]' "$prefix"
  >         printf '%s%s' "$prefix" "$start"
  >         if test -n "$wrap"; then printf '\n%s' "$prefix"; fi
  >         printf 'missing.md%s\n' "$end"
  >       } > README.md
  >       if ./check_docs.exe . > diagnostics 2>&1; then exit 1; fi
  >       grep -Fq 'README.md:3: broken link `missing.md`' diagnostics || exit 1
  >     done
  >   done
  > done
  $ mv README.bak README.md

Only whole keywords introduce the graph. Nodes can share their prefixes.

  $ mkdir -p names/src/libs names/docs
  $ echo '(library (name graph_utils)) (library (name flowchart_view) (libraries graph_utils))' > names/src/libs/dune
  $ printf '%s\n' '`src/libs`' '```mermaid' 'graph LR' 'graph_utils --> flowchart_view' 'flowchart_ghost' '```' > names/docs/overview.md
  $ ./check_docs.exe names
  docs/overview.md:5: unknown library `flowchart_ghost` in dependency diagram
  Update the listed links, names or diagram to match the tree, then run `dune exec scripts/check_docs.exe`.
  [1]

Mermaid node IDs may contain hyphens even when library names do not.

  $ mkdir -p labelled/src/libs labelled/docs
  $ echo '(library (name base)) (library (name app) (libraries base))' > labelled/src/libs/dune
  $ printf '%s\n' '`src/libs`' '```mermaid' 'flowchart LR' 'my-node["base"]' 'my-node --> app' '```' > labelled/docs/overview.md
  $ ./check_docs.exe labelled

A list item can start with a fence. Backticks cannot pair across items.

  $ cp README.md README.bak
  $ printf '%s\n' '- ~~~md' '  [example](example.md)' '  ~~~' '' '[real](bad.md)' '' '- `one' '- [real](other.md) `two' > README.md
  $ ./check_docs.exe .
  README.md:5: broken link `bad.md` (`bad.md` does not exist)
  README.md:8: broken link `other.md` (`other.md` does not exist)
  Update the listed links, names or diagram to match the tree, then run `dune exec scripts/check_docs.exe`.
  [1]
  $ mv README.bak README.md

Indented code can follow either heading form without an intervening blank line.

  $ cp README.md README.bak
  $ printf '%s\n' '# Heading' '    [code](example.md)' '' 'Other' '-----' '    [code](second.md)' '' 'paragraph' '    [real](bad.md)' > README.md
  $ ./check_docs.exe .
  README.md:9: broken link `bad.md` (`bad.md` does not exist)
  Update the listed links, names or diagram to match the tree, then run `dune exec scripts/check_docs.exe`.
  [1]
  $ mv README.bak README.md

HTML inside a wrapped span supplies neither a comment opener nor an anchor.

  $ cp README.md README.bak
  $ printf '%s\n' 'Example `text' 'marker <!--`' '' '[real](bad.md)' '' 'Example `text' '<a id="fake"></a>`' '' '[link](#fake)' '' 'Text <!-- ` [hidden](ignore.md)' 'end --> [live](other.md)' > README.md
  $ ./check_docs.exe .
  README.md:4: broken link `bad.md` (`bad.md` does not exist)
  README.md:9: broken anchor `#fake` (heading not found in `README.md`)
  README.md:12: broken link `other.md` (`other.md` does not exist)
  Update the listed links, names or diagram to match the tree, then run `dune exec scripts/check_docs.exe`.
  [1]
  $ mv README.bak README.md

A virtual library is a dependency of its implementation, even without a
libraries field. Both ends of the arrow already occur in the diagram.

  $ echo '(library (name slides_a) (implements slides_b))' > src/slides_a/dune
  $ ./check_docs.exe .
  docs/overview.md:5: `slides_a` does not depend on `language` in `src/slides_a/dune`
  docs/overview.md:2: dependency `slides_b --> slides_a` (from `src/slides_a/dune`) is missing from dependency diagram
  Update the listed links, names or diagram to match the tree, then run `dune exec scripts/check_docs.exe`.
  [1]

For the three ordered vertices a, b, c, vary both edges of the potential
detour. Omitting a --> c is valid exactly when both steps are present.

  $ mkdir -p graph/src/libs graph/docs
  $ for ab in '' a; do
  >   for bc in '' b; do
  >     echo "(library (name a))
  >     (library (name b) (libraries $ab))
  >     (library (name c) (libraries a $bc))" > graph/src/libs/dune
  >     {
  >       echo '`src/libs`'
  >       echo '```mermaid'
  >       echo 'flowchart LR'
  >       echo a; echo b; echo c
  >       if test -n "$ab"; then echo 'a --> b'; fi
  >       if test -n "$bc"; then echo 'b --> c'; fi
  >     } > graph/prefix
  >     { cat graph/prefix; echo 'a --> c'; echo '```'; } > graph/docs/overview.md
  >     ./check_docs.exe graph || exit 1
  >     { cat graph/prefix; echo '```'; } > graph/docs/overview.md
  >     if ./check_docs.exe graph > diagnostics 2>&1; then
  >       echo "accepted [$ab$bc]"
  >     else
  >       grep -q 'dependency `a --> c` .* is missing' diagnostics || exit 1
  >       echo "rejected [$ab$bc]"
  >     fi
  >   done
  > done
  rejected []
  rejected [b]
  rejected [a]
  accepted [ab]
