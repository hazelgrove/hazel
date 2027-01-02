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

Code spans can wrap. Unmatched delimiters leave links in prose, and block
boundaries keep code spans within one block.

  $ cp README.md README.bak
  $ printf '%s\n' '`a' '[b](m)`' '``one `' '[x](hidden)' \
  >   '[ref]: hidden' 'two`` [y](visible)' '' '`open' \
  >   '' '[z](also-visible)`' '' '# `Intro' '[heading](after-heading)`' \
  >   '' '- `item' '- [next-item](after-item)`' > README.md
  $ ./check_docs.exe .
  README.md:6: broken link `visible` (`visible` does not exist)
  README.md:10: broken link `also-visible` (`also-visible` does not exist)
  README.md:13: broken link `after-heading` (`after-heading` does not exist)
  README.md:16: broken link `after-item` (`after-item` does not exist)
  Update the listed links, names or diagram to match the tree, then run `dune exec scripts/check_docs.exe`.
  [1]
  $ mv README.bak README.md

Escaped backticks and escaped comment openers do not hide live links.

  $ cp README.md README.bak
  $ printf '%s\n' 'Literal \<!-- [a](escaped-comment)' \
  >   'Real \\<!-- [b](in-comment) -->' \
  >   '\` [c](escaped-backticks) \`' \
  >   '\\` [d](in-code) `' > README.md
  $ ./check_docs.exe .
  README.md:1: broken link `escaped-comment` (`escaped-comment` does not exist)
  README.md:3: broken link `escaped-backticks` (`escaped-backticks` does not exist)
  Update the listed links, names or diagram to match the tree, then run `dune exec scripts/check_docs.exe`.
  [1]
  $ mv README.bak README.md

Multi-line code spans hide HTML comment openers and HTML anchor IDs.

  $ cp README.md README.bak
  $ printf '%s\n' 'An example: `text' 'marker <!--`' '' '[real](after-code-comment)' \
  >   '' 'example `text' '<a id="fake"></a>`' '' '[link](#fake)' > README.md
  $ ./check_docs.exe .
  README.md:4: broken link `after-code-comment` (`after-code-comment` does not exist)
  README.md:9: broken anchor `#fake` (heading not found in `README.md`)
  Update the listed links, names or diagram to match the tree, then run `dune exec scripts/check_docs.exe`.
  [1]
  $ printf '%s\n' '<a id = "spaced"></a>' "<a name = 'named'></a>" '' '[a](#spaced) [b](#named)' > README.md
  $ ./check_docs.exe .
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
Character references in destinations are decoded once, while escaped ampersands
stay literal.

  $ cp README.md README.bak
  $ touch 'x(1).md' 'x).md' 'x>.md' 'a&amp;b.md'
  $ printf '%s\n' '[inline](x\(1\).md) [close](x\).md) [angle](<x\).md>)' \
  >   '[entity](docs/topic&#46;md) [angle-ent](<docs/topic&#46;md>) [lit](a\&amp;b.md)' '' \
  >   '[ref]: x\(1\).md' '[angle]: <x\>.md>' '[ent]: docs/topic&#46;md' > README.md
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

Dangling symlinks are skipped while indexing and treated as missing targets.

  $ cp README.md README.bak
  $ ln -s nonexistent-target docs/.#overview.md
  $ ln -s nonexistent-target .github/dangling.md
  $ ./check_docs.exe .
  $ echo '[broken](.github/dangling.md#sec)' >> README.md
  $ ./check_docs.exe .
  README.md:3: broken link `.github/dangling.md#sec` (`.github/dangling.md` does not exist)
  Update the listed links, names or diagram to match the tree, then run `dune exec scripts/check_docs.exe`.
  [1]
  $ unlink docs/.#overview.md
  $ unlink .github/dangling.md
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

Library names starting with `graph` and hyphenated Mermaid IDs are preserved.

  $ cp docs/overview.md overview.md.bak
  $ mkdir src/graph_utils
  $ echo '(library (name graph_utils))' > src/graph_utils/dune
  $ sed '/flowchart LR/a\
  >   graph_utils
  > ' overview.md.bak > docs/overview.md
  $ echo '`src/graph_utils`' >> docs/overview.md
  $ ./check_docs.exe .
  $ sed '/flowchart LR/a\
  >   graph_utils\
  >   graph_ghost
  > ' overview.md.bak > docs/overview.md
  $ echo '`src/graph_utils`' >> docs/overview.md
  $ ./check_docs.exe .
  docs/overview.md:5: unknown library `graph_ghost` in dependency diagram
  Update the listed links, names or diagram to match the tree, then run `dune exec scripts/check_docs.exe`.
  [1]
  $ unlink src/graph_utils/dune
  $ rmdir src/graph_utils
  $ sed -e 's/util --> language/my-node["util"]\n  my-node --> language/' overview.md.bak > docs/overview.md
  $ ./check_docs.exe .
  $ cat > docs/overview.md <<'EOF'
  > # Overview
  > ```mermaid
  > flowchart LR
  >   util -->|uses| language --> slides["slides_a / slides_b"] --> web --> CLI
  > ```
  > Dirs: `src/util`, `src/language`, `src/slides_a`, `src/slides_b`, `src/web`,
  > `src/CLI`, `src/ppx_fuse_fun`.
  > Docs: [topic.md](topic.md).
  > EOF
  $ ./check_docs.exe .
  $ mv overview.md.bak docs/overview.md

A destination can start on the next line, and quoting preserves both targets
and diagnostic lines across inline and reference forms.

  $ cp README.md README.bak
  $ printf '%s\n' '[x](' 'a' ') [real](c)' '' '[y][z]' '' '[z]:' 'b' '' '[last](d' ')' > README.md
  $ ./check_docs.exe .
  README.md:1: broken link `a` (`a` does not exist)
  README.md:3: broken link `c` (`c` does not exist)
  README.md:7: broken link `b` (`b` does not exist)
  README.md:10: broken link `d` (`d` does not exist)
  Update the listed links, names or diagram to match the tree, then run `dune exec scripts/check_docs.exe`.
  [1]
  $ sed 's/^/> /; s/^> $/>/' README.md > README.quoted && mv README.quoted README.md
  $ ./check_docs.exe .
  README.md:1: broken link `a` (`a` does not exist)
  README.md:3: broken link `c` (`c` does not exist)
  README.md:7: broken link `b` (`b` does not exist)
  README.md:10: broken link `d` (`d` does not exist)
  Update the listed links, names or diagram to match the tree, then run `dune exec scripts/check_docs.exe`.
  [1]
  $ printf '%s\n' '> [reference][target]' '>' '> [target]:' '> README.md' > README.md
  $ ./check_docs.exe .
  $ printf '%s\n' '[ref]' '' "$(printf '[ref]: README.md\t"title"')" > README.md
  $ ./check_docs.exe .
  $ printf '%s\n' \
  >   '[ok](README.md "see [other](missing.md)") [real](after-title.md)' \
  >   '[ok](<README.md> '\''see [other](missing.md)'\'')' \
  >   '' '[r]: README.md "see [other](missing.md)"' > README.md
  $ ./check_docs.exe .
  README.md:1: broken link `after-title.md` (`after-title.md` does not exist)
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
  >   '```' '[after](h)' '' '- ```md' \
  >   '  [example](i)' '  ```' '' '[after-list-fence](j)' > README.md
  $ ./check_docs.exe .
  README.md:9: broken link `d` (`d` does not exist)
  README.md:13: broken link `e` (`e` does not exist)
  README.md:22: broken link `h` (`h` does not exist)
  README.md:28: broken link `j` (`j` does not exist)
  Update the listed links, names or diagram to match the tree, then run `dune exec scripts/check_docs.exe`.
  [1]
  $ printf '%s\n' '<!--' '> [x](quoted-in-comment)' '-->' '' '[after-comment](k)' > README.md
  $ ./check_docs.exe .
  README.md:5: broken link `k` (`k` does not exist)
  Update the listed links, names or diagram to match the tree, then run `dune exec scripts/check_docs.exe`.
  [1]
  $ printf '%s\n' 'hello <!-- a long comment that ends past col 30 -->' '- [after-long](l)' '' '<!-- a -->' '- [after-short](m)' > README.md
  $ ./check_docs.exe .
  README.md:2: broken link `l` (`l` does not exist)
  README.md:5: broken link `m` (`m` does not exist)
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
