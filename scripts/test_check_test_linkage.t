Use the same post-PPX binary syntax trees as Dune, named as Dune names them.

  $ re () { refmt --print binary > "$1.tmp" && ./show_ppx.exe -dump-ast --impl "$1.tmp" -o "$1.pp.ml"; }
  $ check_from () { runners="$1"; shift; ocamldep -modules "$@" > deps && ./check_test_linkage.exe $runners < deps; }
  $ check () { check_from haz3ltest "$@"; }

A helper can reach a test in a subdirectory.

  $ mkdir sub
  $ echo 'Helper.tests;' | re haz3ltest.re
  $ echo 'let tests = Test_A.tests;' | re helper.re
  $ echo 'let tests = [];' | re sub/Test_A.re
  $ check haz3ltest.re.pp.ml helper.re.pp.ml sub/Test_A.re.pp.ml

A module used only by an interface is still an orphan.

  $ echo 'type t = int;' | re Orphan.re
  $ echo 'let tests: list(Orphan.t);' | refmt --interface=true --print binary > helper.rei.pp.mli
  $ check haz3ltest.re.pp.ml helper.re.pp.ml helper.rei.pp.mli sub/Test_A.re.pp.ml Orphan.re.pp.ml
  Test modules unreachable from haz3ltest.re (compiled but never run):
    Orphan.re
  Reference each from haz3ltest.re or a reachable suite (e.g. Test_Foo.tests), or delete it.
  [1]

A constructor with the same name as a module is not a dependency (F8).

  $ echo 'type probe_marker = | Test_Orphan_Probe;' | re haz3ltest.re
  $ echo 'let tests = [];' | re Test_Orphan_Probe.re
  $ check haz3ltest.re.pp.ml Test_Orphan_Probe.re.pp.ml
  Test modules unreachable from haz3ltest.re (compiled but never run):
    Test_Orphan_Probe.re
  Reference each from haz3ltest.re or a reachable suite (e.g. Test_Foo.tests), or delete it.
  [1]

Ignore references in comments and strings, but keep the code after them.

  $ re haz3ltest.re <<'EOF'
  > // Orphan.tests; /*
  > /* outer /* nested */ Orphan.tests; */
  > /* "*/" Orphan.tests; */
  > /* {|*/|} Orphan.tests; */
  > "http://Orphan.tests";
  > {|Orphan.tests|};
  > /* "/*" */ Test_A.tests;
  > EOF
  $ check haz3ltest.re.pp.ml sub/Test_A.re.pp.ml Orphan.re.pp.ml
  Test modules unreachable from haz3ltest.re (compiled but never run):
    Orphan.re
  Reference each from haz3ltest.re or a reachable suite (e.g. Test_Foo.tests), or delete it.
  [1]

A module has to be reachable from one of the runners, not from each, and every
runner has to exist.

  $ echo 'Helper.tests;' | re haz3ltest.re
  $ echo 'Orphan.tests;' | re perf_budgets.re
  $ check_from "haz3ltest perf_budgets" haz3ltest.re.pp.ml perf_budgets.re.pp.ml helper.re.pp.ml sub/Test_A.re.pp.ml Orphan.re.pp.ml
  $ check_from "haz3ltest perf_budgets" haz3ltest.re.pp.ml perf_budgets.re.pp.ml helper.re.pp.ml sub/Test_A.re.pp.ml Orphan.re.pp.ml Test_Orphan_Probe.re.pp.ml
  Test modules unreachable from haz3ltest.re or perf_budgets.re (compiled but never run):
    Test_Orphan_Probe.re
  Reference each from haz3ltest.re or perf_budgets.re or a reachable suite (e.g. Test_Foo.tests), or delete it.
  [1]
  $ check_from "haz3ltest perf_budgets" haz3ltest.re.pp.ml helper.re.pp.ml sub/Test_A.re.pp.ml
  Missing test runner perf_budgets.re
  [1]

Duplicate basenames are ambiguous under include_subdirs unqualified.

  $ cp sub/Test_A.re.pp.ml Test_A.re.pp.ml
  $ check haz3ltest.re.pp.ml Test_A.re.pp.ml sub/Test_A.re.pp.ml
  Duplicate test module Test_A: Test_A.re and sub/Test_A.re
  [1]

A reference that only exists after PPX expansion links its helper, while an
unreferenced file is still reported.

  $ echo '[@deriving show] type t = int;' | re Shown.re
  $ echo 'let s = [%show: Shown.t](1);' | re haz3ltest.re
  $ check haz3ltest.re.pp.ml Shown.re.pp.ml Orphan.re.pp.ml
  Test modules unreachable from haz3ltest.re (compiled but never run):
    Orphan.re
  Reference each from haz3ltest.re or a reachable suite (e.g. Test_Foo.tests), or delete it.
  [1]

Without expansion, ocamldep misses that reference.

  $ echo 'let s = [%show: Shown.t](1);' | refmt --print binary > unexpanded.ml
  $ ocamldep -modules unexpanded.ml
  unexpanded.ml:

Plain OCaml sources keep their extension when reported.

  $ echo 'let x = 1' > plain.ml
  $ ./show_ppx.exe -dump-ast --impl plain.ml -o plain.pp.ml
  $ check haz3ltest.re.pp.ml Shown.re.pp.ml plain.pp.ml
  Test modules unreachable from haz3ltest.re (compiled but never run):
    plain.ml
  Reference each from haz3ltest.re or a reachable suite (e.g. Test_Foo.tests), or delete it.
  [1]
