Use the same binary syntax trees as Dune.

  $ re () { refmt --print binary > "$1.ml"; }
  $ check () { ocamldep -modules "$@" > deps && ./check_test_linkage.exe < deps; }

A helper can reach a test in a subdirectory.

  $ mkdir sub
  $ echo 'Helper.tests;' | re haz3ltest.re
  $ echo 'let tests = Test_A.tests;' | re helper.re
  $ echo 'let tests = [];' | re sub/Test_A.re
  $ check haz3ltest.re.ml helper.re.ml sub/Test_A.re.ml

A module used only by an interface is still an orphan.

  $ echo 'type t = int;' | re Orphan.re
  $ echo 'let tests: list(Orphan.t);' | refmt --interface=true --print binary > helper.rei.mli
  $ check haz3ltest.re.ml helper.re.ml helper.rei.mli sub/Test_A.re.ml Orphan.re.ml
  Test modules unreachable from haz3ltest.re (compiled but never run):
    Orphan.re
  Reference each from haz3ltest.re or a reachable suite (e.g. Test_Foo.tests), or delete it.
  [1]

A constructor with the same name as a module is not a dependency (F8).

  $ echo 'type probe_marker = | Test_Orphan_Probe;' | re haz3ltest.re
  $ echo 'let tests = [];' | re Test_Orphan_Probe.re
  $ check haz3ltest.re.ml Test_Orphan_Probe.re.ml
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
  $ check haz3ltest.re.ml sub/Test_A.re.ml Orphan.re.ml
  Test modules unreachable from haz3ltest.re (compiled but never run):
    Orphan.re
  Reference each from haz3ltest.re or a reachable suite (e.g. Test_Foo.tests), or delete it.
  [1]

Duplicate basenames are ambiguous under include_subdirs unqualified.

  $ cp sub/Test_A.re.ml Test_A.re.ml
  $ check haz3ltest.re.ml Test_A.re.ml sub/Test_A.re.ml
  Duplicate test module Test_A: Test_A.re and sub/Test_A.re
  [1]
