Use the parsed binding, including the pattern of an and-clause. Neither
attributes inside comments nor examples inside strings should count.

  $ cat > A.re <<'RE'
  > /* [@keep] */
  > let example = {|[@for_tests]|};
  > [@keep "by hand"]
  > let rec f = x => f(x)
  > and [@for_tests] g = x => x;
  > module Inner = {
  >   [@keep "   "]
  >   let empty: int = 0;
  >   [@keep]
  >   let missing = 1;
  >   [@for_tests "unused"]
  >   let extra = 1;
  > };
  > [@keep "pending #123"] let next = 1;
  > [@keep "https://github.com/hazelgrove/hazel/pull/42"] let linked = 2;
  > RE
  $ echo '[@keep "reason"] let f: int;' > A.rei
  $ echo 'let[@keep "debug"] x = 1' > B.ml
  $ ./dead_code_marks.exe A.re A.rei B.ml | tr '\t' ' '
  A.re 4 f keep
  A.re 5 g for_tests
  A.re 8 empty bad_keep
  A.re 10 missing bad_keep
  A.re 12 extra bad_for_tests
  A.re 14 next pr_keep
  A.re 15 linked pr_keep
  A.rei 1 f misplaced
  B.ml 1 x keep
