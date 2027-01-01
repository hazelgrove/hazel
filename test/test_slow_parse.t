Piping the formatted program to another command must leave diagnostics behind.

  $ printf 'let x = f y in\nx\n' | node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js format - 2>notes
  let x = f ⧖ y in
  x

Match just the CLI note and allow the parser's explanation to change while
keeping the excerpt on the same line.

  $ sed -n 's/^SLOW PARSE (cli, .* | head: /head: /p' notes
  head: let x = f y in\nx

A damaged editor in a current submission loads from its backup text. Keep
the diagnostic out of the grades on stdout, which are read as JSON. The
id is that of the Recursive Fibonacci exercise.

  $ cat > exercise.sexp <<'EOF'
  > ((cur_exercise 12f5e34d-d211-4332-91e2-815e9e183885)
  >  (exercise_data
  >   ((12f5e34d-d211-4332-91e2-815e9e183885
  >     (PCode
  >      ((editors
  >        ((YourImpl ((format 3) (zipper damaged) (backup_text "let x = 1 in x")))))
  >       (title t) (hidden_bugs ()) (prompt p)
  >       (point_distribution
  >        ((test_validation 1) (mutation_testing 1) (impl_grading 1)))
  >       (required 1) (module_name m) (syntax_tests ())
  >       (hidden_test_hints ())))))))
  > EOF
  $ node -e 'const fs = require("fs");
  > fs.writeFileSync("submission.json", JSON.stringify({
  >   format: 3, settings: "", explainThisModel: "", scratch: "", tutorial: "",
  >   documentation: "", configuration: "", log: "",
  >   exercise: fs.readFileSync("exercise.sexp", "utf8") }))'
  $ node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js grade-json submission.json >grades.json 2>notes
  $ node -e 'JSON.parse(require("fs").readFileSync("grades.json", "utf8"))'
  $ grep '^The saved editor' notes
  The saved editor is damaged. Restoring its program text.

The same backup cannot make a submission in a different format readable.

  $ sed 's/"format":3/"format":2/' submission.json > other.json
  $ node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js grade-json other.json >grades.json 2>notes
  [1]
  $ cat notes
  Cannot read this file. Expected Hazel export format 3.
  $ test ! -s grades.json
  $ sed 's/(format 3)/(format 2)/' submission.json > other.json
  $ node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js grade-report other.json >report 2>notes
  [1]
  $ cat notes
  Unsupported Hazel editor format 2 (expected 3)
  $ test ! -s report
