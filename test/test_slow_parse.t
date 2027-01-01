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
  >        ((YourImpl ((format 7) (zipper damaged) (backup_text "let x = 1 in x")))))
  >       (title t) (hidden_bugs ()) (prompt p)
  >       (point_distribution
  >        ((test_validation 1) (mutation_testing 1) (impl_grading 1)))
  >       (required 1) (module_name m) (syntax_tests ())
  >       (hidden_test_hints ())))))))
  > EOF
  $ node -e 'const fs = require("fs");
  > const exercise = fs.readFileSync("exercise.sexp", "utf8");
  > const data = {settings: "", explainThisModel: "", scratch: "", tutorial: "",
  >   documentation: "", configuration: "", log: "", exercise};
  > const write = (name, value) => fs.writeFileSync(name, JSON.stringify(value));
  > write("old.json", data);
  > write("wrong.json", {...data, format: 6});
  > write("old-exercise.json", {...data, format: 7});
  > const submission = answers => ({format: 7, ...data,
  >   exercise: "((format 7)(data " + answers + "))"});
  > write("submission.json", submission(exercise));
  > const bad = "(2f0137e3-672e-47f8-8493-5a593e1959c3 (PDerivation ()))";
  > const append = entry => submission(exercise.trimEnd().slice(0, -3) + entry + ")))");
  > write("mixed.json", append(bad));
  > const self = "(Node (Just ((starter ()) (rule ()))) ((Node (Abbr (0)) ())))";
  > write("self.json", append("(2f0137e3-672e-47f8-8493-5a593e1959c3 (PDerivation ((trees (" + self + ")))))"));
  > const dup = "(12f5e34d-d211-4332-91e2-815e9e183885 (PCode ((editors ()))))";
  > write("dup.json", append(dup))'
  $ node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js grade-json submission.json >grades.json 2>notes
  $ node -p 'require("./grades.json")[0].report.overall.join("/")'
  0/4
  $ grep '^The saved editor' notes
  The saved editor is damaged. Restoring its program text.

Neither grader may issue a partial grade when a later exercise is unreadable.
The first answer would warn on evaluation, so only the refusal should appear.

  $ node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js grade-json mixed.json >partial
  Could not read exercise Evaluation Derivation.
  [1]
  $ test ! -s partial
  $ echo unchanged > result
  $ node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js grade-report mixed.json --output result
  Could not read exercise Evaluation Derivation.
  [1]
  $ cat result
  unchanged

The first tree has no earlier deduction to refer to. Reject the reference
before the first answer runs, even though the derivation record parses.

  $ node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js grade-json self.json >partial
  Could not read exercise Evaluation Derivation.
  [1]
  $ test ! -s partial

Both grading commands must refuse old formats before opening the output.

  $ echo untouched > report
  $ node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js grade-json old.json --output report
  This file was exported by a different version of Hazel and can't be imported.
  [1]
  $ node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js grade-report wrong.json --output report
  This file was exported by a different version of Hazel and can't be imported.
  [1]
  $ node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js grade-json old-exercise.json --output report
  This file was exported by a different version of Hazel and can't be imported.
  [1]
  $ cat report
  untouched

A readable backup cannot substitute for an editor saved in a different format.

  $ sed 's/YourImpl ((format 7)/YourImpl ((format 6)/' submission.json > other.json
  $ node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js grade-report other.json --output report
  Unsupported Hazel editor format 6 (expected 7)
  [1]
  $ cat report
  untouched

A repeated exercise must be refused before grading any section.

  $ node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js grade-json dup.json >partial
  Duplicate exercise Recursive Fibonacci.
  [1]
  $ test ! -s partial
  $ node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js grade-report dup.json --output report
  Duplicate exercise Recursive Fibonacci.
  [1]
  $ cat report
  untouched
