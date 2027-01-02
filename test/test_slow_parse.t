Piping the formatted program to another command must leave diagnostics behind.

  $ printf 'let x = f y in\nx\n' | node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js format - 2>notes
  let x = f ⧖ y in
  x

Match just the CLI note and allow the parser's explanation to change while
keeping the excerpt on the same line.

  $ sed -n 's/^SLOW PARSE (cli, .* | head: /head: /p' notes
  head: let x = f y in\nx

A submission saved by an older Hazel loads from its backup text. The warning
must stay out of the grades on stdout, which are read as JSON. The id is that
of the Recursive Fibonacci exercise, and "stale" no longer decodes as a zipper.

  $ cat > exercise.sexp <<'EOF'
  > ((cur_exercise 12f5e34d-d211-4332-91e2-815e9e183885)
  >  (exercise_data
  >   ((12f5e34d-d211-4332-91e2-815e9e183885
  >     (PCode
  >      ((editors
  >        ((YourImpl ((zipper stale) (backup_text "let x = 1 in x")))))
  >       (title t) (hidden_bugs ()) (prompt p)
  >       (point_distribution
  >        ((test_validation 1) (mutation_testing 1) (impl_grading 1)))
  >       (required 1) (module_name m) (syntax_tests ())
  >       (hidden_test_hints ())))))))
  > EOF
  $ node -e 'const fs = require("fs");
  > fs.writeFileSync("submission.json", JSON.stringify({
  >   settings: "", explainThisModel: "", scratch: "", tutorial: "",
  >   documentation: "", log: "",
  >   exercise: fs.readFileSync("exercise.sexp", "utf8") }))'
  $ node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js grade-json submission.json >grades.json 2>notes
  $ node -e 'const [fib] = JSON.parse(require("fs").readFileSync("grades.json", "utf8")); require("assert").deepStrictEqual(fib.report.overall, [1, 3])'
  $ grep '^Warning' notes
  Warning: using backup text! Serialization may be for an older version of Hazel.

The bundled theorem is read from reverse-reverse.hzt. Both report formats
must keep parser notes off stdout.

  $ node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js grade-json cli/theorem_submission.json 2>notes || { cat notes; exit 1; }
  [
    {
      "name": "Reverse! Reverse!",
      "report": {
        "summary": "Theorem: manual grading required (10 points possible)\n",
        "overall": [ 0.0, 10.0 ]
      }
    }
  ]

  $ node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js grade-report cli/theorem_submission.json >report 2>notes || { cat notes; exit 1; }
  $ diff -u cli/grade_report.expected report

A failing site can also have a call that ran out of steps.

  $ echo 'let f = fun x -> if x == 0 then f(x) else x in let _ = map([0,1], fun n -> test f(n) == 2 end) in test true end' > mixed.hz
  $ node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js test mixed.hz > report 2>&1
  [124]
  $ grep FAIL report
  FAIL / TIMEOUT [line 1]: test f(n) == 2 end
