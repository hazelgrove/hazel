Piping the formatted program to another command must leave diagnostics behind.

  $ printf 'let x = f y in\nx\n' | node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js format - 2>notes
  let x = f ⧖ y in
  x

Match just the CLI note and allow the parser's explanation to change while
keeping the excerpt on the same line.

  $ sed -n 's/^SLOW PARSE (cli, .* | head: /head: /p' notes
  head: let x = f y in\nx

A current submission with a stale zipper loads from its backup text. The warning
must stay out of the grades on stdout, which are read as JSON. The id is that
of the Recursive Fibonacci exercise, and "stale" no longer decodes as a zipper.

  $ cat > submission.json <<'EOF'
  > {
  >   "format": 5,
  >   "data": {
  >     "settings": "",
  >     "explainThisModel": "",
  >     "scratch": "",
  >     "tutorial": "",
  >     "exercise": "((cur_exercise 12f5e34d-d211-4332-91e2-815e9e183885) (exercise_data ((12f5e34d-d211-4332-91e2-815e9e183885 (PCode ((editors ((YourImpl ((zipper stale) (backup_text \"let x = 1 in x\"))))) (title t) (hidden_bugs ()) (prompt p) (point_distribution ((test_validation 1) (mutation_testing 1) (impl_grading 1))) (required 1) (module_name m) (syntax_tests ()) (hidden_test_hints ())))))))",
  >     "documentation": "",
  >     "configuration": "",
  >     "log": "()"
  >   }
  > }
  > EOF
  $ node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js grade-json submission.json >grades.json 2>notes
  $ node -e 'JSON.parse(require("fs").readFileSync("grades.json", "utf8"))'
  $ grep '^Warning' notes
  Warning: using backup text! Serialization may be for an older version of Hazel.

Both grading commands refuse an incompatible file before opening the output.

  $ echo '{}' > refused.json
  $ echo untouched > report
  $ node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js grade-json refused.json --output report
  This file was exported by a different version of Hazel and can't be imported.
  [1]
  $ node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js grade-report refused.json --output report
  This file was exported by a different version of Hazel and can't be imported.
  [1]
  $ cat report
  untouched
