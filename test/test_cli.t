Run the actual command with stdin. These process tests belong to the full run.

  $ hazel () { node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js "$@" -; }

Formatting a generated list must print exactly what Format on the page
saves, including the probes. Compare the entire output, final newline too.

  $ node --stack-size=8192 -r ./idb_stub.js cli_page.bc.js >setup
  $ hazel format <program >formatted
  $ diff -u page formatted

Warnings go to stderr. A warning alone leaves the command successful.

  $ printf 'let x=1 in 2' | hazel analyze -W 2>warnings
  $ sed '/^$/d' warnings
  Found 1 warning:
  warning: unused variable: x
    --> -:1:5
    |
  1 | let x=1 in 2
    |     ^

Verbose output quotes the passing test too. A failure makes the command fail.

  $ printf 'test true end;\ntest false end' | hazel test -v >results
  hazel: -:2:1: test failed
  [1]
  $ sed '/^$/d;/^Test Results:/s/ $//' results
  Test Results: Out of 2 tests, one is failing
  PASS [line 1]: test true end
  FAIL [line 2]: test false end

Formatting preserves the space before the newline inside a string, just as
running the original does.

  $ printf '" \n"' | hazel format
  " 
  "

The excerpt of a test under a probe is the test.

  $ printf '^^probe(test false end)' | hazel test >results
  hazel: -:1:9: test failed
  [1]
  $ sed '/^$/d;/^Test Results:/s/ $//' results
  Test Results: All tests failing
  FAIL [line 1]: test false end

A test under a fold has its line, too.

  $ printf '^^fold(test false end)' | hazel test >results
  hazel: -:1:8: test failed
  [1]
  $ sed '/^$/d;/^Test Results:/s/ $//' results
  Test Results: All tests failing
  FAIL [line 1]: test false end

A lone carriage return starts a line: the second one contains x.

  $ printf '\rx' | hazel analyze 2>errors
  [1]
  $ sed '/^$/d' errors
  Found 1 static error:
  error: Variable x is not bound
    --> -:2:1
    |
  2 | x
    | ^
  hazel: Static errors found

The unbound x under a probe is at column 9 of the source.

  $ printf '^^probe(x)' | hazel analyze 2>errors
  [1]
  $ sed '/^$/d' errors
  Found 1 static error:
  error: Variable x is not bound
    --> -:1:9
    |
  1 | ^^probe(x)
    |         ^
  hazel: Static errors found
