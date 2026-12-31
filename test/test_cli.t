Run the actual command with stdin. These process tests belong to the full run.

  $ hazel () { node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js "$@" -; }

Formatting a generated list must print exactly what Format on the page
saves, including the probes. Compare the entire output, final newline too.

  $ node --stack-size=8192 -r ./idb_stub.js cli_page.bc.js >setup
  $ hazel format <program >formatted
  $ diff -u page formatted

Formatting preserves the probe target and the comment while spacing the sum.

  $ printf '^^probe(1)+2 #c#' | hazel format
  ^^probe(1) + 2 #c#

Running a list of expressions prints their values in source order.

  $ printf '[1+2, 3*4]' | hazel run
  [3, 12]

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
  hazel: Tests failed
  [124]
  $ sed '/^$/d;s/ $//' results
  Test Results: Out of 2 tests, one is failing
  PASS [line 1]: test true end
  FAIL [line 2]: test false end

KNOWN FAILURE (literal space). Formatting must preserve the space before
the newline inside the string, just as running the original does.

  $ printf '" \n"' | hazel format
  "
  "

KNOWN FAILURE (probe excerpt). The failing test is "test false end".

  $ printf '^^probe(test false end)' | hazel test >results
  hazel: Tests failed
  [124]
  $ sed '/^$/d;s/ $//' results
  Test Results: All tests failing
  FAIL [line 1]: ^^probe(test f

KNOWN FAILURE (folded test). Report the test at the fold on line 1.
Only the fresh ids in the two warnings may change.

  $ printf '^^fold(test false end)' | hazel test >results
  hazel: Tests failed
  [124]
  $ sed '/^$/d;s/ $//;s/id [0-9a-f-]* not found/id ID not found/g' results
  Test Results: All tests failing
  Measured.WARNING: id ID not foundMeasured.WARNING: id ID not foundFAIL [unknown location]: <source unavailable>

KNOWN FAILURE (CR line). The second line contains x.

  $ printf '\rx' | hazel analyze 2>errors
  [124]
  $ sed '/^$/d' errors
  Found 1 static error:
  error: Variable x is not bound
    --> -:2:1
    |
  2 | <source unavailable>
    | ^
  hazel: Static errors found

KNOWN FAILURE (probe column). The unbound x is at column 9 of the source.

  $ printf '^^probe(x)' | hazel analyze 2>errors
  [124]
  $ sed '/^$/d' errors
  Found 1 static error:
  error: Variable x is not bound
    --> -:1:1
    |
  1 | ^^probe(x)
    | ^
  hazel: Static errors found

KNOWN FAILURE (projection spacing, related to #3820). The CLI skips the
page's spacing pass under a projection. Both should print the page's text.

  $ node --stack-size=8192 -r ./idb_stub.js cli_page.bc.js '(!!x).a' >setup
  $ cat page
  (! !x).a
  $ hazel format <program
  (!!x).a
