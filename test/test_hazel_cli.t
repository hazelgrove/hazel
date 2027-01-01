What `hazel test` and `hazel analyze` exit with, which scripts and graders
trust. Ignore blank lines, trailing spaces in the listing and parser notes on stderr.

  $ hazel () { node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js "$@"; }
  $ run () {
  >   cmd=$1; printf '%b' "$2" > p.hz
  >   hazel $cmd p.hz > out 2> err; code=$?
  >   sed '/^$/d; s/ *$//' out
  >   sed '/^$/d; /^SLOW PARSE/d' err
  >   return $code
  > }

It succeeds if there is a test and every test passes.

  $ run 'test -v' 'hint "first" test true end'
  Test Results: All tests passing!
  PASS [line 1, "first"]: hint "first" test true end

A hole that no test needs is not an error.

  $ run test 'let later = ? in test 1 == 1 end'
  Test Results: All tests passing!

Nor is a warning, here of an unused variable.

  $ run test 'let unused = 1 in test true end'
  Test Results: All tests passing!

A `#` in a string opens no comment.

  $ run test 'let s = "#" in test s == "#" end'
  Test Results: All tests passing!

Nor does one after a string that ends in a backslash, which escapes nothing.

  $ run test 'let s = "\\" in let t = "#" in test true end'
  Test Results: All tests passing!

A filter's pattern is not a test of the program.

  $ run test 'hide test $e end in test true end'
  Test Results: All tests passing!

No tests, or an empty file:

  $ run test 'let x = 1 in x'
  Test Results: No tests available.
  hazel: p.hz: no tests
  [1]
  $ run test ''
  Test Results: No tests available.
  hazel: p.hz: no tests
  [1]

A test that fails, or is indeterminate:

  $ run test 'test 1 == 1 end;\ntest 1 == 2 end'
  Test Results: Out of 2 tests, one is failing
  FAIL [line 2]: test 1 == 2 end
  hazel: p.hz:2:1: test failed
  [1]
  $ run test 'test ? == 2 end'
  Test Results: All tests indeterminate
  INDET [line 1]: test ? == 2 end
  hazel: p.hz:1:1: test is indeterminate
  [1]

A test fails if any run of it does.

  $ run test 'let f = fun x -> test x > 0 end in f(1); f(0)'
  Test Results: All tests failing
  FAIL [line 1]: test x > 0 end
  hazel: p.hz:1:18: test failed
  [1]

A test that never runs, in a function that is not applied or a branch not taken:

  $ run test 'let f = fun x -> test false end in\ntest true end'
  Test Results: Tests that never ran: 1 of 2
  NOT RUN [line 1]: test false end
  hazel: p.hz:1:18: test never ran
  [1]
  $ run test 'if false then hint "x" test true end else ()'
  Test Results: Tests that never ran: 1 of 1
  NOT RUN [line 1]: hint "x" test true end
  hazel: p.hz:1:15: test never ran
  [1]

The tests in a module count too.

  $ run test 'module M = {\n  test 1 == 2 end;\n  let f = fun x -> test x end\n} in\ntest true end'
  Test Results: Tests that never ran: 1 of 3
  FAIL [line 2]: test 1 == 2 end
  NOT RUN [line 3]: test x end
  hazel: p.hz:2:3: test failed (and 1 more test did not pass)
  [1]

The reason counts the other tests that did not pass.

  $ run test 'test false end;\ntest ? end;\ntest false end'
  Test Results: Out of 3 tests, 2 are failing and one is indeterminate
  FAIL [line 1]: test false end
  INDET [line 2]: test ? end
  FAIL [line 3]: test false end
  hazel: p.hz:1:1: test failed (and 2 more tests did not pass)
  [1]

Syntax errors, with no tests run:

  $ run test 'let x = in in ) test 1 == 1 end'
  hazel: p.hz:1:12: error: Variable in is not bound (and 2 more errors)
  [1]
  $ run test 'let x = (1 in test 1 == 1 end'
  hazel: p.hz:1:9: error: Incomplete: missing )
  [1]
  $ run test 'test 1 == 1'
  hazel: p.hz:1:1: error: Incomplete: missing end
  [1]
  $ run test 'let x = 1 2 in test 1 == 1 end'
  hazel: p.hz:1:11: error: Broken expression
  [1]

An unterminated comment would hide the tests after it.

  $ run test 'test 1 == 1 end;\n  #( note\ntest 1 == 2 end'
  hazel: p.hz:2:3: error: Incomplete: missing )#
  [1]

  $ run test 'test true end; "\\"; #( test false end'
  hazel: p.hz:1:21: error: Incomplete: missing )#
  [1]

So would an unterminated string.

  $ run test 'test true end; "note; test false end\n'
  hazel: p.hz:1:16: error: Incomplete: missing "
  [1]

A quoted label must close too.

  $ run test 'test true end; `'
  hazel: p.hz:1:16: error: Incomplete: missing ` (and 1 more error)
  [1]

A type error:

  $ run test 'let x : Int = true in test 1 == 1 end'
  hazel: p.hz:1:15: error: Expecting type Int but got inconsistent type Bool
  [1]

An error in a quoted derivation term:

  $ run test 'let j = of_jdmt 1 end in test true end'
  hazel: p.hz:1:17: error: Expecting terms to have a derivation sort of DrvJdmt but got potential derivation sorts: ALFAExp
  [1]

A string can continue on the next line, even over a hash.

  $ run analyze '"a\n#b"'
  No static errors found.

A file that cannot be read:

  $ hazel test absent.hz > out 2> err; echo $?
  1
  $ sed '/^SLOW PARSE/d; s/, open .*//' err
  hazel: Error: ENOENT: no such file or directory

A misused command line is cmdliner's own status:

  $ hazel test > out 2> err
  [124]

Errors come in the order of their places, of whatever kind: here a type error,
then a missing parenthesis.

  $ run test 'let x : Int = true in\nlet y = (1 in test true end'
  hazel: p.hz:1:15: error: Expecting type Int but got inconsistent type Bool (and 1 more error)
  [1]

A folded alias points to the written projector.

  $ run test 'type T = ^^fold(Missing) in test true end'
  hazel: p.hz:1:10: error: Type variable Missing is not bound (and 1 more error)
  [1]

Places are those of the program as written, inside and after a fold or a probe.

  $ run test 'test true end;\n^^fold(test false end)'
  Test Results: Out of 2 tests, one is failing
  FAIL [line 2]: test false end
  hazel: p.hz:2:8: test failed
  [1]

  $ run test '^^fold(test true end); test false end'
  Test Results: Out of 2 tests, one is failing
  FAIL [line 1]: test false end
  hazel: p.hz:1:24: test failed
  [1]

  $ run test '^^probe(test false end); test 1 == 2 end'
  Test Results: All tests failing
  FAIL [line 1]: test false end
  FAIL [line 1]: test 1 == 2 end
  hazel: p.hz:1:9: test failed (and 1 more test did not pass)
  [1]

The newline after the opening parenthesis stays inside the probe.

  $ run test '^^probe(\n  test false end )'
  Test Results: All tests failing
  FAIL [line 2]: test false end
  hazel: p.hz:2:3: test failed
  [1]
  $ run analyze '^^probe(\n  test 1 end )'
  Found 1 static error:
  error: Expecting type Bool but got inconsistent type Int
    --> p.hz:2:8
    |
  2 |   test 1 end )
    |        ^
  hazel: Static errors found
  [1]

Both openings count when two probes share a target.

  $ run test '^^probe(^^probe(test false end))'
  Test Results: All tests failing
  FAIL [line 1]: test false end
  hazel: p.hz:1:17: test failed
  [1]
  $ run analyze '^^probe(^^probe(test 1 end))'
  Found 1 static error:
  error: Expecting type Bool but got inconsistent type Int
    --> p.hz:1:22
    |
  1 | ^^probe(^^probe(test 1 end))
    |                      ^
  hazel: Static errors found
  [1]

A probe after a fold starts after the whole invocation.

  $ run test '^^fold(test true end); ^^probe(test false end)'
  Test Results: Out of 2 tests, one is failing
  FAIL [line 1]: test false end
  hazel: p.hz:1:32: test failed
  [1]
  $ run analyze '^^fold(test true end); ^^probe(test 1 end)'
  Found 1 static error:
  error: Expecting type Bool but got inconsistent type Int
    --> p.hz:1:37
    |
  1 | ^^fold(test true end); ^^probe(test 1 end)
    |                                     ^
  hazel: Static errors found
  [1]

A probe inside another form is counted too.

  $ run test 'let x = ^^probe(^^fold(1)) in test false end'
  Test Results: All tests failing
  FAIL [line 1]: test false end
  hazel: p.hz:1:31: test failed
  [1]

`hazel analyze` finds the same errors, and exits the same way.

  $ run analyze 'let x = 1 in x'
  No static errors found.
  $ run analyze 'let x = (1 in x'
  Found 1 static error:
  error: Incomplete: missing )
    --> p.hz:1:9
    |
  1 | let x = (1 in x
    |         ^
  hazel: Static errors found
  [1]

A warning is shown, but does not fail it.

  $ run 'analyze -W' 'let unused = 1 in 2'
  Found 1 warning:
  warning: unused variable: unused
    --> p.hz:1:5
    |
  1 | let unused = 1 in 2
    |     ^^^^^^

The help lists the statuses.

  $ hazel test --help=plain > help 2> notes
  $ sed -n '/^$/d; /^EXIT STATUS/,/^SEE ALSO/p' help
  EXIT STATUS
         hazel test exits with:
         0   on success.
         1   if the program is unreadable, has a syntax or type error, has no
             tests, or has a test that failed, is indeterminate or never ran.
             One line on standard error says which.
         124 on a misused command line.
         125 on an uncaught exception.
  SEE ALSO
