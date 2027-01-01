A lone carriage return starts a new line in both the parser and the
diagnostic. Check the source displayed under the reported location.

  $ printf '\rx' | node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js analyze - 2>errors
  [124]
  $ grep -E ' --> |^2 \|' errors
    --> -:2:1
  2 | x

Verbose tests read their excerpts from the same lines.

  $ printf '\rtest true end' | node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js test -v - >results
  $ grep '^PASS' results
  PASS [line 2]: test true end

A fold hides a line in the editor. All three file endings put x on line 3.

  $ after_fold() {
  >   printf 'let a = ^^fold(1 +%b2) in%bx' "$1" "$1" | node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js analyze - 2>errors
  >   grep -E ' --> |^3 \||\^$' errors
  > }
  $ after_fold '\n'
    --> -:3:1
  3 | x
    | ^
  $ after_fold '\r\n'
    --> -:3:1
  3 | x
    | ^
  $ after_fold '\r'
    --> -:3:1
  3 | x
    | ^

A table also occupies different rows on screen and in the file.

  $ printf 'let a = ^^table([(a=1),\n(a=2)]) in\n  missing' | node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js analyze - 2>errors
  [124]
  $ grep -E ' --> |^3 \||\^$' errors
    --> -:3:3
  3 |   missing
    |   ^^^^^^^

Verbose test results use the same file positions.

  $ printf 'let a = ^^fold(1 +\n2) in\ntest true end' | node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js test -v - >results
  $ grep '^PASS' results
  PASS [line 3]: test true end

Each printed line is the indicated file line and the carets pick out
the unbound variable named in the diagnostic.

  $ cat >check.js <<'EOF'
  > const read = file => require("fs").readFileSync(file, "utf8");
  > const lines = read("program").split("\n");
  > const errors = read("errors");
  > for (const name of read("program").match(/missing\d+/g)) {
  >   const line = lines.findIndex(s => s.match(/missing\d+/)?.[0] === name);
  >   const col = lines[line].indexOf(name);
  >   const n = line + 1;
  >   const pad = " ".repeat(String(n).length);
  >   const expected = ["error: Variable " + name + " is not bound",
  >     pad + " --> -:" + n + ":" + (col + 1), pad + " |",
  >     n + " | " + lines[line], pad + " | " + " ".repeat(col) + "^".repeat(name.length)];
  >   if (!errors.includes(expected.join("\n"))) console.log("wrong file position for " + name);
  > }
  > EOF
  $ node -e '
  > const forms = ["^^fold(1)", "^^probe(1)", "^^table([(a=1)])", "^^fold(1 +\n2)"];
  > let n = 0;
  > for (const form of forms)
  >   for (const gap of [" ", "\n  ", "\n\n"])
  >     console.log("let a = " + form + " in" + gap + "missing" + n++ + ";");
  > for (const form of ["X+^^probe(1+2)", "^^probe(1+2)*X", "^^probe(^^probe(X))"])
  >   console.log(form.replace("X", "missing" + n++) + ";");
  > console.log("0");' >program
  $ node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js analyze - <program 2>errors
  [124]
  $ node check.js

Exercise the recovering parser separately so the complete program above
still takes the fast path. A hole can be absent or written as a marker.

  $ node -e '
  > let n = 0;
  > for (const prefix of ["type T = in ", "type T = ¿ in ", "1 + ; ", "1 2; ", "1 ⧖ 2; "])
  >   for (const gap of ["", "   ", "\n  "])
  >     console.log(prefix + gap + "missing" + n++ + ";");
  > console.log("^^fold(1 + ; missing" + n++ + ");");
  > console.log("type T = in missing" + n++ + "; #unfinished");' >program
  $ node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js analyze - <program 2>errors
  [124]
  $ node check.js

A hole before a test leaves its first letter intact.

  $ printf 'type T = in ^^probe(test false end)' | node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js test - >results 2>errors
  [124]
  $ grep '^FAIL' results
  FAIL [line 1]: test false end

The missing operator has a position before the second operand.

  $ printf '1 2; ^^probe(1)' | node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js analyze - 2>errors
  [124]
  $ grep -E ' --> |^1 \||\^$' errors
    --> -:1:3
  1 | 1 2; ^^probe(1)
    |   ^

An unfinished comment after a probe cannot move a missing operator inside it.

  $ printf '^^probe(\n1 2)#' | node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js analyze - 2>errors
  [124]
  $ grep -E ' --> |^2 \||\^$' errors
    --> -:2:3
  2 | 1 2)#
    |   ^

A missing last operand must not hide an earlier probe or shift the text
on its second line.

  $ printf '^^probe(x);' | node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js analyze - 2>errors
  [124]
  $ grep -E ' --> |^1 \||\^$' errors
    --> -:1:9
  1 | ^^probe(x);
    |         ^

  $ printf '^^probe(\nx);' | node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js analyze - 2>errors
  [124]
  $ grep -E ' --> |^2 \||\^$' errors
    --> -:2:1
  2 | x);
    | ^
  $ printf '^^probe(\ntest false end);' | node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js test - >results 2>errors
  [124]
  $ grep '^FAIL' results
  FAIL [line 2]: test false end

The opening parenthesis and the newline can be on either side of each
other. The caret belongs under x in both files.

  $ printf '^^probe(\nx)' | node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js analyze - 2>errors
  [124]
  $ grep -E ' --> |^2 \||\^$' errors
    --> -:2:1
  2 | x)
    | ^
  $ printf '\n^^probe(x)' | node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js analyze - 2>errors
  [124]
  $ grep -E ' --> |^2 \||\^$' errors
    --> -:2:9
  2 | ^^probe(x)
    |         ^

A mark on a projector spans the invocation itself.

  $ printf 'type A = Int in type T = + ^^fold(A) + B in 1' | node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js analyze - 2>errors
  [124]
  $ grep -E ' --> |^1 \||\^$' errors
    --> -:1:28
  1 | type A = Int in type T = + ^^fold(A) + B in 1
    |                            ^^^^^^^^^

A name typed through a keyword prefix during recovery starts at its first
character, whether the prefix stood alone or closed an outer form.

  $ printf 'letter;#' | node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js analyze - 2>errors
  [124]
  $ grep -E ' --> |^1 \||\^$' errors
    --> -:1:1
  1 | letter;#
    | ^^^^^^

  $ printf 'let x = 1 input;#' | node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js analyze - 2>errors
  [124]
  $ grep -E ' --> |^1 \||\^$' errors
    --> -:1:11
  1 | let x = 1 input;#
    |           ^^^^^
