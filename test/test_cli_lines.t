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

  $ node -e '
  > const forms = [
  >   "^^fold(1)", "^^probe(1)", "^^table([(a=1)])", "^^fold(1 +\n2)",
  >   "^^statics(^^probe(X+2))*3", "^^probe(^^probe(X+2)*3)",
  >   "^^probe(^^statics(^^probe_unused(X+2)))*3"
  > ];
  > let n = 0;
  > for (const form of forms)
  >   for (const gap of [" ", "\n  ", "\n\n"]) {
  >     const expr = form.replace("X", () => "missing" + n++);
  >     console.log("let a = " + expr + " in" + gap + "missing" + n++ + ";");
  >   }
  > console.log("0");' >program
  $ node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js analyze - <program 2>errors
  [124]
  $ node -e '
  > const read = file => require("fs").readFileSync(file, "utf8");
  > const lines = read("program").split("\n");
  > const errors = read("errors");
  > for (const name of read("program").match(/missing\d+/g)) {
  >   const word = new RegExp("\\b" + name + "\\b");
  >   const line = lines.findIndex(s => word.test(s));
  >   const col = lines[line].search(word);
  >   const n = line + 1;
  >   const pad = " ".repeat(String(n).length);
  >   const expected = ["error: Variable " + name + " is not bound",
  >     pad + " --> -:" + n + ":" + (col + 1), pad + " |",
  >     n + " | " + lines[line], pad + " | " + " ".repeat(col) + "^".repeat(name.length)];
  >   if (!errors.includes(expected.join("\n"))) console.log("wrong file position for " + name);
  > }'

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

Grouping a probe for evaluation must leave file columns alone, both
inside the probe and after it. Written parentheses still count.

  $ printf '^^probe(x + 2) * y' | node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js analyze - 2>errors
  [124]
  $ grep -E ' --> |^1 \||\^$' errors
    --> -:1:9
  1 | ^^probe(x + 2) * y
    |         ^
    --> -:1:18
  1 | ^^probe(x + 2) * y
    |                  ^
  $ printf '(^^probe(x + 2)) * 3' | node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js analyze - 2>errors
  [124]
  $ grep ' --> ' errors
    --> -:1:10
  $ printf '^^probe(1+2) * 3; test true end' | node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js test -v - >results
  $ grep '^PASS' results
  PASS [line 1]: test true end

Two triggers on the same operand leave one editor pin. Both invocations
still occupy space in the file. Losing the inner one used to shift the
earlier carets to columns 10 and 16 and cut the excerpt to "st true end;".

  $ printf '^^probe(x+2)*y; ^^statics(^^probe(1))' | node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js analyze - 2>errors
  [124]
  $ grep -E ' --> |^1 \||\^$' errors
    --> -:1:9
  1 | ^^probe(x+2)*y; ^^statics(^^probe(1))
    |         ^
    --> -:1:14
  1 | ^^probe(x+2)*y; ^^statics(^^probe(1))
    |              ^
  $ printf '^^probe(1+2) * 3; test true end; ^^statics(^^probe(1))' | node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js test -v - >results
  $ grep '^PASS' results
  PASS [line 1]: test true end

Count both invocations even when the pins have the same name. The
second pair has distinct operands, so neither invocation is missing.

  $ printf '^^probe(^^probe(f(1))) + ^^probe(^^probe(x) + 1) + y' | node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js analyze - 2>errors
  [124]
  $ grep ' --> ' errors
    --> -:1:17
    --> -:1:42
    --> -:1:52

A dropped inner trigger before a surviving subterm trigger of the same
kind or before written parentheses or a tuple still occupies its exact
columns in the file, and a slow-parsed file with a dropped inner trigger
keeps its positions too.

  $ printf '^^probe(^^probe(^^probe(x) + 1))' | node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js analyze - 2>errors
  [124]
  $ grep ' --> ' errors
    --> -:1:25
  $ printf '^^probe(^^probe((x))) + y' | node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js analyze - 2>errors
  [124]
  $ grep ' --> ' errors
    --> -:1:18
    --> -:1:25
  $ printf '^^statics(^^probe((x, y))); z' | node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js analyze - 2>errors
  [124]
  $ grep ' --> ' errors
    --> -:1:20
    --> -:1:23
    --> -:1:29
  $ printf '^^statics(^^probe(x)); y : (1, 2)' | node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js analyze - 2>errors
  [124]
  $ grep ' --> ' errors
    --> -:1:29
    --> -:1:32
    --> -:1:19
    --> -:1:24
  $ printf '^^probe(^^probe(^^probe(x) + 1)); y : (1, 2)' | node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js analyze - 2>errors
  [124]
  $ grep ' --> ' errors
    --> -:1:40
    --> -:1:43
    --> -:1:25
    --> -:1:35
  $ printf '^^probe(^^probe_table(^^probe(x) + 1)); y : (1, 2)' | node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js analyze - 2>errors
  [124]
  $ grep ' --> ' errors
    --> -:1:46
    --> -:1:49
    --> -:1:31
    --> -:1:41
  $ printf '^^probe(^^probe(^^probe(x) + 2) * 3); y : (1, 2)' | node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js analyze - 2>errors
  [124]
  $ grep ' --> ' errors
    --> -:1:44
    --> -:1:47
    --> -:1:25
    --> -:1:39
  $ printf '^^probe(^^probe(^^probe(x) :: xs) :: ys); z : (1, 2)' | node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js analyze - 2>errors
  [124]
  $ grep ' --> ' errors
    --> -:1:48
    --> -:1:51
    --> -:1:25
    --> -:1:31
    --> -:1:38
    --> -:1:43
  $ printf '^^probe(^^probe(1 + ^^probe(x)) * 2); y : (1, 2)' | node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js analyze - 2>errors
  [124]
  $ grep ' --> ' errors
    --> -:1:44
    --> -:1:47
    --> -:1:29
    --> -:1:39
  $ printf '(^^probe(^^probe(let a = 1 in ^^probe(x)) + 2)); y : (1, 2)' | node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js analyze - 2>errors
  [124]
  $ grep ' --> ' errors
    --> -:1:55
    --> -:1:58
    --> -:1:39
    --> -:1:50
  $ printf '^^statics(^^probe(1 + ^^statics(x)) * 2); y : (1, 2)' | node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js analyze - 2>errors
  [124]
  $ grep ' --> ' errors
    --> -:1:48
    --> -:1:51
    --> -:1:33
    --> -:1:43

A pin discards an unused option. Its spelling still counts in the file,
and must not undo the grouping correction on the earlier probe.

  $ printf '^^probe(x+2)*y; ^^statics_unused(1); z' | node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js analyze - 2>errors
  [124]
  $ grep ' --> ' errors
    --> -:1:9
    --> -:1:14
    --> -:1:38
  $ printf '^^probe(1+2) * 3; test true end; ^^statics_unused(1)' | node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js test -v - >results
  $ grep '^PASS' results
  PASS [line 1]: test true end

Broken expressions, probes around a bare trigger token, and empty
projectors keep their error locations and exact file columns without
missing-id warnings.

  $ printf '^^probe(1) 2' | node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js analyze - >out 2>errors
  [124]
  $ cat out
  $ grep ' --> ' errors
    --> -:1:11
  $ printf '^^probe(1); 1 2' | node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js analyze - 2>errors
  [124]
  $ grep ' --> ' errors
    --> -:1:14
  $ printf '^^probe(1 2); y : (1, 2)' | node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js analyze - 2>errors
  [124]
  $ grep ' --> ' errors
    --> -:1:20
    --> -:1:23
    --> -:1:10
    --> -:1:15
  $ printf '^^probe(^^probe(^^probe(x) + 1)); ^^probe(^^probe); y : (1, 2)' | node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js analyze - 2>errors
  [124]
  $ grep ' --> ' errors
    --> -:1:58
    --> -:1:61
    --> -:1:43
    --> -:1:25
    --> -:1:53
  $ printf '^^probe(^^probe(^^probe(x) + 1)); ^^fold(); y : (1, 2)' | node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js analyze - 2>errors
  [124]
  $ grep ' --> ' errors
    --> -:1:50
    --> -:1:53
    --> -:1:25
    --> -:1:45
  $ printf '^^probe(1 + 2) * 3; ^^fold(); y' | node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js analyze - 2>errors
  [124]
  $ grep ' --> ' errors
    --> -:1:31
