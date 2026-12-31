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
