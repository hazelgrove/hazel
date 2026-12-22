Piping the formatted program to another command must leave diagnostics behind.

  $ printf 'let x = f y in\nx\n' | node -r ../src/CLI/polyfill.js ../src/CLI/cli.bc.js format - 2>notes
  let x = f ⧖ y in
  x

Tutorials can also log notes at startup. Match just the CLI note and allow
the parser's explanation to change while keeping the excerpt on the same line.

  $ sed -n 's/^SLOW PARSE (cli, .* | head: /head: /p' notes
  head: let x = f y in\nx
