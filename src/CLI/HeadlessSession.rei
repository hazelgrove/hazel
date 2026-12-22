/* `./hazel headless-session PROGRAM COMMANDS`: drive the structural editor
   over NDJSON, one command per line of COMMANDS (or stdin when it is "-"),
   one JSON row per command on stdout, revisioned edits; see
   src/CLI/README.md. PROGRAM may also be "-". */
let run: (string, string) => unit;
