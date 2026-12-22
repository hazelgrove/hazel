# Hazel CLI

The Hazel CLI is a command-line interface for working with Hazel programs. It provides tools for running, formatting, and analyzing Hazel code, as well as batch grading of student submissions. This tool is designed to streamline the development and debugging process for Hazel developers and instructors.

## Features

- **Run Hazel Programs**: Execute Hazel programs and print their evaluated results.
- **Format Hazel Code**: Reconstruct Hazel code from its abstract syntax tree (AST), using tylr to ensure syntactic correctness. Comments and refractor trigger syntax are preserved; original whitespace is replaced with structured formatting.
- **Static Analysis**: Perform static analysis on Hazel code to identify and report errors (with Rust-style source locations). Optionally also report warnings such as unused variables.
- **Grade Submissions**: Grade an exported submission JSON and emit either the raw grading data as JSON (`grade-json`) or a human-readable text report (`grade-report`).
- **Headless editing sessions**: Drive Hazel's structural editor from another program over NDJSON on stdin/stdout, with explicit revisions so a stale edit is refused rather than applied (`headless-session`).
- **Slide tooling**: List, decode, and encode the documentation slides linked into the binary, so they can be edited as plaintext and re-emitted as `.ml` modules.

## Usage
The Hazel CLI can be invoked from the command line using the `hazel` script located in the root of the repository. The script accepts various commands and options to perform different tasks.

### A note on memory

The CLI is compiled with `js_of_ocaml` and runs under Node, which defaults to a fairly small old-space heap. On bigger inputs (e.g. the larger documentation slides) commands like `analyze` can blow the default heap with no helpful error. If you see a sudden silent failure, bump the heap:

```sh
$ NODE_OPTIONS="--max-old-space-size=4096" ./hazel analyze path/to/program.hz
```

`4096` (= 4 GB) is plenty for anything in this repo.

### Running a Hazel Program
To run a Hazel program, use the `run` command followed by the path to the Hazel file. For example:

```sh
$ ./hazel run path/to/hazel_file.hz
```

This command will execute the Hazel program and print the evaluated result to the console.

Alternatively, you can use `-` instead of a file path to read from standard input. For example:

```sh
$ echo "let x = 5 in x + 3" | ./hazel run -
8
```

### Formatting Hazel Code
To format a Hazel program, use the `format` command followed by the path to the Hazel file. For example:

```sh
$ ./hazel format path/to/hazel_file.hz
```
This command will reformat the Hazel code, inserting line breaks to fit within a target width (`-w`/`--width`, default 60). Comments are preserved, but original whitespace is replaced with structured formatting. Manual refractors written with `^^probe(...)` / `^^statics(...)` trigger syntax round-trip through the formatter. Implicit operand holes (convex Grout) are rendered using the marker character set by `--implicit-hole` (default `¿`), and operator holes (concave Grout, as in `1 ⧖ 2`) always as `⧖`; see [Slides — round-trip](#round-tripping-a-slide-through-the-formatter) for why a marker is needed.

You can also use `-` instead of a file path to read from standard input. For example:

```sh
$ echo "let  = 5 in  + 3" | ./hazel format -
let ¿ = 5 in
¿ + 3
```
### Static Analysis
To perform static analysis on a Hazel program, use the `analyze` command followed by the path to the Hazel file. For example:

```sh
$ ./hazel analyze path/to/hazel_file.hz
```
This command will analyze the Hazel program and report any errors found, with Rust-style source locations and a caret pointing at the offending span. Pass `-W` / `--warnings` to also report warnings (e.g. unused variables):

```sh
$ echo "let unused = 5 in 42" | ./hazel analyze -W -
Found 1 warning:

warning: unused variable: unused
  --> -:1:5
  |
1 | let unused = 5 in 42
  |     ^^^^^^
```

You can also use `-` instead of a file path to read from standard input. For example:

```sh
$ echo "let x = 5 in x + 3" | ./hazel analyze -
No static errors found.
```

### Headless Editing Sessions

For an editor or other driver, run the already-built JS artifact without entering Dune or
waiting for its build lock:

```sh
./hazel --built headless-session program.hz ops.ndjson
```

`--built` refuses with exit 66 when the artifact is absent. Developers omit
it to build before running. That build is bounded to 180 seconds by default
(`HAZEL_BUILD_TIMEOUT_SECONDS` overrides it), using `timeout` (GNU coreutils)
or `gtimeout` (Homebrew coreutils on macOS) when one is installed and a
plain-bash watchdog that sends TERM at the deadline otherwise. The launcher
recommends `--built` when the build fails or times out. With `--built`,
`HAZEL_CLI_JS_TARGET` can name a released/pinned artifact outside the working
tree; without `--built` it is refused (exit 64), since the launcher would build
one CLI and run another.

The protocol consumes one NDJSON command per line while retaining editor state
and a monotonically increasing revision **for that process invocation only**.
Each new `headless-session` invocation reparses the program at revision 0. A durable
client therefore keeps a cumulative operations file and replays it on every run.

When the commands argument is `-` (stdin), the session is interactive: it
reads one line, writes that command's JSON reply row and flushes stdout, then
reads the next line, until EOF. An editor can therefore keep one session open
and converse with it, sending one command at a time. (A commands file is
consumed by the same line loop.)

Start a session with a `tools` (or `help`) operation instead of discovering
editor actions by trial and error:

```json
{"op":"tools"}
```

The response lists only the structural tools supported by the headless
session, their arguments, effects, and examples. In particular, for:

```hazel
let certificate_id = ¿ in
...
```

fill the named hole with `update_definition`:

```json
{"op":"step","expected_revision":0,"tool":"update_definition","args":{"path":"certificate_id","code":"\"cert-id\""}}
```

For a cumulative replay log, use `"expected_revision":"next"`. It accepts the
current live revision, so appending a fill never requires hand-counting earlier
accepted edits. An integer remains available when a caller wants optimistic
concurrency checking.

```json
{"op":"step","expected_revision":"next","tool":"update_definition","args":{"path":"certificate_id","code":"\"cert-id\""}}
```

`update_body` has different semantics: for a named `let`, it replaces the
continuation after `in`; it does not fill the binding's right-hand side.
Accepted edits increment the revision. A later edit must send that new value
as an integer `expected_revision`, or use `"next"`. A mismatched integer is
refused with `revision_conflict`.

Observation `value` fields are computed under a step bound, so a
non-terminating program cannot wedge an interactive session: evaluation uses
Hazel's own `Evaluator.evaluate_and_limit` trampoline budget (default
1,000,000 steps, the same bound the CLI's grading uses; override with the
`HAZEL_SESSION_STEP_LIMIT` environment variable, which must be a positive
integer; other values are ignored). When the budget is exhausted
the observation is still emitted and `value` is the string
`"Evaluation timed out"` — the marker Hazel's web UI shows for the same
condition — and later commands are answered as usual.

Every observation includes `open` and `open_holes`, both computed from
Hazel's syntax rather than the printed text. `open` lists the name paths of
let bindings whose right-hand side is an empty hole, at any nesting
`update_definition` can address: a top-level hole is `"certificate_id"`, a
hole in a nested let is `"outer/inner"`. When more than one binding shares a
name path (shadowing), each listed hole carries the resolver's occurrence
qualifier instead — `"x#1"`, `"x#2"` — numbered over all bindings of that
name in program order, open or not, exactly as `update_definition` counts
them; sending a listed path back fills that binding. `open_holes` is the
compatibility boolean: true iff the program contains any structural hole (an
empty hole, an operator hole, or an explicit `?` hole tile). Holes that are not named let right-hand
sides — operator holes, unnamed holes, pattern or type holes — make
`open_holes` true without appearing in `open`. Hole markers inside string
literals or comments count as neither.
