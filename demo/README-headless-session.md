# Headless session protocol

For a room driver, run the reviewed JS artifact without entering Dune or
waiting for its build lock:

```sh
./hazel --built headless-session room.hz ops.ndjson
```

`--built` refuses with exit 66 when the artifact is absent. Developers omit
it to build before running; that build is bounded to 180 seconds by default
(`HAZEL_BUILD_TIMEOUT_SECONDS` overrides it) and recommends `--built` when it
fails or times out. `HAZEL_CLI_JS_TARGET` can name a released/pinned artifact
outside the working tree.

The protocol consumes one NDJSON command per line while retaining editor state
and a monotonically increasing revision **for that process invocation only**.
Each new `headless-session` invocation reparses the room at revision 0. A durable
room therefore keeps a cumulative operations file and replays it on every run;
observer `*-state/` directories are not editor-session persistence.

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

Every observation includes `open`, the names of unresolved top-level let holes
that can be filled with `update_definition`, as well as the compatibility
boolean `open_holes`. Unnamed or nested holes can make `open_holes` true without
appearing in `open`.
