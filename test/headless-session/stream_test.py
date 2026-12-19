#!/usr/bin/env python3
"""Streaming test for `headless-session -` (commands on stdin).

Starts the session with stdin as a pipe, writes ONE command line, and
requires exactly one JSON reply line BEFORE the second command is sent
(select with a timeout, so a session that reads stdin to EOF first —
the historical input_all behaviour — fails here instead of hanging).
The second command's code is the string "¿" (two UTF-8 bytes) to check
the reader's byte handling round-trips multibyte content.
"""

import json
import os
import select
import subprocess
import sys

TIMEOUT_SECONDS = 30


def main():
    cli_js, polyfill = sys.argv[1], sys.argv[2]
    here = os.path.dirname(os.path.abspath(__file__))
    room = os.path.join(here, "room.hz")

    proc = subprocess.Popen(
        ["node", "-r", polyfill, cli_js, "headless-session", room, "-"],
        stdin=subprocess.PIPE,
        stdout=subprocess.PIPE,
        stderr=subprocess.DEVNULL,
    )

    def fail(message):
        proc.kill()
        raise SystemExit("stream_test: " + message)

    def write(line):
        proc.stdin.write(line.encode("utf-8"))
        proc.stdin.flush()

    def read_reply():
        ready, _, _ = select.select([proc.stdout], [], [], TIMEOUT_SECONDS)
        if not ready:
            fail(
                "no reply within %ds: the session did not answer before "
                "seeing more input (reads stdin to EOF first?)"
                % TIMEOUT_SECONDS
            )
        line = proc.stdout.readline()
        if not line:
            fail("session exited without a reply row")
        try:
            return json.loads(line.decode("utf-8"))
        except json.JSONDecodeError:
            fail("reply was not JSON: %r" % line)

    write('{"op":"look"}\n')
    row = read_reply()
    if row.get("status") != "looked" or row.get("revision") != 0:
        fail("unexpected first reply: %r" % row)

    fill = {
        "op": "step",
        "expected_revision": "next",
        "tool": "update_definition",
        "args": {"path": "certificate_id", "code": '"¿"'},
    }
    write(json.dumps(fill, ensure_ascii=False) + "\n")
    row = read_reply()
    if row.get("status") != "accepted" or row.get("revision") != 1:
        fail("unexpected second reply: %r" % row)
    if row.get("program") != 'let certificate_id = "¿" in certificate_id':
        fail("multibyte fill did not round-trip: %r" % row.get("program"))
    if row.get("open") != [] or row.get("open_holes") is not False:
        fail("string-literal ¿ counted as a hole: %r" % row)

    proc.stdin.close()
    if proc.stdout.read() != b"":
        fail("unexpected extra output after the last reply")
    if proc.wait(timeout=TIMEOUT_SECONDS) != 0:
        fail("session exited nonzero at EOF")

    print("streaming: look + multibyte fill answered line by line; EOF exits 0")


if __name__ == "__main__":
    main()
