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
import time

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
        proc.wait()
        raise SystemExit("stream_test: " + message)

    # Every read honours the deadline: select on the raw descriptor, then
    # os.read whatever is there, so a partial reply line or a stdout that
    # never closes fails the test instead of blocking it.
    fd = proc.stdout.fileno()
    pending = bytearray()

    def read_until(stop, what):
        """Read until stop(pending) holds or EOF; returns False on EOF."""
        deadline = time.monotonic() + TIMEOUT_SECONDS
        while not stop(pending):
            remaining = deadline - time.monotonic()
            if remaining <= 0:
                fail(what)
            ready, _, _ = select.select([fd], [], [], remaining)
            if not ready:
                fail(what)
            chunk = os.read(fd, 65536)
            if not chunk:
                return False
            pending.extend(chunk)
        return True

    def write(line):
        proc.stdin.write(line.encode("utf-8"))
        proc.stdin.flush()

    def read_reply():
        complete = read_until(
            lambda buf: b"\n" in buf,
            "no complete reply line within %ds: the session did not answer "
            "before seeing more input (reads stdin to EOF first?)"
            % TIMEOUT_SECONDS,
        )
        if not complete:
            fail("session exited without a reply row")
        end = pending.index(b"\n") + 1
        line = bytes(pending[:end])
        del pending[:end]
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
    # Wait for EOF on stdout (stop never holds, so this reads to EOF).
    read_until(lambda buf: False, "stdout not closed within %ds of EOF on stdin" % TIMEOUT_SECONDS)
    if pending:
        fail("unexpected extra output after the last reply: %r" % bytes(pending))
    if proc.wait(timeout=TIMEOUT_SECONDS) != 0:
        fail("session exited nonzero at EOF")

    print("streaming: look + multibyte fill answered line by line; EOF exits 0")


if __name__ == "__main__":
    main()
