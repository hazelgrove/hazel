"""From the repository root run python3 scripts/function_arrows.py OLD_DIR [files...]
under opam exec, where OLD_DIR is a disposable export of the last old revision
(mkdir /tmp/old && git archive REV | tar -x -C /tmp/old). This builds the old
editor with function_arrows.ml there and patches tracked examples in place.
Only byte offsets of second shards returned by that reader are changed. The
file:line list is for hand review, including concatenations, unfinished forms,
and possible derivations or already converted text. Serialized Compound tiles
already name the form, so only the accompanying backup_text needs converting.
"""

import subprocess
import sys
from pathlib import Path


def build(old):
    target = old / "arrow"
    target.mkdir(exist_ok=True)
    (target / "dune").write_text(
        "(executable (name function_arrows) (modes js) (libraries haz3lcore core))\n"
    )
    (target / "function_arrows.ml").write_bytes(Path(__file__).with_suffix(".ml").read_bytes())
    subprocess.run(["dune", "build", "arrow/function_arrows.bc.js"], cwd=old, check=True)
    return old / "_build/default/arrow/function_arrows.bc.js"


# Keep a map from decoded bytes back to physical bytes, including OCaml's
# decimal escapes and string continuations in serialized exercise records.
def quoted(data, start):
    text, offsets = bytearray(), []
    i = start + 1
    while data[i] != 34:
        if data[i] != 92:
            offsets.append(i)
            text.append(data[i])
            i += 1
            continue
        i += 1
        if data[i] == 10:
            i += 1
            while data[i] in b" \t":
                i += 1
            continue
        offsets.append(i - 1)
        if data[i:i+3].isdigit() and len(data[i:i+3]) == 3:
            text.append(int(data[i:i+3]))
            i += 3
        elif data[i] == ord("x"):
            text.append(int(data[i+1:i+3], 16))
            i += 3
        else:
            text.append({110: 10, 114: 13, 116: 9, 98: 8}.get(data[i], data[i]))
            i += 1
    return bytes(text), offsets, i + 1


def skip_comment(data, i, opening, closing):
    depth = 1
    i += 2
    while depth and i < len(data):
        if data.startswith(opening, i):
            depth += 1
            i += 2
        elif data.startswith(closing, i):
            depth -= 1
            i += 2
        else:
            i += 1
    return i


def literals(data, reason):
    opening, closing = (b"/*", b"*/") if reason else (b"(*", b"*)")
    i = 0
    while i < len(data):
        start = i
        if data.startswith(opening, i):
            i = skip_comment(data, i, opening, closing)
        elif reason and data.startswith(b"//", i):
            end = data.find(b"\n", i)
            i = len(data) if end < 0 else end
        elif data.startswith((b"""'"'""", b"""'\\"'"""), i):
            i = data.index(b"'", i + 1) + 1
        elif data[i] == 34:
            text, offsets, i = quoted(data, i)
            yield start, i, text, offsets
        elif data[i] == 123:
            j = i + 1
            while j < len(data) and data[j] in b"abcdefghijklmnopqrstuvwxyz_":
                j += 1
            if data[j:j+1] == b"|":
                end = b"|" + data[i+1:j] + b"}"
                stop = data.index(end, j + 1)
                i = stop + len(end)
                yield start, i, data[j+1:stop], range(j+1, stop)
            else:
                i += 1
        else:
            i += 1


def inline(data, offsets):
    i = 0
    while (left := data.find(b"`", i)) >= 0:
        right = data.find(b"`", left + 1)
        if right < 0:
            break
        yield data[left+1:right], offsets[left+1:right]
        i = right + 1


def markdown(data, offsets):
    at = start = 0
    language = None
    for line in data.splitlines(True):
        if line.lstrip().startswith(b"```"):
            if language is None:
                yield from inline(data[start:at], offsets[start:at])
                language = line.strip()[3:].lower()
            else:
                if not language or language.startswith(b"hazel"):
                    yield data[start:at], offsets[start:at]
                language = None
            start = at + len(line)
        at += len(line)
    if language is None:
        yield from inline(data[start:], offsets[start:])


def lesson(data):
    start, at, section = 0, 0, b""
    for line in [*data.splitlines(True), b"@"]:
        if line.startswith(b"@"):
            if section in (b"@code", b"@solution", b"@test"):
                yield data[start:at], range(start, at)
            else:
                yield from markdown(data[start:at], range(start, at))
            section = line.strip()
            start = at + len(line)
        at += len(line)


def candidate(text):
    return b"fun" in text or b"fix" in text


def report(path, data, pos, why):
    line = data.count(b"\n", 0, pos) + 1
    print(f"{path}:{line}: {why}")


def programs(path, data):
    if path.suffix == ".hz":
        yield data, range(len(data))
    elif path.suffix == ".hzt":
        yield from lesson(data)
    elif path.suffix == ".md":
        yield from markdown(data, range(len(data)))
    else:
        reason = path.suffix in (".re", ".rei")
        concat = b"++" if reason else b"^"
        for start, end, text, offsets in literals(data, reason):
            if not candidate(text):
                continue
            if data[:start].rstrip().endswith(concat) or data[end:].lstrip().startswith(concat):
                report(path, data, start, "built from pieces")
            elif b"`" in text and (b"```" in text or "prompt_factory" in path.parts):
                yield from markdown(text, offsets)
            else:
                yield text, offsets


def read(reader, inputs):
    batch = reader.parent / "programs"
    batch.write_bytes(b"\0".join(inputs))
    answers = reader.parent / "answers"
    subprocess.run(["node", "--stack-size=8192", reader, batch, answers], check=True)
    return dict(zip(inputs, answers.read_bytes().split(b"\0"), strict=True))


def main(old, *paths):
    reader = build(Path(old))
    paths = paths or subprocess.check_output(
        ["git", "ls-files", "*.hz", "*.hzt", "*.md", "src/*.re", "src/*.rei",
         "src/*.ml", "test/*.re", "test/*.ml"]
    ).decode().splitlines()
    jobs, files = {}, {}
    for path in map(Path, paths):
        data = path.read_bytes()
        if not candidate(data):
            continue
        try:
            examples = list(programs(path, data))
        except (IndexError, ValueError) as error:
            report(path, data, 0, f"cannot extract literals ({error})")
            continue
        for text, offsets in examples:
            if not candidate(text):
                continue
            if b"\0" in text:
                report(path, data, offsets[0], "embedded NUL")
            elif b"->" in text:
                if path not in files:
                    files[path] = bytearray(data)
                jobs.setdefault(text, []).append((path, offsets))
    if not jobs:
        return
    for text, answer in read(reader, jobs).items():
        for path, offsets in jobs[text]:
            data = files[path]
            if not answer or answer.startswith(b"?"):
                report(path, data, offsets[0], answer[1:].decode() or "no binder found")
                continue
            edits = [offsets[int(pos)] for pos in answer.split(b",")]
            if any(data[i:i+2] != b"->" for i in edits):
                report(path, data, offsets[0], "escaped delimiter")
                continue
            for i in edits:
                data[i] = ord("=")
    for path, data in files.items():
        if data != path.read_bytes():
            path.write_bytes(data)


if __name__ == "__main__":
    main(*sys.argv[1:])
