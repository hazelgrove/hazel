#!/usr/bin/env python3
"""Keep performance assertions in tests independent of the clock."""
import re
import sys
from pathlib import Path

SUFFIXES = {".re", ".rei", ".ml", ".mli", ".js", ".cjs", ".mjs"}

CLOCK_RE = re.compile(
    r"(?:"
    r"\b(?:Sys\s*\.\s*time|Unix\s*\.\s*(?:times?|gettimeofday|sleepf?)"
    r"|Core_unix\s*\.\s*(?:times?|gettimeofday|sleep|nanosleep)"
    r"|gettimeofday|hrtime"
    r"|(?:performance|Date|Time_ns|Time_float|Time_unix|Time)\s*\.\s*now"
    r"|Time_ns\s*\.\s*pause|Thread\s*\.\s*delay"
    r"|TimeUtil\s*\.\s*timed|JsUtil\s*\.\s*(?:precise_)?timestamp"
    r"|new\s+Date|Js\s*\.\s*date_now"
    r"|cpuUsage|resourceUsage"
    r"|setTimeout|setInterval"
    r"|Atomics\s*\.\s*wait(?:Async)?)\b"
    r"""|["'](?:cpuUsage|resourceUsage|setTimeout|setInterval)["']"""
    r")"
)

# Scoped exceptions for diagnostics and fakes: repo-relative posix path ->
# regex that must match the line containing the hit. Any other clock or timed
# wait in the same file still fails.
ALLOWED = {
    # Per-case CPU seconds for bench/test_times.py (advisory diagnostics only).
    "test/SuiteRunner.re": re.compile(
        r'Unsafe\.meth_call\(Unsafe\.pure_js_expr\("process"\),\s*"cpuUsage"'
    ),
    # Informational JUnit XML timestamp attribute.
    "test/merge_junit.js": re.compile(
        r'timestamp="\$\{new Date\(\)\.toISOString\(\)'
    ),
    # Stubbed browser timer globals in the fake loading-timeline page.
    "test/Test_LoadTimeline.re": re.compile(
        r"\bvar\s+(?:setTimeout|setInterval)\s*=\s*function\b"
    ),
}

_RAW_STRING_OPEN = re.compile(r"\{([a-z_]*)\|")
_OCAML_CHAR = re.compile(
    r"'(?:\\(?:x[0-9a-fA-F]{2}|[0-9]{3}|.)|[^'\\\n])'"
)
_JS_TOKEN = re.compile(r"""['"`]|//|/\*""")
_RE_TOKEN = re.compile(r"""['"{]|/\*""")
_ML_TOKEN = re.compile(r"""['"{]|\(\*""")


def _blank(text: str) -> str:
    return re.sub(r"[^\n]", " ", text)


def strip_comments(source: str, suffix: str) -> str:
    """Replace comments with spaces, preserving newlines and string literals."""
    is_js = suffix in {".js", ".cjs", ".mjs"}
    is_ml = suffix in {".ml", ".mli"}
    open_block, close_block = ("(*", "*)") if is_ml else ("/*", "*/")
    nested_blocks = not is_js
    token_re = _JS_TOKEN if is_js else (_ML_TOKEN if is_ml else _RE_TOKEN)

    out: list[str] = []
    i = 0
    n = len(source)

    while i < n:
        hit = token_re.search(source, i)
        if not hit:
            out.append(source[i:])
            break
        if hit.start() > i:
            out.append(source[i:hit.start()])
        i = hit.start()
        tok = hit.group(0)

        # String literals (and char / raw string literals in OCaml/ReasonML)
        # are preserved intact so comment delimiters inside them do not hide
        # later code and inline JS in template/raw strings is still checked.
        if is_js and tok in ("'", '"', "`"):
            quote = tok
            j = i + 1
            while j < n:
                if source[j] == "\\" and j + 1 < n:
                    j += 2
                    continue
                if source[j] == quote:
                    j += 1
                    break
                j += 1
            out.append(source[i:j])
            i = j
            continue

        if not is_js and tok == "'":
            m = _OCAML_CHAR.match(source, i)
            if m:
                out.append(m.group(0))
                i = m.end()
            else:
                out.append("'")
                i += 1
            continue

        if not is_js and tok == '"':
            j = i + 1
            while j < n:
                if source[j] == "\\" and j + 1 < n:
                    j += 2
                    continue
                if source[j] == '"':
                    j += 1
                    break
                j += 1
            out.append(source[i:j])
            i = j
            continue

        if not is_js and tok == "{":
            m = _RAW_STRING_OPEN.match(source, i)
            if m:
                closing = f"|{m.group(1)}}}"
                end = source.find(closing, m.end())
                j = n if end == -1 else end + len(closing)
                out.append(source[i:j])
                i = j
            else:
                out.append("{")
                i += 1
            continue

        if is_js and tok == "//":
            end = source.find("\n", i)
            j = n if end == -1 else end
            out.append(" " * (j - i))
            i = j
            continue

        if tok == open_block:
            depth = 1
            j = i + 2
            while j < n and depth > 0:
                next_close = source.find(close_block, j)
                next_open = source.find(open_block, j) if nested_blocks else -1
                if next_close == -1:
                    j = n
                    break
                if next_open != -1 and next_open < next_close:
                    depth += 1
                    j = next_open + 2
                else:
                    depth -= 1
                    j = next_close + 2
            out.append(_blank(source[i:j]))
            i = j
            continue

        out.append(tok)
        i += len(tok)

    return "".join(out)


def check_source(rel_path: str, source: str, suffix: str) -> list[tuple[int, str]]:
    """Return [(line_number, matched_text)] for disallowed clock/wait uses."""
    cleaned = strip_comments(source, suffix)
    lines = source.splitlines()
    allowed = ALLOWED.get(rel_path)
    violations: list[tuple[int, str]] = []
    for match in CLOCK_RE.finditer(cleaned):
        line = cleaned.count("\n", 0, match.start()) + 1
        line_text = lines[line - 1] if line - 1 < len(lines) else ""
        if allowed and allowed.search(line_text):
            continue
        violations.append((line, match.group(0)))
    return violations


def check_tree(test_dir: Path = Path("test")) -> list[str]:
    """Check every test source file under test_dir; return formatted errors."""
    base = test_dir.parent
    errors: list[str] = []
    for path in sorted(test_dir.rglob("*")):
        if not path.is_file() or path.suffix not in SUFFIXES:
            continue
        rel = path.relative_to(base).as_posix()
        source = path.read_text(encoding="utf-8")
        for line, matched in check_source(rel, source, path.suffix):
            errors.append(
                f"{rel}:{line}: disallowed clock or timed wait ({matched}); "
                "tests must use work counts or explicit coordination instead "
                "of clocks. See Test_PerfBudgets.re and bench/scaling."
            )
    return errors


def main(argv: list[str] | None = None) -> int:
    args = sys.argv[1:] if argv is None else argv
    test_dir = Path(args[0]) if args else Path("test")
    errors = check_tree(test_dir)
    if errors:
        for err in errors:
            print(err, file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
