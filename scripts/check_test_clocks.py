"""Keep performance assertions in tests independent of the clock."""
import re
from pathlib import Path

clock = re.compile(
    r"\b(Sys\s*\.\s*time|Unix\s*\.\s*times?|gettimeofday|hrtime"
    r"|(?:performance|Date|Time_ns|Time_float|Time_unix|Time)\s*\.\s*now"
    r"|TimeUtil\s*\.\s*timed|JsUtil\s*\.\s*(?:precise_)?timestamp)\b"
)
for path in Path("test").rglob("*"):
    if path.suffix in {".re", ".rei", ".ml", ".mli", ".js", ".cjs", ".mjs"}:
        source = path.read_text()
        if match := clock.search(source):
            line = source.count("\n", 0, match.start()) + 1
            raise SystemExit(
                f"{path}:{line}: tests must use work counts instead of clocks. "
                "See Test_PerfBudgets.re and bench/scaling."
            )
