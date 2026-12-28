"""Check the two-reader trace, including the known stale-context witness."""
import json
from itertools import permutations
from pathlib import Path

if not __debug__:
    raise RuntimeError("Run without -O to enable checks")


def read(label):
    row = json.loads(Path(f"chain400-{label}/rows.jsonl").read_text())
    assert row["policy"] == "Ordinary-Stable"
    return row["replay"]


runs = read("smoke")
methods = ["Fresh", "Ordinary", "Adapton"]
assert len(runs) == 21
assert [r["method"] for r in runs[:3]] == methods
orders = {tuple(r["method"] for r in runs[i:i+3]) for i in range(3, 21, 3)}
assert orders == set(permutations(methods))
for index, run in enumerate(runs):
    assert run["audit"] == (index < 3)
    assert len(run["actions"]) == 6
    for i, action in enumerate(run["actions"]):
        fresh = run["method"] == "Fresh"
        expected = (401, 401) if fresh or i == 0 else (1, 1) if i == 1 else (3, 399)
        assert (action["bodies"], action["summed"]) == expected
        if run["method"] == "Adapton":
            assert action["work"]["submitted"] == int(i > 0)
        if not run["audit"]:
            continue
        assert action["check"]["diag"]["ok"] and action["check"]["elab"]["ok"]
        ctx = action["contexts"]
        assert ctx["missing"] == ctx["input"] == 0
        assert ctx["stale"] == (1193 if not fresh and i in (2, 4) else 0)
        if not fresh:
            ref = runs[1]["actions"][i]["contexts"]
            assert ctx["sites"] == ref["sites"] and ctx["sums"] == ref["sums"]

controls = read("omit2")
assert [r["mutation"] for r in controls] == [None] * 3 + methods[1:]
for run in controls:
    failures = [i for i, a in enumerate(run["actions"]) if not a["check"]["diag"]["ok"]]
    assert failures == ([2, 4] if run["mutation"] else [])
print("Six orders and both omission controls passed. Both incremental arms still expose stale contexts.")
