import json, statistics as st, sys
sys.path.insert(0, "bench")
import test_times as tt
runs = [json.load(open(f)) for f in sys.argv[1:]]
out = {"n": len(runs), "kinds": [r["kind"] for r in runs], "shards": [r["shards"] for r in runs],
       "build": [r["build"]["secs"] for r in runs], "run": [r["run"]["secs"] for r in runs],
       "testsum": [round(sum(r["run"]["tests"].values()), 1) for r in runs],
       "scripts": [r["scripts"]["secs"] for r in runs], "steps": [len(r["build"]["steps"]) for r in runs],
       "unmeasured": [sum(v[1] is None for v in r["build"]["steps"].values()) for r in runs]}
import collections
dig = collections.Counter(n for n in runs[0]["build"]["steps"] if len({r["build"]["steps"].get(n, [0])[0] for r in runs}) > 1)
out["digest_varies"] = [len(dig), list(dig)[:20]]
def table(dicts, k):
    names = sorted(set.intersection(*map(set, dicts)), key=lambda n: -st.mean(d[n] for d in dicts))[:k]
    return {n: [round(d[n], 2) for d in dicts] for n in names}
out["tests"] = table([r["run"]["tests"] for r in runs], 60)
out["modules"] = table([tt.module_times(r["build"]["steps"]) for r in runs], 30)
suites = []
for r in runs:
    s = {}
    for n, v in r["run"]["tests"].items(): s[n.split(" › ")[0]] = s.get(n.split(" › ")[0], 0) + v
    suites.append(s)
out["suites"] = table(suites, 30)
out["instructions"] = [r["run"]["instructions"] for r in runs]
out["rate"] = [round((tt.rate(r["run"]) or 0) / 1e9, 3) for r in runs]
import itertools
def worst(b, h):
    """As if everything of ours had changed, and only the libraries not."""
    h = json.loads(json.dumps(h))
    for n, v in h["build"]["steps"].items():
        if not n.startswith(".js/"): v[0] = "changed"
    p = tt.compare_numbers(b, h)
    return [round(tt.change_pct(p[0]), 2), round(tt.change_pct(p[1]), 2), len(p[0]["slower"]), len(p[1]["slower"])]
out["pairs"] = [worst(a, b) for a, b in itertools.permutations(runs, 2)]
print(json.dumps(out, ensure_ascii=False)[:60000])
