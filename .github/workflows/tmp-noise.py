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
print(json.dumps(out, ensure_ascii=False)[:60000])
