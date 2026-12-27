"""Per-definition client vs dev and validated history-only control (ms)."""
import json,sys,statistics
from pathlib import Path
from statistics import median as m
from collections import defaultdict
runs={}
for f in Path(sys.argv[1]).rglob("rows.jsonl"):
    for l in f.read_text().splitlines():
        r=json.loads(l)
        ix=r['name'],r['trial'],r['cap']
        assert ix not in runs
        runs[ix]=r
def fw(r): return r['kind'] in ('edit','branch','new branch','burst','correction')
def report(name,triples):
    def metric(label,ts,fn):
        a,b,c=zip(*[[fn(r) for r in t] for t in ts])
        print(label,len(a),*(round(m(x),3) for x in (a,b,c)),
              'vs dev/control %',*(round(m((z-x)/x*100 for x,z in zip(v,c) if x),2) if all(v) else '-' for v in (a,b)),
              'wins',*(sum(z<x for x,z in zip(v,c)) for v in (a,b)))
    print(name, 'dev history definitions')
    metric('session',triples,lambda r:sum(x['elapsed'] for x in r['rows']))
    metric('forward',triples,lambda r:sum(x['elapsed'] for x in r['rows'] if fw(x)))
    metric('forward-check',triples,lambda r:sum(sum(x['checks']) for x in r['rows'] if fw(x)))
    metric('heap',triples,lambda r:r['after']['MiB'])
    steps=[p for t in triples for p in zip(*(r['rows'] for r in t))]
    forwards=[p for p in steps if fw(p[0])]
    for label,ts in [('edits',[p for p in forwards if p[0]['kind']=='edit']),
                     ('bursts',[p for p in forwards if p[0]['kind'] in ('burst','correction')]),
                     ('branches',[p for p in forwards if p[0]['kind'] in ('branch','new branch')]),
                     ('history',[p for p in steps if not fw(p[0])])]:
        metric(label,ts,lambda a:a['settled'])
    metric('forward per key', [t for p in forwards for t in zip(*(a['frames'] for a in p))],lambda v:v)
    metric('checker',forwards,lambda r:sum(r['checks']))
    requested,evaluated=[sum(p[2][k] for p in forwards) for k in ['requests','evaluated']]
    print('requests runs hits',requested,evaluated,requested-evaluated)
    assert all(not a['requests'] for p in steps for a in p[:2])
    assert 0<=evaluated<=requested
all_trials=[]
for name in sorted(set(k[0] for k in runs)):
    ts=[tuple(runs[name,i,c] for c in (0,-3,-4)) for i in range(4)]
    for t in ts:
        assert len(set(r['original'] for r in t))==1
        assert all(len(r['rows'])==18 for r in t)
        for p in zip(*(r['rows'] for r in t)):
            assert all(all(a[k]==p[0][k] for k in ('kind','keys','sha','diag')) for a in p)
    report(name,ts)
    all_trials+=ts
assert all_trials
report('ALL',all_trials)
