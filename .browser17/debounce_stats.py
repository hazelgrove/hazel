"""Summarize the browser arms. Input: unzipped session artifacts."""
from statistics import median
from pathlib import Path
import sys,json,math
policies=['dev','225','adaptive']
if any('dev-adaptive' in file.read_text() for file in Path(sys.argv[1]).rglob('rows.jsonl')):
    policies.append('dev-adaptive')
index={}
for file in Path(sys.argv[1]).rglob('rows.jsonl'):
    for line in file.read_text().splitlines():
        r=json.loads(line)
        k=(r['name'],r['gap']),r['trial'],r['policy']
        assert k not in index
        index[k]=r
cases=sorted(set(k[0] for k in index))
assert cases
for name in cases:
    for i in range(len(policies)):
        group=[index[name,i,p] for p in policies]
        assert len({r['original'] for r in group})==1
        assert all(len(r['rows'])==18 for r in group)
        for actions in zip(*(r['rows'] for r in group)):
            assert all(all(a[k]==actions[0][k] for k in ('kind','keys','sha','diag')) for a in actions)
            for p,a in zip(policies,actions):
                assert a['early']+a['repeat']+1==a['refreshes']
                assert all(85<=ms<=225 if p.endswith('adaptive') else ms==(225 if p=='dev' else int(p)) for _,ms,*_ in a['delays'])
def show(names):
    print('Programs',names)
    for p in policies:
        runs=[index[n,i,p] for n in names for i in range(len(policies))]
        def fwd(a):return a['kind'] in ('edit','burst','correction','branch','new branch')
        def burst(a):return a['kind'] in ('burst','correction')
        def total(r,fn,k):return sum(a[k] for a in r['rows'] if fn(a))
        print(p,'per session medians: all ms, forward ms, all CPU ms, forward CPU ms',
              *[round(median(total(r,fn,k) for r in runs),2) for k in ['elapsed','cpu'] for fn in [lambda a:True,fwd]])
        for label,fn in [('forward',fwd),('edit',lambda a:a['kind']=='edit'),('burst',burst),
                         ('pending',lambda a:a['kind']=='pending'),('history',lambda a:not fwd(a) and a['kind']!='pending')]:
            rows=[a for r in runs for a in r['rows'] if fn(a)]
            t=sorted(a['settled'] for a in rows)
            frames=[x for a in rows for x in a['frames']]
            ds=[d[1] for a in rows for d in a['delays']]
            values=dict(n=len(rows),whole_ms=median(a["elapsed"] for a in rows),median_ms=median(t),p95_ms=t[math.ceil(len(t)*.95)-1],
                        frame_ms=median(frames),delay_ms=median(ds) if ds else 0,
                        mean_cpu_ms=sum(a['cpu'] for a in rows)/len(rows),
                        renderer_ms=sum(a['renderer'] for a in rows)/len(rows),
                        terminated=sum(a['lost'] for a in rows),
                        early=sum(a['early'] for a in rows),repeats=sum(a['repeat'] for a in rows),
                        early_evaluations=sum(a['early_runs'] for a in rows),
                        checks=sum(len(a['checks']) for a in rows),
                        checker_ms=sum(sum(a['checks']) for a in rows))
            print(p,label,json.dumps({k:round(v,2) for k,v in values.items()}))
show(cases)
