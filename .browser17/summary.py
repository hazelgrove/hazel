"""Validate paired browser data. Pass a directory containing rows.jsonl files."""
from pathlib import Path
from statistics import median
from collections import Counter
import json,sys

def history(a):
    return a['kind'] in ('branch undo','branch redo','deep undo','redo')
def category(a):
    if history(a):
        if not a['fast']:return 'history: deferred miss'
        # The group-by example runs an ancillary check after the two hits.
        # A late user-only hit on a deferred miss does not qualify.
        paths=a['paths']
        both=any(x==3 and y==2 for x,y in zip(paths,paths[1:]))
        return 'history: both reused' if both else 'history: immediate fallback'
    if a['kind'] in ('burst','correction'):return 'typing bursts'
    if a['kind'] in ('branch','new branch'):return 'branch edits'
    return a['kind']

def compare(label,pairs,fn):
    if not pairs:return
    a,b=zip(*[(fn(l),fn(r)) for l,r in pairs])
    change=median(100*(y/x-1) for x,y in zip(a,b))
    print(f'{label:28} {len(a):4} {median(a):9.1f} {median(b):9.1f} {change:+8.1f}% {sum(y<x for x,y in zip(a,b)):4}')
def total(r):
    return sum(a['elapsed'] for a in r['rows'])

def summarize(name,P):
    print(name)
    compare('session incl. typing',P,total)
    compare('session excluding key gaps',P,lambda r:sum(a['settled'] for a in r['rows']))
    compare('final heap MiB',P,lambda r:r['after']['MiB'])
    Q=[z for d,v in P for z in zip(d['rows'],v['rows'])]
    def latency(label,fn):
        pairs=[(a,b) for a,b in Q if fn(b)]
        compare(label,pairs,lambda r:r['settled'])
        if name=='ALL':compare('  first frame (last key)',pairs,lambda r:r['frames'][-1])
    latency('history',history)
    for k in sorted({category(v) for d,v in Q}):
        latency(k,lambda a:category(a)==k)
    forward=lambda r:sum(a['elapsed'] for a in r['rows'] if not history(a) and a['kind']!='pending')
    compare('forward only incl. gaps',P,forward)
    if name=='ALL':
        print('Forward-only ms',round(sum(forward(d) for d,v in P)),round(sum(forward(v) for d,v in P)))
        for k in ['deep undo','branch undo','branch redo','redo']:
            latency(k,lambda a:a['kind']==k)
        bursts=[p for p in Q if category(p[1])=='typing bursts']
        compare('burst per key frames',[(x,y) for a,b in bursts for x,y in zip(a['frames'],b['frames'])],lambda x:x)
        for i in (0,1):
            gaps=[y-x for p in bursts for ts in [[e['t'] for e in p[i]['events'] if e['name']=='key']] for x,y in zip(ts,ts[1:])]
            print('Inter-key ms',i,round(median(gaps),1),round(max(gaps),1))
        print('Events per arm',sum(len(a['keys']) for a,b in Q))
        print('Diagnostic transitions',sum(a['diag']!=d['rows'][i-1]['diag'] for d,v in P for i,a in enumerate(d['rows']) if i))
        print('Active ms',round(sum(total(d) for d,v in P)),round(sum(total(v) for d,v in P)))
        print('History paths',Counter((b['fast'],tuple(b['paths'])) for a,b in Q if history(b)))
        print('Pending paths',Counter((b['fast'],tuple(b['paths'])) for a,b in Q if b['kind']=='pending'))

runs={}
for file in Path(sys.argv[1]).rglob('rows.jsonl'):
    for line in file.read_text().splitlines():
        r=json.loads(line)
        if 'name' not in r:continue
        ix=(r['name'],r['trial'],r['cap'])
        assert ix not in runs
        runs[ix]=r
pairs=[]
print('Measure                         n       dev    reuse  paired %  wins')
for name in sorted({key[0] for key in runs}):
    P=[]
    for trial in range(4):
        d,v=(runs[name,trial,c] for c in (0,-3))
        assert d['original']==v['original'] and len(d['rows'])==len(v['rows'])==18
        for a,b in zip(d['rows'],v['rows']):
            assert all(a[k]==b[k] for k in ['kind','keys','sha','diag'])
            for r in (a,b):
                assert len(r['paths'])>=2 and len(r['frames'])==len(r['keys'])
        P.append((d,v))
    summarize(name,P)
    pairs.extend(P)
assert pairs
summarize('ALL',pairs)
