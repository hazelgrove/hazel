"""Validate instrument-free sessions separately from the work counts."""
from pathlib import Path
from statistics import median
import json,sys
sys.path.insert(0,'next')
from analyze import scale_hash
if not __debug__:raise RuntimeError('Keep assertions enabled')
folder=Path('chain400-roottime')
rows=list(map(json.loads,(folder/'rows.jsonl').read_text().splitlines()))
modes=['Ordinary','StandingWasm','StandingWasmRoot']
assert [(r['trial'],r['policy'].split('-')[0]) for r in rows]==[(t,m) for t in (1,2,0) for m in (modes[::-1] if t==2 else modes)]
log=(folder/'browser.log').read_text()
assert log.count('POWER ')==18 and log.count('SUMMARY chain')==9
assert 'DIAGNOSTIC MISMATCH' not in log and 'Traceback' not in log
samples={m:[] for m in modes}
for r in rows:
    assert r['shape']=='two' and r['level']==0 and [r['original']]+[x['sha'] for x in r['rows']]==scale_hash(400,'two',False)
    seq=[]
    for x in [r['initial']]+r['rows']:
        [c]=[v for v in x['cells'] if not v['hidden']]
        [(start,ms)]=[(b,d) for k,b,d,z in c['gap'] if k=='matched']
        assert c['start']<=start and start+ms<=c['end']+1e-5 and ms>0
        assert [v['method'] for v in x['nested']]==['Fresh','Fresh']
        if r['trial']==0:
            assert [d for k,b,d,z in c['gap'] if k=='clocks']==[0]
            assert set(x['audit'])=={'1','2'} and all(v['elab']['ok'] and v['diag']['ok'] and v['hasType'] for v in x['audit'].values())
        seq.append(round(ms,4))
    if r['trial']:samples[r['policy'].split('-')[0]].append(seq)
for m,s in samples.items():
    print(m,s,'B',median(a[0] for a in s),'A',median(y for a in s for y in a[1:]))
