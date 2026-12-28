from pathlib import Path
import json,sys
if not __debug__:raise RuntimeError('assertions required')
sys.path.insert(0,'next')
from analyze import known
for n,tag,locations in [(400,'view3',[99,199]),(1600,'view4',[799])]:
 d=Path(f'chain{n}-{tag}')
 log=(d/'browser.log').read_text()
 assert not any(w in log for w in ['DIAGNOSTIC MISMATCH','Traceback','ERROR Array','STACK37'])
 rows=list(map(json.loads,(d/'rows.jsonl').read_text().splitlines()))
 assert len(rows)==len(locations)
 for r,site in zip(rows,locations):
    assert r['trial']==r['level']==0 and r['shape']==f'rename{site}' and len(r['rows'])==6
    if n==400:assert [r['original']]+[x['sha'] for x in r['rows']]==known[r['shape']]
    for i,x in enumerate([r['initial']]+r['rows']):
        assert [v['method'] for v in x['nested']]==['Fresh','Fresh']
        assert set(x['audit'])=={'1','2'} and all(v['diag']['ok'] and v['elab']['ok'] for v in x['audit'].values())
        a=x['audit']['1']['scopeCounts']
        assert a['contexts'][1]==3*n+1 and a['view']==[0,0,0]
        assert a['finishes']==n
        if not i:
            assert a['steps']==n and not a['puts']
            continue
        assert a['steps']==a['cuts']==2 and a['puts']==1 and a['sites']==[1,2*site]
        assert a['contexts'][0]==(0 if i==2 else 3*n-4)
        [cell]=[v for v in x['cells'] if not v['hidden']]
        assert [(b,c) for k,_,b,c in cell['gap'] if k=='uses37']==([(0,1)] if i%2 else [(1,0)])
    print(n,site,'indexed lookups passed. Raw stale contexts',a['contexts'])
