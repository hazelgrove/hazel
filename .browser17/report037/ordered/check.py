from pathlib import Path
import json,sys
if not __debug__:raise RuntimeError('assertions required')
sys.path.insert(0,'next')
from analyze import scale_hash
for n,shapes in [(400,['fan','double','two']),(1600,['fan'])]:
    d=Path(f'chain{n}-owner3')
    rows=list(map(json.loads,(d/'rows.jsonl').read_text().splitlines()))
    assert [r['shape'] for r in rows]==shapes
    log=(d/'browser.log').read_text()
    assert 'DIAGNOSTIC MISMATCH' not in log and 'Traceback' not in log
    for r in rows:
        s=r['shape']
        assert r['level']==r['trial']==0 and len(r['rows'])==2
        if s!='double':assert [r['original']]+[x['sha'] for x in r['rows']]==scale_hash(n,s,False)
        for i,x in enumerate([r['initial']]+r['rows']):
            assert [z['method'] for z in x['nested']]==['Fresh','Fresh']
            assert set(x['audit'])=={'1','2'}
            assert all(v['diag']['ok'] and v['elab']['ok'] and v['hasType'] for v in x['audit'].values())
            expected={'fan':50,'double':2,'two':1}[s] if i==1 else 0
            assert x['audit']['1']['n']==expected
            [t]=[c['traffic'] for c in x['cells'] if not c['hidden']]
            if i:
                assert t['owners']==(52 if s=='fan' else 3)
                if s=='fan':assert t['entries']==152
                print(n,s,i,expected,t['owners'],t['entries'],t['joins'],t['copied'])
