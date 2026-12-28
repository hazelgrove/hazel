import json,hashlib
from pathlib import Path
if not __debug__:raise RuntimeError('assertions required')
for n,tag in [(400,'compact2'),(1600,'compact2'),(400,'drop2')]:
    p=Path(f'chain{n}-{tag}')
    r=json.loads((p/'rows.jsonl').read_text())
    log=(p/'browser.log').read_text()
    assert 'DIAGNOSTIC MISMATCH' not in log and 'Traceback' not in log
    assert r['trial']==0 and r['shape']=='end' and r['level']==0
    assert len(r['rows'])==(3 if tag=='drop2' else 5)
    for i,x in enumerate([r['initial']]+r['rows']):
        assert [z['method'] for z in x['nested']]==['Fresh','Fresh']
        assert set(x['audit'])=={'1','2'}
        assert all(v['diag']['ok'] and v['elab']['ok'] and v['hasType'] for v in x['audit'].values())
        c=x['audit']['1']['compact']
        if tag=='drop2' and i%2:
            assert c['fallback']=='body signature'
            print(n,tag,i,'fallback')
        else:
            assert all(c['valid'].values()) and c['expanded']==n
            assert c['matched']==c['expected']==c['actual']==4*n+1
            assert c['ops']==3 and 0<c['stats']['built']<50
            print(n,tag,i,c['stats']['built'],c['matched'])
