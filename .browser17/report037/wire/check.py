from pathlib import Path
import json
if not __debug__:raise RuntimeError('assertions required')
for n in (400,1600):
    d=Path(f'chain{n}-send2')
    r=json.loads((d/'rows.jsonl').read_text())
    log=(d/'browser.log').read_text()
    assert 'Traceback' not in log and 'DIAGNOSTIC MISMATCH' not in log
    assert r['trial']==r['level']==0 and r['shape']=='end' and len(r['rows'])==5
    for i,x in enumerate([r['initial']]+r['rows']):
        assert [z['method'] for z in x['nested']]==['Fresh','Fresh']
        assert set(x['audit'])=={'1','2'} and all(v['diag']['ok'] and v['elab']['ok'] for v in x['audit'].values())
        c=x['audit']['1']['compact']
        assert all(c['valid'].values()) and c['expected']==c['matched']==c['actual']==4*n+1
        wire=c['wire'];recv=x['wire']
        assert recv['ok'] and recv['shared'] and recv['initial']==(not i)
        assert recv['n']==3*n+1 and recv['expanded']==n
        assert wire['reads']==wire['entries']==recv['changed']==3
        assert (wire['prefix']>0)==(not i)
        print(n,i,wire['prefix'],wire['delta'],wire['control'],recv['n'])
