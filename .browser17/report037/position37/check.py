import json
from pathlib import Path
if not __debug__:raise RuntimeError('assertions required')
import sys
job=sys.argv[1] if len(sys.argv)>1 else 'pos3'
rows=list(map(json.loads,Path(f'chain400-{job}/rows.jsonl').read_text().splitlines()))
assert [r['shape'] for r in rows]==['renameMissing','renameMany','rename99']
for r in rows:
 assert r['policy'].startswith('Ordinary-') and r['trial']==r['level']==0 and len(r['rows'])==6
 for i,x in enumerate([r['initial']]+r['rows']):
    assert all(v['diag']['ok'] and v['elab']['ok'] for v in x['audit'].values())
    t=x['audit']['1']['scopeCounts']
    assert t['inputs']==[0,401,0] and t['view']==[0,0,0]
    total=1299 if r['shape']=='renameMany' else 1201
    assert t['contexts']==[0 if i in (0,2) else (1095 if total==1299 else 1193),total]
    assert t['writes']==(1 if i else 400)
    bound=r['shape']!='renameMissing' or i in (1,3,5)
    for pos in (6,198):
        expect=dict(bound=bound,fields=[],checks=1,freeA=pos==198 or total==1299)
        assert t['reader'+str(pos)]==expect,(i,t,expect)
 print(r['shape'],'14 scratch checks and 7 version comparisons passed')
