"""Regression witness for stored context divergence on the pinned ordinary checker."""
import json
from pathlib import Path
if not __debug__:raise RuntimeError('assertions required')
rows=list(map(json.loads,Path('chain400-dsctx3/rows.jsonl').read_text().splitlines()))
assert [r['shape'] for r in rows]==['rename99','renameMany']
for r,(wrong,total) in zip(rows,[(1193,1201),(1095,1299)]):
 assert r['policy'].startswith('Ordinary-') and r['trial']==r['level']==0 and len(r['rows'])==6
 for i,x in enumerate([r['initial']]+r['rows']):
    assert all(v['diag']['ok'] and v['elab']['ok'] for v in x['audit'].values())
    t=x['audit']['1']['scopeCounts']
    assert t['inputs']==[0,401,0]
    assert t['contexts']==[0 if i in (0,2) else wrong,total]
 print(r['shape'],'ordinary stored context discrepancy reproduced',wrong,total)
