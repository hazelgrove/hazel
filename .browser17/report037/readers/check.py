import json
from pathlib import Path
if not __debug__:raise RuntimeError('assertions required')
rows=list(map(json.loads,Path('chain400-reads1/rows.jsonl').read_text().splitlines()))
assert [r['policy'].split('-')[0] for r in rows]==['Ordinary','StandingWasmRoot']
for r in rows:
 assert r['trial']==r['level']==0 and len(r['rows'])==6
 for x in r['rows']:
    assert all(v['diag']['ok'] and v['elab']['ok'] for v in x['audit'].values())
    t=x['reads']
    assert t['total']==1201 and t['n']==t['distinct']==399 and len(t['groups'])==1
 print(r['policy'],t['groups'])
