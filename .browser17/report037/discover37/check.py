import json, subprocess, sys
from pathlib import Path
if not __debug__:raise RuntimeError('assertions required')
subprocess.run([sys.executable,'position37/check.py','discovery1'],check=True)
for line in Path('chain400-discovery1/rows.jsonl').read_text().splitlines():
 r=json.loads(line)
 for i,x in enumerate([r['initial']]+r['rows']):
    stats=x['audit']['1']['scopeCounts']['graph']
    both=i==0 or r['shape']=='renameMany'
    reads=stats.pop('lookups')
    assert reads[1]>0 and (reads[0]>0)==(r['shape']=='renameMany')
    assert stats==dict(joins=1,diff=[[],[]],runs=[int(both),1]),(r['shape'],i,stats)
 print(r['shape'],'two-item demand passed')
