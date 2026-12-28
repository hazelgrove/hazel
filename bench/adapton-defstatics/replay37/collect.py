"""Extract measured calls and parity checks. Remove unrelated editor events and logs."""
from pathlib import Path
import json,gzip,hashlib,sys
if not __debug__:raise RuntimeError("Run with assertions")
def collect(job):
    log=(job/'browser.log').read_text()
    assert 'Traceback' not in log and 'CONSOLE uncaught' not in log
    lines=(job/'rows.jsonl').read_text().splitlines()
    assert len(lines)==1 and 'SUMMARY chain' in log
    row=json.loads(lines[0])
    assert row['initial']['path']==['selected','linear'] and row['policy']=='Ordinary-Stable'
    meta=[x for x in log.splitlines() if x.startswith('POWER ')]
    assert len(meta)==2
    return dict(name=row['name'],shape=row['shape'],chars=row['chars'],source=row['original'],
                edits=[{k:r[k] for k in ['kind','keys','sha']} for r in row['rows']],
                environment=meta,replay=row['replay'])
data={}
for d in sorted(Path('.').glob('chain*-shared-*')):
    if (d/'rows.jsonl').exists() and (d/'rows.jsonl').stat().st_size:
        r=collect(d)
        data[d.name.split('-shared-')[0][5:]+'-'+r['shape']]=r
data['mutation']=collect(Path('chain400-omit2'))
blob=json.dumps(data,separators=(',',':')).encode()
assert b'/home/' not in blob and b'github_pat_' not in blob
Path('shared-items.json.gz').write_bytes(gzip.compress(blob,mtime=0))
print('Collected',list(data))
