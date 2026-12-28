"""Collect selected audit rows and a restricted log for each passing run."""
from pathlib import Path
import io,tarfile,hashlib
names=['400-compact2','1600-compact2','400-drop2','400-owner3','1600-owner3','400-send2','1600-send2','400-view3','1600-view4','400-reads1','400-refs1','400-many1','1600-refs1','400-direct1','1600-direct1','400-dsctx3','400-pos3','400-graph1','400-discovery1']
with tarfile.open('compact/samples.tar.gz','w:gz') as dest:
 for name in names:
    for leaf in ['rows.jsonl','browser.log']:
        path=Path('chain'+name)/leaf
        b=path.read_bytes()
        assert b and not any(t in b for t in [b'Traceback',b'CONSOLE uncaught',b'DIAGNOSTIC MISMATCH'])
        if leaf=='browser.log':
            b=b''.join(l for l in b.splitlines(True) if l.startswith((b'POWER ',b'CASE ',b'SUMMARY ')))
        assert not any(t in b for t in [b'/home/',b'ghp_',b'github_pat_',b'PRIVATE KEY-----'])
        item=tarfile.TarInfo(str(path));item.size=len(b);dest.addfile(item,io.BytesIO(b))
print(hashlib.sha256(Path('compact/samples.tar.gz').read_bytes()).hexdigest())
