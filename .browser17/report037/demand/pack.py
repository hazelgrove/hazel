from pathlib import Path
import tarfile,io
with tarfile.open('demand/samples.tar.gz','w:gz') as dest:
 for tag in ['400-rootcheck','1600-rootcheck','400-rootfan','400-rootend','400-rootnames','400-roottime']:
    for leaf in ['rows.jsonl','browser.log']:
        p=Path('chain'+tag)/leaf
        b=p.read_bytes()
        if leaf=='browser.log':
            assert b'Traceback' not in b and b'CONSOLE uncaught' not in b
            b=b''.join(l for l in b.splitlines(True) if l.startswith((b'POWER ',b'CASE ',b'SUMMARY ',b'DIAGNOSTIC MISMATCH')))
        assert not any(s in b for s in [b'/home/matthew',b'ghp_',b'github_pat_',b'PRIVATE KEY-----'])
        f=tarfile.TarInfo(str(p));f.size=len(b);dest.addfile(f,io.BytesIO(b))
