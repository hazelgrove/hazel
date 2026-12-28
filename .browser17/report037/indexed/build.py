from pathlib import Path
p=Path('cross')
s=(p/'refs37.py').read_text().replace('8408','8409')
s=s.replace('js.chmod(0o644)',Path('indexed/patch').read_text()+'\njs.chmod(0o644)')
(p/'indexed37.py').write_text(s)
(p/'indexed37.sh').write_text((p/'refs37.sh').read_text().replace('refs37.py','indexed37.py').replace('8408','8409'))
