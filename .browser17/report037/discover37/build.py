from pathlib import Path
p=Path('cross')
s=(p/'graph37.py').read_text().replace('8413','8414')
s=s.replace("Path('../graph37/root.js').read_text()", "Path('../discover37/root.js').read_text()")
s=s.replace('js.chmod(0o644)',Path('discover37/patch').read_text()+'\njs.chmod(0o644)')
(p/'discover37.py').write_text(s)
(p/'discover37.sh').write_text((p/'graph37.sh').read_text().replace('graph37.py','discover37.py').replace('8413','8414'))
