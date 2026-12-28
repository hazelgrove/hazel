from pathlib import Path
p=Path('cross')
s=(p/'position37.py').read_text().replace('8412','8413')
s=s.replace('js.chmod(0o644)',Path('graph37/patch').read_text()+'\njs.chmod(0o644)')
(p/'graph37.py').write_text(s)
(p/'graph37.sh').write_text((p/'position37.sh').read_text().replace('position37.py','graph37.py').replace('8412','8413'))
