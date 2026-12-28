from pathlib import Path
p=Path('cross')
s=(p/'refs37.py').read_text().replace('8408','8410')
s=s.replace('js.chmod(0o644)',Path('itemline/patch').read_text()+'\njs.chmod(0o644)')
(p/'item37.py').write_text(s)
(p/'item37.sh').write_text((p/'refs37.sh').read_text().replace('refs37.py','item37.py').replace('8408','8410'))
