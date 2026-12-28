from pathlib import Path
p=Path('cross')
s=(p/'scoperoot.py').read_text().replace('8397','8406')
for name in ['patch','viewpatch']:
 s=s.replace('js.chmod(0o644)',Path('scope/'+name).read_text()+'\njs.chmod(0o644)')
(p/'view37.py').write_text(s)
(p/'view37.sh').write_text((p/'scoperoot.sh').read_text().replace('scoperoot.py','view37.py').replace('8397','8406'))
