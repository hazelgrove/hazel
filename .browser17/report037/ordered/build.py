from pathlib import Path
p=Path('cross')
s=(p/'auditroot.py').read_text().replace('8395','8400')
s=s.replace('js.chmod(0o644)',Path('ordered/patch').read_text()+'\njs.chmod(0o644)')
s=s.replace("if shape=='fan':",'''if shape=='double':
            return result.replace(f'a{n//2-1} = b0 + '+prev+' in',f'a{n//2-1} = (b0 + '+prev+') + (b0 + '+prev+') in')
        if shape=='fan':''')
(p/'order37.py').write_text(s)
(p/'order37.sh').write_text((p/'auditroot.sh').read_text().replace('auditroot.py','order37.py').replace('8395','8400'))
