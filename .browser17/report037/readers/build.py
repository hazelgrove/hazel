from pathlib import Path
p=Path('cross')
s=(p/'view37.py').read_text().replace('8406','8407')
patch=r"""
patch('function saveAudit37(a,g,l,m,lane37){',Path('../readers/meter.js').read_text()+'function saveAudit37(a,g,l,m,lane37){')
patch('t437=performance.now();','t437=performance.now();if(globalThis.__lane37===1)watchContext37(c);')
"""
s=s.replace('js.chmod(0o644)',patch+'\njs.chmod(0o644)')
s=s.replace('if(scopeCounts){','if(scopeCounts&&currentVersion37){')
s=s.replace("            initial['audit']=",'''            initial['reads']=p.evaluate("__takeMeter37()")
            initial['audit']=''').replace('            r=step(p,kind,keys)','''            r=step(p,kind,keys)
            r['reads']=p.evaluate("__takeMeter37()")''')
(p/'reads37.py').write_text(s)
(p/'reads37.sh').write_text((p/'view37.sh').read_text().replace('view37.py','reads37.py').replace('8406','8407'))
