from pathlib import Path
p=Path('cross')
for new,port in [('compact',8398),('dropuse',8399)]:
 s=(p/'auditroot.py').read_text()
 if new=='dropuse':
    neg=(p/'negative37.py').read_text()
    def region(t):
        return t[t.index('            for _ in ',t.index("        if shape=='end':")):t.index("        elif shape.startswith('rename'):",t.index("        if shape=='end':"))]
    a=s.index('            for key,tail in')
    s=s[:a]+region(neg)+s[s.index("        elif shape.startswith('rename'):",a):]
    normalizer=Path("next/editpatch").read_text().split("    # DefStatics lists")[1].split("\n",1)[1]
    normalizer=normalizer.replace("val=copied37;","copied37.raw37=val[3];val=copied37;")
    s=s.replace("js.chmod(0o644)","if True:\n"+normalizer+"\njs.chmod(0o644)")
    s=s.replace("var check37=diagnosticRoot37(m[3]);","var rawMap37=m.raw37||m[3],check37=diagnosticRoot37(rawMap37);")
    s=s.replace("XD(aS4(m[3])","XD(aS4(rawMap37)").replace("XD(bbV(m[3])","XD(bbV(rawMap37)")
 s=s.replace('js.chmod(0o644)',Path('compact/patch').read_text()+'\njs.chmod(0o644)')
 (p/(new+'.py')).write_text(s.replace('8395',str(port)))
 (p/(new+'.sh')).write_text((p/'auditroot.sh').read_text().replace('auditroot.py',new+'.py').replace('8395',str(port)))
