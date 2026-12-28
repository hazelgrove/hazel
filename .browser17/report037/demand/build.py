from pathlib import Path
p=Path('cross')
extra="""
patch('function\\nbZ$(',Path('../demand/root.js').read_text()+'function\\nbZ$(')
patch('m=aS4(g),n=bbV(g);','summary37=globalThis.__root37&&globalThis.__lane37===1?diagnosticRoot37(g):null,m=summary37?summary37[0]:aS4(g),n=summary37?summary37[1]:bbV(g);')
"""
for driver,name,port in [('foldcounts','auditroot',8395),('scale37','timeroot',8396),('edited37','scoperoot',8397)]:
 s=(p/(driver+'.py')).read_text()
 s=s.replace("window.__fast37=v.includes", "window.__root37=v.includes('Root');v=v.replace('Root','');window.__fast37=v.includes")
 if driver!="scale37":s=s.replace("js.chmod(0o644)",Path("demand/auditpatch").read_text()+"\njs.chmod(0o644)")
 s=s.replace('js.chmod(0o644)',extra+'\njs.chmod(0o644)')
 if driver=='foldcounts':
    s=s.replace('{names:0,steps:0','{built:0,shared:0,emit:0,cons:0,names:0,steps:0')
    pos=s.index('js.chmod(0o644)')
    s=s[:pos]+"""patch('i=beR(a,e[4],b,0,0),k=c_G(e)','meter37=globalThis.__diag37,ds37=meter37?(meter37.dsRoot=1,1):0,i=beR(a,e[4],b,0,0),k=c_G(e)')\n"""+s[pos:]
 if driver=='edited37':
    # Normalize warning payloads only after capturing the map the root actually saw.
    s=s.replace('val=copied37;', 'if(globalThis.__audit37)copied37.original37=val[3];val=copied37;')
    s=s.replace('var check37=diagnosticRoot37(m[3]);','var sourceMap37=m.original37||m[3],check37=diagnosticRoot37(sourceMap37);')
    s=s.replace('XD(aS4(m[3])','XD(aS4(sourceMap37)').replace('XD(bbV(m[3])','XD(bbV(sourceMap37)')
 old={'foldcounts' :8394,'scale37':8386,'edited37':8387}[driver]
 (p/(name+'.py')).write_text(s.replace(str(old),str(port)))
 (p/(name+'.sh')).write_text((p/(driver+'.sh')).read_text().replace(driver+'.py',name+'.py').replace(str(old),str(port)))
