from pathlib import Path
p=Path('cross')
s=(p/'compact.py').read_text().replace('8398','8401')
extra=r"""
patch('function prepareCompact37(initial){',Path('../wire/producer.js').read_text()+'function prepareCompact37(initial){')
patch('return {nodes:plan.nodes,tail,elab:', '''const keys=new Set();
 for(const [,ids] of ops)for(let p=ids;p;p=p[2])keys.add(p[1]);
 return {keys,nodes:plan.nodes,tail,elab:''')
patch('const full=expandCompact37(result);','const wire=auditWire37(plan,result,cur),full=expandCompact37(result);')
patch('return cur.audit={valid,expected','return cur.audit={wire,valid,expected')
worker=Path('site/worker.js')
w=worker.read_text()
assert w.count('function\nW$(a,b){')==1
worker.chmod(0o644)
worker.write_text(w.replace('function\nW$(a,b){',Path('../wire/receiver.js').read_text()+'function\nW$(a,b){'))
"""
s=s.replace('js.chmod(0o644)',extra+'\njs.chmod(0o644)')
for key in ['initial','r']:
 line=next(l for l in s.splitlines() if key+"['audit']=p.evaluate" in l)
 s=s.replace(line,line+'\n'+line[:line.index(key+'[')]+key+"['wire']=p.evaluate('globalThis.__compactPending37')")
(p/'send37.py').write_text(s)
(p/'send37.sh').write_text((p/'compact.sh').read_text().replace('compact.py','send37.py').replace('8398','8401'))
