from pathlib import Path
p=Path('cross')
def save(name,s):
 (p/(name+'.py')).write_text(s)
 (p/(name+'.sh')).write_text((p/'matched.sh').read_text().replace('matched.py',name+'.py').replace('8386','8387'))
s=(p/'lean37.py').read_text().replace('8386','8387')
s=s.replace("v=v.split('-')[0].replace('Wasm','');","window.__split37=v.includes('Split');v=v.split('-')[0].replace('Wasm','').replace('Split','');")
s=s.replace('js.chmod(0o644)',"""patch('function\\nc_I(a){',"""+repr(Path('next/pieces.js').read_text())+""" + 'function\\nc_I(a){')
patch('y=globalThis.__lane37===1?0:c_I(g[1]);if(y){','''y=c_I(g[1]);
if(globalThis.__lane37===1&&globalThis.__split37){
 var answer37=graphPieces37(d,g,e);
 if(answer37){var V=answer37;break b}
}
if(y){''')
js.chmod(0o644)""")
save('split37',s)
edit=(p/'lean37.py').read_text().replace('8386','8387').replace('if not os.environ[\'SHAPES\'].startswith(\'rename\'):', 'if True:').replace("v=v.split('-')[0].replace('Wasm','');","window.__end37=v.includes('Keep');v=v.split('-')[0].replace('Wasm','').replace('Keep','');")
save('edited37',edit.replace('js.chmod(0o644)',Path('next/editpatch').read_text()+'\njs.chmod(0o644)'))
wire=s.replace('js.chmod(0o644)',Path('next/workerpatch').read_text()+'\njs.chmod(0o644)').replace("if msg.type=='error'", "if msg.type=='error' or msg.text.startswith('ASSEMBLED37')")
wire=wire.replace('const ref=globalThis.__verify37?c0p', 'const ref=globalThis.__verify37?c0p')
wire=wire.replace('let list=0, rebuilt=0;', 'let list=0, rebuilt=0;')
wire=wire.replace('globalThis.__oldPieces37=next;', 'if(ref)b4q(acc,[5,id],b4r(0,[5,whole,p(xZ,ref[1]),targets,id],0,[5,id]));globalThis.__oldPieces37=next;')
save('wire37',wire.replace('8387','8388'))
(p/'wire37.sh').write_text((p/'wire37.sh').read_text().replace('8387','8388'))
fold=(p/'edited37.py').read_text().replace("window.__end37=v.includes('Keep');","window.__fold37=v.includes('Fold');window.__end37=window.__fold37||v.includes('Keep');v=v.replace('Fold','');")
fold=fold.replace('js.chmod(0o644)',Path('next/finishpatch').read_text()+'\njs.chmod(0o644)')
save('fold37',fold)
(p/'fold37.sh').write_text((p/'fold37.sh').read_text().replace('8387','8390'))
(p/'fold37.py').write_text((p/'fold37.py').read_text().replace('8387','8390'))
negative=fold.replace('8387','8391')
a=negative.index("            for key,tail in")
b=negative.index("        elif shape.startswith('rename'):",a)
negative=negative[:a]+"""            for _ in 'b199 + 5':p.keyboard.press('Shift+ArrowLeft')
            p.wait_for_timeout(450)
            p.evaluate("navigator.clipboard.writeText('5')")
            changed=s[:-8]+'5'
            checked('remove',[ 'Control+v' ],changed)
            checked('restore',[undo],s)
            checked('remove',[redo],changed)
"""+negative[b:]
negative=negative.replace('js.chmod(0o644)',"if True:\n"+Path('next/editpatch').read_text().split('    # DefStatics lists')[1].split('\n',1)[1]+'\njs.chmod(0o644)')
save('negative37',negative)
(p/'negative37.sh').write_text((p/'negative37.sh').read_text().replace('8387','8391'))
