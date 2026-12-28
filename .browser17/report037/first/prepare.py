from pathlib import Path
import base64
p=Path('cross')
s=(p/'matched.py').read_text()
s=s.replace('        s=load_case(p,name)',"""        if not trial:
            p.evaluate('''()=>{const now=performance.now.bind(performance);
            window.__clocks37=0; performance.now=()=>{window.__clocks37++;return now()}}''')
        s=load_case(p,name)""").replace('t337=performance.now(),','countBefore37=globalThis.__clocks37,t337=performance.now(),').replace('t437=performance.now();','''t437=performance.now();
if(globalThis.__lane37===1&&globalThis.__verify37)globalThis.__gap37.push(["clocks",0,globalThis.__clocks37-countBefore37-2,0]);''')
def save(name,s):
 (p/(name+'.py')).write_text(s)
 (p/(name+'.sh')).write_text((p/'matched.sh').read_text().replace('matched.py',name+'.py'))
save('clocked',s)
s=s[:s.index('patch("aU0[1]=0;')] +s[s.index('# d=1 hidden'):]
s=s[:s.index('# Subdivide the graph')] +s[s.index("src=src.replace('globalThis.__face37=null;var startCell37"):]
s=s.replace('window.__profile=true;', 'window.__profile=false;').replace("v=v.split('-')[0];","window.__fast37=v.includes('Wasm');v=v.split('-')[0].replace('Wasm','');")
s=s.replace('js.chmod(0o644)',"""patch('bQ0(a){Ra[1]=0;a$b(a);','''bQ0(a){
if(!globalThis.__fast37)return reference37(a);
Ra[1]=0;a$b(a);
var n=Ra[1],s=aiS[1];
if(n>65528)return reference37(a);
if(!globalThis.__hash37){
 var bytes=Uint8Array.from(atob("BINARY37"),ch=>ch.charCodeAt(0));
 var w=new WebAssembly.Instance(new WebAssembly.Module(bytes)).exports;
 globalThis.__hash37={w:w,buf:new Uint8Array(w.memory.buffer),view:new DataView(w.memory.buffer),verified:0};
}
var state=globalThis.__hash37;
for(var i=0;i<n;i++)state.buf[i]=lQ(s,i);
var h=state.w.name(n),level=0;
for(var j=0;j<4;j++){
 var x=state.view.getUint16(j*2,true);
 level|=(x?31-Math.clz32(x&-x):16)<<(j*6);
}
if(globalThis.__verify37){
 var orig=reference37(a);
 if(orig[1]!==h||orig[2]!==level)throw Error("hash or level mismatch");
 state.verified++;
}
return [0,h,level,a]
}function reference37(a){Ra[1]=0;a$b(a);''')
patch('gap:globalThis.__gap37,detail:', 'verified:globalThis.__hash37?.verified||0,gap:globalThis.__gap37,detail:')
js.chmod(0o644)""".replace('BINARY37',base64.b64encode(Path('first/hash.wasm').read_bytes()).decode()))
save('lean37',s)
