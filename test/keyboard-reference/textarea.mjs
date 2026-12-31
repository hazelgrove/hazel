// node textarea.mjs /path/to/chrome [cases.json] > results.json
// No server or packages. cases is an array of [start, ...keys]. ¦ focus, § anchor.
import {spawn} from 'node:child_process'
import {readFileSync, mkdtempSync} from 'node:fs'
import {tmpdir} from 'node:os'
const mac = process.platform === 'darwin'
const chrome = spawn(process.argv[2], ['--headless','--disable-gpu','--disable-background-networking','--no-first-run','--no-default-browser-check','--remote-debugging-pipe','--user-data-dir='+mkdtempSync(tmpdir()+'/field-'),...(process.env.CHROME_FLAGS||'').split(' ').filter(Boolean),'about:blank'], {stdio:['ignore','ignore','inherit','pipe','pipe']})
let n = 0, s = '', sessionId
const pending = new Map()
chrome.stdio[4].setEncoding('utf8').on('data', b => {
  s += b
  let i
  while ((i=s.indexOf('\0')) !== -1) {
    const {id,result,error} = JSON.parse(s.slice(0,i))
    s = s.slice(i+1)
    if (pending.has(id)) {
      const [done,fail] = pending.get(id)
      pending.delete(id)
      if(error) fail(new Error(JSON.stringify(error))); else done(result)
    }
  }
})
chrome.on('exit', (code,signal) => {for(const [, [,fail]] of pending) fail(new Error('Chrome exited '+code+' '+signal))})
function cdp(method,params={}) {
  return new Promise((resolve,reject)=>{
    pending.set(++n,[resolve,reject])
    chrome.stdio[3].write(JSON.stringify({method,params,id:n,sessionId})+'\0')
  })
}
async function ev(expression) {
  const {result,exceptionDetails} = await cdp('Runtime.evaluate',{expression,returnByValue:true})
  if (exceptionDetails) throw Error(JSON.stringify(exceptionDetails))
  return result.value
}
const mapping = {
  ArrowLeft:'MoveLeft', ArrowRight:'MoveRight', ArrowUp:'MoveUp', ArrowDown:'MoveDown',
  'Alt+ArrowLeft':'MoveWordLeft','Alt+ArrowRight':'MoveWordRight',
  'Alt+ArrowUp':['MoveBackward','MoveToBeginningOfParagraph'],'Alt+ArrowDown':['MoveForward','MoveToEndOfParagraph'],
  'Alt+Shift+ArrowUp':'MoveParagraphBackwardAndModifySelection','Alt+Shift+ArrowDown':'MoveParagraphForwardAndModifySelection',
  'Meta+ArrowLeft':'MoveToLeftEndOfLine','Meta+ArrowRight':'MoveToRightEndOfLine','Meta+ArrowUp':'MoveToBeginningOfDocument','Meta+ArrowDown':'MoveToEndOfDocument',
  Home:'ScrollToBeginningOfDocument', End:'ScrollToEndOfDocument',
  'Shift+Home':'MoveToBeginningOfDocumentAndModifySelection', 'Shift+End':'MoveToEndOfDocumentAndModifySelection',
  Backspace:'DeleteBackward',Delete:'DeleteForward','Alt+Backspace':'DeleteWordBackward','Alt+Delete':'DeleteWordForward','Meta+Backspace':'DeleteToBeginningOfLine',
  'Ctrl+a':'MoveToBeginningOfParagraph','Ctrl+e':'MoveToEndOfParagraph','Ctrl+b':'MoveBackward','Ctrl+f':'MoveForward','Ctrl+h':'DeleteBackward','Ctrl+d':'DeleteForward','Ctrl+k':'DeleteToEndOfParagraph','Ctrl+p':'MoveUp','Ctrl+n':'MoveDown','Ctrl+t':'Transpose','Ctrl+y':'Yank','Ctrl+v':'PageDown','Ctrl+ArrowLeft':'MoveToLeftEndOfLine','Ctrl+ArrowRight':'MoveToRightEndOfLine','Ctrl+Alt+b':'MoveWordBackward','Ctrl+Alt+f':'MoveWordForward','Ctrl+Backspace':'DeleteBackwardByDecomposingPreviousCharacter',
  'Meta+a':'SelectAll','Meta+z':'Undo','Meta+Shift+z':'Redo'
}
const named = {Backspace:8,Delete:46,Home:36,End:35,ArrowLeft:37,ArrowRight:39,ArrowUp:38,ArrowDown:40,PageUp:33,PageDown:34,Escape:27}
const keymods = {Alt:1,Ctrl:2,Meta:4,Shift:8}
function parts(k) {
  const keys = k.split('+'), name = keys.pop(), shift=keys.includes('Shift')
  const key = shift && name.length===1?name.toUpperCase():name
  const code = name.length===1?'Key'+name.toUpperCase():name
  const modifiers = keys.reduce((m,v)=>m|keymods[v],0)
  const windowsVirtualKeyCode = named[name]||name.toUpperCase().charCodeAt(0)
  let cmd = mapping[k], base=mapping[k.replace('Shift+','')]
  if (!cmd && shift && typeof base==='string') cmd = base + (base.startsWith('Move')?'AndModifySelection':'')
  const commands = mac && cmd && !process.env.RAW ? [].concat(cmd) : []
  return {key,code,modifiers,windowsVirtualKeyCode,commands}
}
async function press(k) {
  if(k.startsWith('Type:')||k.startsWith('Paste:')) {await cdp('Input.insertText',{text:k.slice(k.indexOf(':')+1)}); return 'Input.insertText'}
  const {commands,...key}=parts(k)
  await cdp('Input.dispatchKeyEvent',{...key,commands,type:'rawKeyDown'})
  await cdp('Input.dispatchKeyEvent',{...key,type:'keyUp'})
  return commands.join(',')||'raw'
}
function samples() {
  const pc = mac?'Meta+':'Ctrl+', word = mac?'Alt+':'Ctrl+'
  const arrows = ['ArrowLeft','ArrowRight','ArrowUp','ArrowDown','Home','End']
  const keys = ['','Shift+',word,word+'Shift+',...(mac?['Meta+','Meta+Shift+']:[])].flatMap(mod => arrows.map(k=>mod+k))
  keys.push('Backspace','Delete','Shift+Backspace','Shift+Delete',word+'Backspace',word+'Delete',pc+'a','Type:q','Paste:xyz', 'PageUp','PageDown','Shift+PageUp','Shift+PageDown','Escape')
  if(mac) keys.push('Meta+Backspace','Meta+Delete','Ctrl+Backspace','Ctrl+ArrowLeft','Ctrl+ArrowRight','Ctrl+Alt+b','Ctrl+Alt+f',...Array.from('aebfhdknptv',k=>'Ctrl+'+k),...Array.from('aebfnpv',k=>'Ctrl+Shift+'+k))
  else keys.push('Ctrl+Shift+Backspace','Ctrl+Shift+Delete','Alt+ArrowLeft','Alt+ArrowRight')
  const starts = ['ab\ncde¦fgh\nij','ab\nc§de¦fgh\nij','ab\nc¦de§fgh\nij','abc¦\ndef','abc\n¦def','abc¦','¦abc','a¦bc','ab¦   cd','ab   ¦cd','ab ¦  cd','x+a¦bc','x¦+abc','x+¦abc','abc¦&&xyz','abc&¦&xyz','abc&&¦xyz','ab¦.cd','12.¦56','1¦234','foo¦_bar', '"hi te¦st!"', '#one tw¦o#','abc\nx¦\ndef','a¦bc\nx\ndef','abcdef\nx\nghij¦kl','ab§c\nde¦f','ab¦c\nde§f','ab¦  \nxy','ab¦ + cd','ab   ¦+ cd','ab +¦ cd','ab + ¦cd','ab¦\n\ncd','ab\n¦\ncd','ab\n\n¦cd']
  const cases=starts.flatMap(s=>keys.map(k=>[s,k]))
  for(const a of ['ArrowUp','ArrowDown','Shift+ArrowUp','Shift+ArrowDown']) {
    cases.push(['abcd¦ef\nx\nghijkl',a,a],['abcdef\nx\nghij¦kl',a,a])
  }
  for(const sequence of [['Type:q','Type:r'],['Backspace','Backspace'],['Type:q','ArrowLeft','Type:r'],['Type:q','Backspace'],['Type:q','Type:r','Type: ','Type:s']]) {
    cases.push(['abcd¦',...sequence,pc+'z'],['abcd¦',...sequence,pc+'z',pc+'Shift+z'])
  }
  if(mac) cases.push(['ab¦cd','Ctrl+k','Ctrl+y'])
  return cases
}
try {
  const version = await cdp('Browser.getVersion')
  const {targetId} = await cdp('Target.createTarget',{url:'about:blank'})
  sessionId = (await cdp('Target.attachToTarget',{targetId,flatten:true})).sessionId
  await ev('document.body.innerHTML="<textarea wrap=off style=\\"font:16px monospace;width:650px;height:180px\\"></textarea>"; window.t=document.querySelector("textarea");t.focus()')
  const rows = []
  const cases = process.argv[3]?JSON.parse(readFileSync(process.argv[3],'utf8')):samples()
  for (const [input,...keys] of cases) {
    const state=await ev('(()=>{let s='+JSON.stringify(input)+', p=s.indexOf("¦"),a=s.indexOf("§");t.value=s.replace(/[¦§]/g,"");if(a===-1)a=p;else if(a<p)p--;else a--;t.setSelectionRange(Math.min(a,p),Math.max(a,p),a>p?"backward":"forward");return t.value})()')
    const method=[]
    // The kill buffer outlives a textarea reset. Require a cut in this case.
    let cut = false
    for(const k of keys) {
      if(mac && k==='Ctrl+y' && !cut) throw Error('Yank needs a cut in the same case')
      const length = mac && k==='Ctrl+k' ? await ev('t.value.length') : 0
      method.push(await press(k))
      if(length && await ev('t.value.length') < length) cut = true
    }
    const [v,i,j,dir] = await ev('[t.value,t.selectionStart,t.selectionEnd,t.selectionDirection]')
    const output=v.slice(0,i)+(i===j?'¦':(dir==='backward'?'¦':'§')+v.slice(i,j)+(dir==='backward'?'§':'¦'))+v.slice(j)
    rows.push({input,keys,output,method})
  }
  console.log(JSON.stringify({platform:process.platform,version,rows},null,2))
} finally {sessionId=undefined;await cdp('Browser.close').catch(()=>{});chrome.kill()}
