"""Build both clients with the published OCaml generator and schedule in one JS binary."""
from pathlib import Path
p=Path("test/dune")
p.write_text(p.read_text().replace("(libraries core web","(libraries adapton core web"))
s=Path(".inputs/polished/tools/report030/polished/scope.ml").read_text()
s=s[:s.index("(* Adapter for Report 026.")]
s='open Stdlib\n'+s+"""
let omit i = if i mod 2=0 then -1 else edits.((i-1)/2)
let clock () : float = Js_of_ocaml.Js.Unsafe.fun_call (Js_of_ocaml.Js.Unsafe.js_expr "(()=>performance.now())") [||]
let report i ms count =
 Printf.printf "ROW %d %d %d %s %d %d %.6f %d %d\\n%!" n width seed client i (omit i) ms count m
let run () =
 set_mode Timing;
 let t = clock() in
 let edit,ask,inspect=match client with
 | "fresh"->fresh()
 | "general"->incremental (Hash_trie.empty ~name:(name "context" (-1)) ~depth:1) (step lookup general)
 | "bespoke"->incremental (Array.map(fun key->cell(Symbol.call(name "export" (-1))key)0)keys) (step read direct)
 | _->assert false in
 for i=0 to 128 do
   let start=if i=0 then t else clock() in
   let line=edits.(max 0 (i-1)/2) in
   if i>0 then edit owner.(line) (omit i);
   ask();
   let ms=clock()-.start in
   verify (omit i) (inspect());
   report i ms 0
 done
"""
Path('test/Scope37.ml').write_text(s)
Path('test/haz3ltest.re').write_text(Path('.browser17/defscope.re').read_text())
