"""Generate the test from the pinned Report 098 harness in a disposable checkout."""
from pathlib import Path
import sys,shutil
base,kind=Path(sys.argv[1]),sys.argv[2]
exp=base/'exp'
src=(exp/'test/Test_StaticsAdapton.re').read_text().splitlines(True)
def lines(lo,hi):return ''.join(src[lo-1:hi])
s=lines(19,145)+lines(402,435)
if kind in ('dev','old','revised','current'):
    shutil.rmtree('src/adapton_ml',ignore_errors=True)
    shutil.copytree((base/kind if kind in ('old','revised') else exp)/'src/adapton_ml','src/adapton_ml',dirs_exist_ok=True)
    shutil.copy(exp/'test/dune','test/dune')
    graph=lines(171,363)+lines(382,385)
    graph=graph.replace('module H', '''let direct = ref(false);
let bucket = ref(1);
let slot = x => Adapton.Symbol.text("export-" ++ x);
module H''').replace('H.find(trie, Adapton.Symbol.text(x))','direct^ ? Some(Adapton.get(Adapton.cell_at(slot(x)))) : H.find(trie, Adapton.Symbol.text(x))')
    graph=graph.replace('let final = version_name(id);','''if (direct^) {
      List.iter(vars, ~f=((x, entry)) => ignore(Adapton.cell(slot(x), entry)));
      prev;
    } else {
    let final = version_name(id);''').replace('version(prev.depth, id);','version(prev.depth, id);\n  };')
    graph=graph.replace('H.depth_for(Array.length(ls))','direct^ ? 0 : Int.max(0, H.depth_for(Array.length(ls)) + 1 - bucket^)').replace('j == 0 ? r.empty','direct^ || j == 0 ? r.empty')
    if kind=='dev':
        shutil.copy('.experiment17/hash_trie.ml','src/adapton_ml/hash_trie.ml')
        wide=graph[graph.index("module H ="):].replace('module H = Adapton.Hash_trie;', 'module H = Adapton.Hash_trie.Wide;')
        wide=wide.replace('H.node_name','Adapton.Hash_trie.node_name').replace('H.depth_for','Adapton.Hash_trie.depth_for')
        wide=wide.replace('H.empty(~name=', 'H.empty(~layout=layout(Array.length(ls)), ~name=')
        graph=graph.replace('let direct', 'let root_only = ref(false);\nlet direct').replace('H.add(', '(root_only^ ? H.add_root : H.add)(')
        graph+="""
module WideGraph = {
  let mode = ref("W3");
  let layout = n => switch (mode^) {
    | "W1" => Adapton.Hash_trie.Wide.Fixed(1)
    | "W3" => Adapton.Hash_trie.Wide.Fixed(3)
    | "W6" => Adapton.Hash_trie.Wide.Fixed(6)
    | "WP" => Adapton.Hash_trie.Wide.Program(n)
    | _ => Adapton.Hash_trie.Wide.Local(Array.init(n, ~f=i =>
        Adapton.Symbol.text((i mod 2 == 0 ? "a" : "b") ++ Int.to_string(i / 2))))
  };
"""+wide+"\n};\n"
    s+=graph
    methods='["dev", "fresh", "direct", "K0B1", "K2B1", "K4B1", "K0B5", "K2B5", "K4B5"]'
    if kind=='old':
        methods='["old-K0B1","old-K2B1","old-K4B1","old-K0B5","old-K2B5","old-K4B5","old-direct"]'
    if kind in ('revised','current'):
        methods='["'+kind+'-K0B1","'+kind+'-direct"]'
    setup='''Adapton.reset();
    direct := String.is_suffix(label, ~suffix="direct");
    let k = String.is_substring(label, ~substring="K4") ? 4 : String.is_substring(label, ~substring="K2") ? 2 : 0;
    bucket := String.is_suffix(label, ~suffix="B5") ? 5 : 1;
    let graph = ref(None);'''
    step='''if (String.equal(label, "dev")) {
      ignore(Statics.mk(CoreSettings.on, ctx0, term));
    } else if (String.equal(label, "fresh")) {
      ignore(Statics.uexp_to_info_map(~ctx=ctx0, ~ancestors=[], term, Id.Map.empty));
    } else {
      switch (graph^) {
      | None => graph := Some(setup_trie(~k, term))
      | Some(r) => edit_trie(r, index, item)
      };
    };'''
    verify='''switch (graph^) {
    | None => ()
    | Some(r) =>
      let (count, ty, err, extra, stale) = verify(r, term);
      if (count == 0 || ty != 0 || err != 0 || extra != 0 || stale != 0) {
        failwith(Printf.sprintf("mismatch %s %d %d %d %d %d", label, count, ty, err, extra, stale));
      };
    };'''
elif kind=='mod':
    s=lines(19,125)+lines(127,127)+lines(402,435)
    methods='["DefStatics"]'
    setup='let prev = ref(None); let settings = CoreSettings.on;'
    step='''prev := Some(DefStatics.calc(~settings, ~prev=?(prev^), term));
    analyses := DefStatics.last_analyzed^;'''
    verify='''switch (DefStaticsCheck.divergences(~settings, ~cold=false, Option.value_exn(prev^))) {
    | [] => ()
    | [msg, ..._] => failwith(msg)
    };'''
else:
    methods='["fixed","fixed-fresh"]'
    setup=verify=''
    step='if (String.equal(label, "fixed")) { ignore(Statics.mk(CoreSettings.on, ctx0, term)); } else { ignore(Statics.uexp_to_info_map(~ctx=ctx0, ~ancestors=[], term, Id.Map.empty)); };'
if kind=='dev':
    methods=methods[:-1]+',"Root","W1","W3","W6","WP","WL"]'
    setup+="""
    root_only := String.equal(label, "Root");
    WideGraph.mode := label;
    let wide_graph = ref(None);
    let wide_mode = String.is_prefix(label, ~prefix="W");"""
    step="""if (wide_mode) {
      switch (wide_graph^) {
      | None => wide_graph := Some(WideGraph.setup_trie(~k, term))
      | Some(r) => WideGraph.edit_trie(r, index, item)
      };
    } else {""" + step + "};"
    verify="if (wide_mode) {"+verify.replace("graph^","wide_graph^").replace("= verify(", "= WideGraph.verify(")+"} else {"+verify+"};"
s+=Path('.experiment17/run.re.in').read_text().replace('METHODS',methods).replace('SETUP',setup).replace('STEP',step).replace('VERIFY',verify)
if kind in ('revised','current'):
    s=s.replace('[0,1,2,3]', '[0,1,2,3,4,5]').replace('[50, 200, 500]', '[200]')
Path('test/Test_StaticsAdapton.re').write_text(s)
p=Path('test/haz3ltest.re')
p.write_text(p.read_text().replace('Test_LazyHydration.tests,','Test_StaticsAdapton.tests,\n      Test_LazyHydration.tests,'))
# Use the FastParse path from 098 for each pair. This runs outside all timed spans.
if kind not in ('revised','current'):
    p=Path('test/Test_StaticsAdapton.re')
    p.write_text(p.read_text().replace('Test_Editing.parse_text(text)', 'Zipper.insert_segment(Zipper.init(), Option.value_exn(FastParse.of_text(~root=Exp, text)), ~root=Exp)'))
