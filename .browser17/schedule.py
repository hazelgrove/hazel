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
    shutil.copytree(".inputs/ml/src","src/adapton_ml",dirs_exist_ok=True,ignore=shutil.ignore_patterns("dune"))
    shutil.copy(exp/'src/adapton_ml/dune','src/adapton_ml/dune')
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
    graph=graph[:graph.index('  lp:')]+"""  inputs: array(Adapton.cell((IdTagged.IdTag.t, Pat.t, Exp.t, string))),
  demand: unit => unit,
"""+graph[graph.index('};',graph.index('  lp:')):]
    graph='let standing = ref(false);\n'+graph
    graph=graph[:graph.index('  let lp =')]+"""  let inputs = Array.map(items, ~f=((sym,x)) =>
    Adapton.cell(Adapton.Symbol.tag(sym,"input"),x));
  let indexed = Array.mapi(items, ~f=(i,(sym,_)) => (sym,i));
  let step = (before,sym,i) => check_step(before,sym,Adapton.get(inputs[i]));
  let name = Adapton.Symbol.text("defs");
  let demand = if (standing^) {
    let group = Adapton.Standing.group();
    let observer = Adapton.Standing.loop(group, ~name, ~k, indexed, ~init=empty, step);
    () => Adapton.Standing.value(observer);
  } else {
    let lp = Adapton.Loop.make(~name, ~k, indexed, ~init=empty, step);
    ignore(Adapton.Loop.run(lp));
    () => ignore(Adapton.Loop.run(lp));
  };
  {empty, depth, ids, inputs, demand};
};

"""+graph[graph.index('/* After an edit is repaired'):]
    graph=graph[:graph.index('  Adapton.Loop.replace')]+"""  Adapton.put(r.inputs[j],(let_e.annotation,p,def,r.ids[j]));
  r.demand();
};
"""
    s+=graph
    methods='["ordinary-K0B1","standing-K0B1","ordinary-direct","standing-direct"]'
    setup='''Adapton.reset();
    Adapton.set_mode(Timing);
    standing := String.is_prefix(label, ~prefix="standing");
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
