"""Profile the actual tutorial wrapper and expose its nested dependencies."""
from equal import change,path
from pathlib import Path
src=Path(path).read_text()
controls="""
let nested37 = ref(false);
let prune37 = ref(false);
let profile37 = ref(false);
let wrapper37 = ref(None);
let set_wrapper37 = (w:option(Exp.t)) => {
  wrapper37 := Option.map(w,~f=Exp.rep_id);
  nested37 := Js_of_ocaml.Js.Unsafe.js_expr("globalThis.__nested ? 1 : 0");
  prune37 := Js_of_ocaml.Js.Unsafe.js_expr("globalThis.__prune ? 1 : 0");
  profile37 := Js_of_ocaml.Js.Unsafe.js_expr("globalThis.__profile ? 1 : 0");
};
let clock37 = ():float => Js_of_ocaml.Js.Unsafe.fun_call(
  Js_of_ocaml.Js.Unsafe.js_expr("(()=>performance.now())"),[||]);
let log37 = (lane:int, wrapper:bool, name:string, id, start:float, probe:float, skipped:bool) => {
  let stop = clock37();
  let inject = Js_of_ocaml.Js.Unsafe.inject;
  let _ = Js_of_ocaml.Js.Unsafe.fun_call(
    Js_of_ocaml.Js.Unsafe.js_expr("globalThis.__miss37"),
    [|inject(lane),inject(wrapper),inject(Js_of_ocaml.Js.string(name)),
      inject(Js_of_ocaml.Js.string(Id.to_string(id))),inject(stop -. start),inject(probe),inject(skipped)|]);
  ();
};
"""
i=src.index("and memo_binding37 =")
j=src.index("and memo_alias37 =",i)
old=src[i:j]
new=old.replace("((ctx, ancestors_inclusive,", "((lane, wrapper, id, ctx, ancestors_inclusive,").replace("  incr(runs37);","""  incr(runs37);
  let t = profile37^ ? clock37() : 0.;
  let probe37 = ref(0.);
  let skipped37 = ref(false);
  let inside37 = (phase, f) =>
    wrapper && nested37^ ? with_lane37(phase,f) : f();
""")
a=new.index("    let (def_rec_probe,")
b=new.index("    let (def, def_elab, def_ty, m)",a)
new=new[:a]+"""    let skip = wrapper && prune37^ && Option.is_none(Exp.get_num_of_functions(def));
    skipped37 := skip;
    let is_rec =
      if (skip) { false; } else {
        let t0 = profile37^ ? clock37() : 0.;
        let (def_rec_probe, _, _) = inside37(3, () => go(~ctx=p_syn.ctx, ~ana=def_ana, def, m));
        if (profile37^) {probe37 := clock37() -. t0;};
        let rec_check_ty = switch (Typ.term_of(Typ.weak_head_normalize(ctx, def_ana))) {
        | Unknown(SynSwitch) => def_rec_probe.ty
        | _ => def_ana
        };
        is_recursive(p,def,rec_check_ty);
      };
"""+new[b:]
new=new.replace("let (def, def_elab, m) = go(~ctx, ~ana=def_ana, def, m);",
                "let (def, def_elab, m) = inside37(4, () => go(~ctx, ~ana=def_ana, def, m));")
new=new.replace("  let_binding(~ctx, binder, def, m);","""  let result = let_binding(~ctx, binder, def, m);
  if (profile37^) {
    log37(lane,wrapper,Option.value(Pat.get_var(binder),~default="<pattern>"),id,t,probe37^,skipped37^);
  };
  result;""")
start=src.index('        : reuse37("val"')
stop=src.index('      let (body, body_elab',start)
change(path,[
("let ready37 =",controls+"let ready37 ="),
(old,new),
(src[start:stop],"""        : {
          let id = Exp.rep_id(uexp);
          let wrapper = memo_lane^ == 2 && (switch (wrapper37^) { | Some(w) => Id.equal(w,id) | None => false });
          let arg = (memo_lane^,wrapper,id,ctx,ancestors_inclusive,probe_ids,is_in_filter,binder,def,m);
          if (wrapper && nested37^) {
            /* The outer shell is cheap to rebuild. Avoid retaining an obsolete
               thunk per stitched tree. Its two traversals get distinct names. */
            incr(requests37);
            with_lane37(0, () => memo_binding37(arg));
          } else {
            reuse37("val",id,memo_binding37,arg);
          };
        };
"""),
("and memo_alias37 = ((ctx,", "and memo_alias37 = ((lane, id, ctx,"),
("  incr(runs37);\n  let alias_binding =", "  incr(runs37);\n  let t = profile37^ ? clock37() : 0.;\n  let alias_binding ="),
("  alias_binding(~ctx, bound, name, utyp, m);\n}", """  let result = alias_binding(~ctx, bound, name, utyp, m);
  if (profile37^) {log37(lane,false,"<type>",id,t,0.,false);};
  result;
}"""),
("(ctx, ancestors_inclusive, bound, name, utyp, m));","(memo_lane^,Exp.rep_id(uexp),ctx,ancestors_inclusive,bound,name,utyp,m));")])
if Path(path+"i").exists():
    with open(path+"i","a") as out:out.write("let set_wrapper37: option(Exp.t) => unit;\n")
change("src/web/view/TutorialMode.re",[
("    let worker_request = ref([]);","""    Language.Statics.set_wrapper37(
      enabled && model.editors.wrapper ? Some(stitched_elabs.hidden_tests.term) : None);
    let worker_request = ref([]);""")])
# Stable synthetic names scoped to one tutorial in a fresh browser context.
# Always stitch the current user term, never a cached answer.
tutorial="src/web/exercises/Tutorial.re"
s=Path(tutorial).read_text()
i=s.index("  let wrapped_user_impl =")
j=s.index("  let hidden_tests_term =",i)
change(tutorial,[
("let stitch_term =", """let shell37 = ref(None);
let stitch_term ="""),
(s[i:j],"""  let wrapped_user_impl = {
    let stable:bool = Js_of_ocaml.Js.Unsafe.js_expr("globalThis.__nested ? 1 : 0");
    let fresh = () => {
      let binder = Language.Pat.fresh(Var("answer"));
      let hole = Language.Exp.fresh(EmptyHole);
      let shell = Language.Exp.fresh(Let(binder,user_impl_term,hole));
      if (stable) {shell37 := Some((binder,hole,shell.annotation));};
      shell;
    };
    switch (shell37^) {
    | Some((binder,hole,annotation)) when stable =>
      ({term:Let(binder,user_impl_term,hole),annotation}: Language.Exp.t)
    | _ => fresh()
    };
  };

""")])
