# Run after equal.py; the original graph, history and debounce controls stay in place.
from misses import change, path
from pathlib import Path
s=Path(path).read_text()
i=s.index('and uexp_to_info_map =')
j=s.index('  let ids = IdTagged.ids(uexp);',i)
header=s[i:j]
original=s[s.index('    | Let(p, def, body) =>',j):s.index('    | Theorem({term: Var(_), _} as p, e1, e2) =>',j)]
controls="""
let mode37 = ref(0);
let schedules37 = ref([]);
let now37 = (): float => Js_of_ocaml.Js.Unsafe.fun_call(
  Js_of_ocaml.Js.Unsafe.js_expr("(()=>performance.now())"), [||]);
let record37 = (k:int, start:float) => {
  let _ = Js_of_ocaml.Js.Unsafe.fun_call(
    Js_of_ocaml.Js.Unsafe.js_expr("globalThis.__part37"),
    [|Js_of_ocaml.Js.Unsafe.inject(k), Js_of_ocaml.Js.Unsafe.inject(start)|]);
  ();
};
/* A maximal value-let spine. Never carry a body in an input cell. */
let rec collect37 = (e:Exp.t, acc) =>
  switch (Exp.unwrap(e)) {
  | (Let(p,d,tail),_) => collect37(tail, [(Exp.rep_id(e),p,d), ...acc])
  | _ => Array.of_list(List.rev(acc))
  };
"""
# Cache a closed demand function per (lane, first ID, size). Every changing
# semantic input comes from an editor cell, except the initial map, which is an assembly input.
prefix="""
and prefix37 = (ctx, ancestors, probe_ids, is_in_filter, e, m) => {
  let items = collect37(e, []);
  let n = Array.length(items);
  let key = "spine-" ++ Int.to_string(memo_lane^) ++ "-" ++ Id.to_string(Exp.rep_id(e)) ++ "-" ++ Int.to_string(n);
  let seed = (ctx, ancestors, probe_ids, is_in_filter);
  requests37 := requests37^ + n;
  let lane = memo_lane^;
  with_lane37(0, () => {
    switch (List.find(schedules37^, ~f=((k,_)) => String.equal(k,key))) {
    | Some((_, demand)) => demand(seed,items,m)
    | None =>
      let name = Adapton.Symbol.text(key);
      let root = Adapton.cell(Adapton.Symbol.tag(name,"seed"),seed);
      let cells = Array.mapi(items,~f=(i,x) =>
        Adapton.cell(Adapton.Symbol.tag(name,"in-" ++ Int.to_string(i)),x));
      let indexes = Array.mapi(items,~f=(i,_) =>
        (Adapton.Symbol.tag(name,"step-" ++ Int.to_string(i)),i));
      /* Local maps are outputs. Only lexical inputs travel between steps.
         This experimental path assumes disjoint IDs within one source spine. */
      let slots = Array.create(~len=n,None);
      let dirty = ref([]);
      let cache = ref(None);
      let step = (before,_,i) => {
        let (ctx,anc,probes,filter) =
          i == 0 ? Adapton.get(root) : Adapton.get(before);
        let (id,p,d) = Adapton.get(cells[i]);
        let ancestors = [id,...anc];
        let (binder,def) = FunctionSugar.binding(p,d);
        let (b: let_binding, local) = memo_binding37((lane,false,id,ctx,ancestors,probes,filter,binder,def,Map.empty));
        dirty := [(i,slots[i]),...dirty^];
        slots[i] = Some((b,local));
        (b.ctx_scope,ancestors,probes,filter);
      };
      let finish = base => {
        let start = now37();
        let current = i => Option.value_exn(slots[i]);
        let patch = mode37^ == 2 || mode37^ == 4;
        let insert = (map,part) =>
          Id.Map.fold((id,v,acc) => Id.Map.add(id,v,acc),part,map);
        let rebuild = () =>
          Array.fold(slots,~init=Map.empty,~f=(acc,x) =>
            insert(acc,snd(Option.value_exn(x))));
        let updated = switch (cache^) {
        | Some(prev) when patch =>
          let stripped = List.fold(dirty^,~init=prev,~f=(acc,(_,old)) =>
            switch (old) {
            | None => acc
            | Some((_,part)) =>
              Id.Map.fold((id,_,a) => Id.Map.remove(id,a),part,acc)
            });
          List.fold(dirty^,~init=stripped,~f=(acc,(i,_)) =>
            insert(acc,snd(current(i))))
        | _ => rebuild()
        };
        let audit: bool = Js_of_ocaml.Js.Unsafe.js_expr("globalThis.__audit37 ? 1 : 0");
        if (audit && !Id.Map.equal((a,b) => phys_equal(a,b),updated,rebuild())) {
          failwith("patched prefix differs from full local-map union");
        };
        let full = Id.Map.fold((id,v,acc) =>
          Id.Map.mem(id,updated) ? acc : Id.Map.add(id,v,acc),base,updated);
        let emit = Js_of_ocaml.Js.Unsafe.inject;
        let _ = Js_of_ocaml.Js.Unsafe.fun_call(
          Js_of_ocaml.Js.Unsafe.js_expr("(globalThis.__assemble37 || function(){})"),
          [|emit(lane),emit(n),emit(List.length(dirty^)),emit(now37() -. start)|]);
        if (patch) {cache := Some(updated);};
        dirty := [];
        Array.to_list(Array.map(slots,~f=x => (fst(Option.value_exn(x)),full)));
      };
      let settle = if (mode37^ == 2 || mode37^ == 5) {
        let obs = Adapton.Standing.loop(Adapton.Standing.group(),~name,~k=0,indexes,~init=seed,step);
        () => Adapton.Standing.value(obs);
      } else {
        let lp = Adapton.Loop.make(~name,~k=0,indexes,~init=seed,step);
        ignore(Adapton.Loop.run(lp));
        () => ignore(Adapton.Loop.run(lp));
      };
      let demand = (next,edits,base) => {
        Adapton.put(root,next);
        Array.iteri(edits,~f=(i,x) => Adapton.put(cells[i],x));
        settle();
        finish(base);
      };
      schedules37 := [(key,demand),...schedules37^];
      finish(m);
    };
  });
}
"""
# Consume only via the immediate body. Other recursive calls start empty.
wrapper=header+"""  walk37(~ctx, ~ana, ~is_in_filter, ~ancestors, ~probe_ids, ~segment, [], uexp, m);
}
"""+prefix+header.replace('and uexp_to_info_map =','and walk37 =').replace('      uexp: Exp.t,','      prepared37,\n      uexp: Exp.t,')+"""
  let ancestors37 = ancestors;
  let profiling = mode37^ == 3 && memo_lane^ != 0;

"""
branch="""    | Let(p, def, body) =>
      let ((b,m), rest) =
        if (memo_lane^ != 0 && memo_lane^ != 2 && (mode37^ == 1 || mode37^ == 2 || mode37^ == 4 || mode37^ == 5)) {
          let batch = switch (prepared37) {
          | [] => prefix37(ctx,ancestors37,probe_ids,is_in_filter,uexp,m)
          | _ => prepared37
          };
          switch (batch) {
          | [x,...xs] => (x,xs)
          | [] => failwith("empty prepared prefix")
          };
        } else {
"""+original[original.index("      let (binder, def)"):original.index("      let (body, body_elab")].replace("let (b, m) =","let result =")+"""
          (result,[]);
        };
      let (body, body_elab, m) = walk37(~ctx=b.ctx_scope, ~ana, ~is_in_filter,
        ~ancestors=ancestors_inclusive, ~probe_ids, rest, body, m);
      let t = profiling ? now37() : 0.;
"""+original[original.index('      let (f, m) = let_finish'):].replace('      add(', '      let completed = add(')+"""      if (profiling) { record37(2,t); };
      completed;
"""
change(path,[(header,wrapper),(original,branch),
("let ready37 =", controls+"let ready37 ="),
("  let old = memo_lane^;", """  if (lane != 0) {
    mode37 := Js_of_ocaml.Js.Unsafe.js_expr("globalThis.__mode37 | 0");
  };
  let old = memo_lane^;""")])
