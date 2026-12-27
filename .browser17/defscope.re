open Haz3lcore;
open Language;
open Poly;
module S = Scope37;
let run = () => {
  let n = S.n;
  let names = Array.init(S.width, ~f=i => "x" ++ Int.to_string(i));
  let zero = () => Exp.fresh(Atom(Int(Bigint.of_int(0))));
  let terminal = zero();
  /* Preserve each slot ID, every leaf and the suffix after an omission. */
  let binders = Array.map(S.program, ~f=((k,_)) => Pat.fresh(Var(names[k])));
  let leaves = Array.map(S.program, ~f=((k,op)) =>
    switch (op) {
    | 0 => Exp.fresh(Var(names[k]))
    | 1 => zero()
    | _ => Exp.fresh(Atom(Bool(true)))
    });
  let make = (i,tail):Exp.term =>
    snd(S.program[i]) == 0 ? Seq(leaves[i],tail) : Let(binders[i],leaves[i],tail);
  let orig = Array.create(~len=(n+1),terminal);
  for (i in (n - 1) downto 0) {orig[i] = Exp.fresh(make(i,orig[i+1]));};
  let edit = omit => {
    if (omit < 0) {orig[0]} else {
      let tail = ref(orig[omit+1]);
      for (i in (omit - 1) downto 0) {
        let old = orig[i];
        tail := {...old,term:make(i,tail^)};
      };
      tail^;
    };
  };
  let verify = (omit, ds:DefStatics.t) => {
    let last = Array.create(~len=S.width,-1);
    Array.iteri(S.program, ~f=(i,(key,op)) =>
      if (i != omit) {
        if (op != 0) {last[key] = i;} else {
          let expected = last[key];
          let id = Exp.rep_id(leaves[i]);
          switch (Id.Map.find_opt(id,ds.merged)) {
          | Some(Info.InfoExp(info)) =>
            let v = Option.value_exn(Ctx.lookup_var(info.ctx,names[key]));
            let typ = switch (Typ.term_of(info.ty)) {
            | Atom(Int) => 1
            | Atom(Bool) => 2
            | _ => 0
            };
            if (!Id.equal(v.id,Pat.rep_id(binders[expected])) || typ != snd(S.program[expected])) {
              failwith(Printf.sprintf("binder/type mismatch at %d expected %d, type %d, omitted %d",i,expected,typ,omit));
            };
          | _ => failwith("missing variable use")
          };
        };
      });
  };
  let prev = ref(None);
  for (i in 0 to 128) {
    let omit = S.omit(i);
    let term = edit(omit);
    let t = S.clock();
    let ds = DefStatics.calc(~settings=CoreSettings.on,~prev=?(prev^),term);
    let elapsed = S.clock() -. t;
    verify(omit,ds);
    S.report(i,elapsed,DefStatics.last_analyzed^);
    prev := Some(ds);
  };
};
if (String.equal(S.client,"defstatics")) {run();} else {S.run();};
