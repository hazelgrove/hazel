open Language;
let fmt = Printf.sprintf;
let () = {
  let st = Stdlib.Random.State.make([|7|]);
  let s = "{type T; type F(a)=[a]; type V=F(T); let x:T; let read:T -> Int}";
  let body = "{type T=Int; type F(a)=[a]; type V=F(T); let x=3; let read(t:T)=t}";
  let measure = src => {
    let t0 = Stdlib.Sys.time();
    let e = Programs.parse(src);
    let t1 = Stdlib.Sys.time();
    let w0 = TypWalk.work^;
    let (info, _) = StandaloneProgram.statics_and_elab(e);
    let t2 = Stdlib.Sys.time();
    ((t1 -. t0) *. 1000., (t2 -. t1) *. 1000., TypWalk.work^ - w0, Id.Map.count(info, ~f=Info.is_error));
  };
  ignore(measure("1"));
  for (_ in 1 to 40) {
    let route = Programs.gen_route(st);
    let one = direct => {
      let b = Programs.computed_box(~direct, ~argument=s, ~body, route);
      let (p, t, w, e) = measure(b.intro ++ fmt("module A:%s=%s in let it=A in it", b.view, b.impl));
      fmt("read %4.0f statics %5.0f ms work %7d err %d", p, t, w, e);
    };
    Stdlib.print_endline(fmt("%s || %s || %s", one(true), one(false), String.concat(~sep=",", Programs.describe(route))));
  };
};
