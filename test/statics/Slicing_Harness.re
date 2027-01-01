/* Slicing property harness on Statics: loaded programs, their probes and the property runner. */
open Language;
open Test_Slicing_Prelude;
open Poly;
module C = Slicing_Corpus;

type prog = {
  e: Exp.t,
  sm: SliceMap.t,
  root: Id.t,
  full: Typ.t,
  case_free: bool,
  unit_test: bool,
  truth: option(C.t),
};

let source_order = (e: Exp.t): Stdlib.Hashtbl.t(string, int) => {
  let seen = Stdlib.Hashtbl.create(64);
  let rec walk = (s: Sexplib.Sexp.t) =>
    switch (s) {
    | Atom(a) when Stdlib.Hashtbl.mem(seen, a) => ()
    | Atom(a) => Stdlib.Hashtbl.replace(seen, a, Stdlib.Hashtbl.length(seen))
    | List(xs) => List.iter(xs, ~f=walk)
    };
  walk(Exp.sexp_of_t(e));
  seen;
};

let in_source_order = (p: prog, xs: list('a), ~id: 'a => Id.t): list('a) => {
  let order = source_order(p.e);
  List.filter_map(xs, ~f=x =>
    Stdlib.Hashtbl.find_opt(order, Id.to_string(id(x)))
    |> Option.map(~f=n => (n, x))
  )
  |> List.stable_sort(~compare=((a, _), (b, _)) => Int.compare(a, b))
  |> List.map(~f=snd);
};

let reps = (p: prog) =>
  in_source_order(p, InfoQuery.rep_infos(p.sm.map), ~id=fst);

let is_join = (info: Info.t) =>
  switch (info) {
  | InfoExp({ user_term: { term: Match(_) | If(_), _ }, _ }) => true
  | _ => false
  };

let syn = (sm: SliceMap.t, id: Id.t): option(Typ.t) =>
  SliceMap.view(sm, (id, Syn));

let rec unparen_pat = (p: Pat.t): Pat.t =>
  switch (Pat.term_of(p)) {
  | Parens(q) => unparen_pat(q)
  | _ => p
  };

let joined = (sm, id, es, ~f) => {
  let arms = List.filter_map(es, ~f=e => syn(sm, Exp.rep_id(e)));
  switch (syn(sm, id)) {
  | Some(whole) when List.length(arms) == List.length(es) =>
    Some((whole, List.map(arms, ~f)))
  | _ => None
  };
};

let lone_label = (sm: SliceMap.t, id: Id.t, ana: Typ.t, ctx: Ctx.t) => {
  let label = ty =>
    switch (Typ.term_of(Typ.weak_head_normalize(ctx, ty))) {
    | Prod([entry]) => TypGap.entry_name(entry)
    | _ => None
    };
  switch (label(ana), Option.bind(syn(sm, id), ~f=label)) {
  | (Some(a), Some(b)) when String.equal(a, b) => Some(None)
  | _ => None
  };
};

let labelled = (entry: TupleEntry.t('e)): bool =>
  switch (entry) {
  | Labeled(_) => true
  | Unlabeled(_) => false
  };

let expects_labels = (ctx: Ctx.t, ana: Typ.t): bool =>
  switch (Typ.term_of(TypGap.unparen(Typ.weak_head_normalize(ctx, ana)))) {
  | Prod(ts) => List.exists(ts, ~f=labelled)
  | _ => false
  };

let cases = (sm: SliceMap.t): list((Id.t, option((Typ.t, list(Typ.t))))) =>
  InfoQuery.rep_infos(sm.map)
  |> List.filter_map(~f=((id, info: Info.t)) =>
       Option.map(~f=c => (id, c)) @@
       (
         switch (info) {
         | InfoExp({ user_term: { term: Match(_, rules), _ }, _ }) =>
           let arms =
             List.filter_map(rules, ~f=((_, b)) => syn(sm, Exp.rep_id(b)));
           switch (syn(sm, id)) {
           | Some(whole) when List.length(arms) == List.length(rules) =>
             Some(Some((whole, arms)))
           | _ => None
           };
         | InfoExp({ user_term: { term: If(_, a, b), _ }, _ }) =>
           joined(sm, id, [a, b], ~f=Fn.id) |> Option.map(~f=Option.some)
         | InfoExp({
             user_term: { term: ListLit(([_, _, ..._] as es, _)), _ },
             _,
           }) =>
           joined(sm, id, es, ~f=Fn.id) |> Option.map(~f=Option.some)
         | InfoExp({ user_term: { term: Cons(h, t, _), _ }, ctx, _ }) =>
           Option.both(syn(sm, Exp.rep_id(h)), syn(sm, Exp.rep_id(t)))
           |> Option.both(syn(sm, id))
           |> Option.map(~f=((whole, (h, t))) =>
                Some((whole, [h, MatchedTyp.list_tolerant(ctx, t)]))
              )
         | InfoExp({ user_term: { term: ListConcat(a, b, _), _ }, ctx, _ }) =>
           joined(sm, id, [a, b], ~f=MatchedTyp.list_tolerant(ctx))
           |> Option.map(~f=Option.some)
         | InfoExp({ user_term: { term: Tuple(es), _ }, ana, ctx, _ })
             when List.exists(es, ~f=labelled) =>
           switch (Typ.term_of(Typ.weak_head_normalize(ctx, ana))) {
           | Prod(ts) when List.exists(ts, ~f=labelled) => Some(None)
           | _ =>
             syn(sm, id)
             |> Option.map(~f=whole => Some((whole, [ana, whole])))
           }
         | InfoExp({ user_term: { term: Module(_), _ }, ana, ctx, _ }) =>
           switch (Typ.term_of(Typ.weak_head_normalize(ctx, ana))) {
           | Prod(ts) when List.exists(ts, ~f=labelled) => Some(None)
           | ProdExtension(_) => Some(None)
           | _ => None
           }
         | InfoExp({ user_term: { term: Fun(p, _, _, _), _ }, ana, ctx, _ }) =>
           switch (
             Pat.term_of(unparen_pat(p)),
             syn(sm, id) |> Option.map(~f=MatchedTyp.arrow_tolerant(ctx)),
           ) {
           | (Asc(_, t), Some((whole, _))) =>
             let (d, _) = MatchedTyp.arrow_tolerant(ctx, ana);
             Some(Some((whole, [t, d])));
           | _ => lone_label(sm, id, ana, ctx)
           }
         | InfoExp({ user_term: { term: FixF(p, _, _), _ }, ana, ctx, _ }) =>
           switch (Pat.term_of(unparen_pat(p)), syn(sm, id)) {
           | (Asc(_, t), Some(whole)) => Some(Some((whole, [t, ana])))
           | _ => lone_label(sm, id, ana, ctx)
           }
         | InfoExp({ ana, ctx, _ }) => lone_label(sm, id, ana, ctx)
         | InfoPat({ user_term: { term: Tuple(ps), _ }, ana, ctx, _ })
             when List.exists(ps, ~f=labelled) && expects_labels(ctx, ana) =>
           Some(None)
         | _ => None
         }
       )
     );

let named_labels = (entries: list(TupleEntry.t('e))): list((string, Id.t)) =>
  List.filter_map(entries, ~f=(entry: TupleEntry.t('e)) =>
    switch (entry) {
    | Labeled(_, label, _) =>
      Label.name(label) |> Option.map(~f=l => (l, Label.rep_id(label)))
    | Unlabeled(_) => None
    }
  );

let written_labels =
    (sm: SliceMap.t, id: Id.t): option(list((string, Id.t))) =>
  switch (Id.Map.find(sm.map, id)) {
  | Some(InfoExp({ user_term: { term: Tuple(es), _ }, _ })) =>
    Some(named_labels(es))
  | Some(InfoPat({ user_term: { term: Tuple(ps), _ }, _ })) =>
    Some(named_labels(ps))
  | _ => None
  };

let enclosing_fun = (sm: SliceMap.t, id: Id.t): option(Id.t) => {
  let is_pattern = (host: Id.t) =>
    switch (Id.Map.find(sm.map, host)) {
    | Some(InfoPat(_)) => true
    | _ => false
    };
  let host =
    Id.Map.find(sm.map, id)
    |> Option.value_map(~default=[], ~f=Info.ancestors_of)
    |> List.find(~f=a => !Id.equal(a, id) && !is_pattern(a));
  switch (host, Option.bind(host, ~f=Id.Map.find(sm.map))) {
  | (Some(f), Some(InfoExp({ user_term: { term: Fun(_), _ }, _ }))) =>
    Some(f)
  | _ => None
  };
};

let annotated_twice = (sliced: SliceMap.t, id: Id.t): bool =>
  switch (Id.Map.find(sliced.map, id)) {
  | Some(InfoExp({ user_term: { term: Fun(p, _, _, _), _ }, ana, ctx, _ })) =>
    switch (Pat.term_of(unparen_pat(p))) {
    | Asc(_, written) =>
      let (expected, _) = MatchedTyp.arrow_tolerant(ctx, ana);
      !
        TypGap.is_gap(
          TypGap.slice_meet(
            ctx,
            TypGap.known(written),
            TypGap.known(expected),
          ),
        );
    | _ => false
    }
  | _ => false
  };

let expected_names = (expected: Typ.t): list(string) =>
  switch (Typ.term_of(TypGap.unparen(expected))) {
  | ProdExtension(a, b) => List.concat_map([a, b], ~f=Slicer.labels)
  | _ => Slicer.labels(expected)
  };

let label_kept_twice =
    (written: list((string, Id.t)), present: Id.Set.t, expected: Typ.t)
    : bool =>
  List.exists(written, ~f=((l, id)) =>
    Id.Set.mem(present, id)
    && List.mem(expected_names(expected), l, ~equal=String.equal)
  );

let parent = path => List.drop_last(path) |> Option.value(~default=[]);

let earlier_arms_cover = ((_, arms): (Typ.t, list(Typ.t))) => {
  let known = t => [[], ...TypGap.subterm_paths(TypGap.known(t))];
  let has = (k, x) => List.mem(k, x, ~equal=List.equal(Int.equal));
  let rec go =
    fun
    | [] => true
    | [k, ...later] =>
      List.for_all(later, ~f=k' =>
        List.for_all(k', ~f=x => x == [] || !has(k, parent(x)) || has(k, x))
      )
      && go(later);
  go(List.map(arms, ~f=known));
};

let failures: Stdlib.Hashtbl.t(string, list(string)) =
  Stdlib.Hashtbl.create(16);

let record = (what, e: Exp.t, truth: option(C.t)) => {
  let label =
    switch (truth) {
    | Some(c) =>
      String.concat(~sep=" ", c.features) ++ "\n    " ++ show_exp_src(e)
    | None => "unit\n    " ++ show_exp_src(e)
    };
  Stdlib.Hashtbl.replace(
    failures,
    what,
    [
      label,
      ...Option.value(Stdlib.Hashtbl.find_opt(failures, what), ~default=[]),
    ],
  );
};

let debug = Sys.getenv("SLICING_DEBUG") != None;

let in_scope_of = (sm: SliceMap.t, c: C.t): C.t => {
  let resolved = (f: C.focus): C.focus => {
    let named = Typ.resolve_vars(SliceMap.ctx_at(sm, f.at));
    {
      ...f,
      sources: List.map(f.sources, ~f=((id, ty)) => (id, named(ty))),
      known: named(f.known),
    };
  };
  {
    ...c,
    foci: List.map(c.foci, ~f=resolved),
    ill: Option.map(c.ill, ~f=resolved),
  };
};

let load = (~unit_test, ~truth=?, e: Exp.t): option(prog) => {
  let ill = Option.bind(truth, ~f=(c: C.t) => c.ill) != None;
  switch (SliceMap.trace(base_ctx(), e)) {
  | exception exn =>
    record("exception " ++ Exn.to_string(exn), e, truth);
    None;
  | sm when !unit_test && !ill && marks(sm.map) != [] =>
    if (debug) {
      Printf.printf("marked: %s\n", show_exp_src(e));
    };
    None;
  | sm =>
    let root = Exp.rep_id(e);
    switch (syn(sm, root)) {
    | None => None
    | Some(full) =>
      Some({
        e,
        sm,
        root,
        full,
        case_free: !Id.Map.exists(sm.map, ~f=is_join),
        unit_test,
        truth: Option.map(truth, ~f=in_scope_of(sm)),
      })
    };
  };
};

let written_sources = [
  "type Expr = rec e -> (+ Num(Int) + Add((e, e)) + If((e, e, e)) + Less((e, e))) in type Value = + N(Int) + B(Bool) + Wrong in let add = fun (v : (Value, Value)) -> case v | (N(a), N(b)) => N(a + b) | _ => Wrong end in let value_of : Expr -> Value = fun e -> case e | Num(n) => N(n) | Add((l, r)) => add((value_of(l), value_of(r))) | If((c, t, f)) => (case value_of(c) | B(b) => if b then value_of(t) else value_of(f) | _ => Wrong end) | Less((l, r)) => (case (value_of(l), value_of(r)) | (N(a), N(b)) => B(a < b) | _ => Wrong end) end in (value_of(If((Less((Num(1), Num(2))), Num(3), Num(4)))), value_of)",
  "type List(a) = + Nil + Cons(a, List(a)) in let map : (a -> b, List(a)) -> List(b) = fun (f, xs) -> case xs | Nil => Nil | Cons(x, rest) => Cons(f(x), map@<a, b>(f, rest)) end in let fold : ((b, a) -> b, b, List(a)) -> b = fun (f, z, xs) -> case xs | Nil => z | Cons(x, rest) => fold@<b, a>(f, f(z, x), rest) end in let xs = Cons(1, Cons(2, Nil)) in let flags = map@<Int, Bool>(fun (n : Int) -> n < 2, xs) in (flags, fold@<Int, Int>(fun (a : Int, b : Int) -> a + b, 0, xs))",
  "let map = typfun a, b -> fun (f : a -> b) -> fun (xs : [a]) -> (fix (go : [a] -> [b]) -> fun ys -> case ys | [] => [] | y :: rest => f(y) :: go(rest) end)(xs) in let filter = typfun a -> fun (p : a -> Bool) -> fun (xs : [a]) -> (fix (go : [a] -> [a]) -> fun ys -> case ys | [] => [] | y :: rest => if p(y) then y :: go(rest) else go(rest) end)(xs) in let pairs = map@<Int, (Int, Bool)>(fun (n : Int) -> (n, n < 3))([1, 2, 3, 4]) in filter@<(Int, Bool)>(fun (_, keep) -> keep)(pairs)",
  "let (even, odd) : (Int -> Bool, Int -> Bool) = (fun n -> if n == 0 then true else odd(n - 1), fun n -> if n == 0 then false else even(n - 1)) in let count = fun n -> if n == 0 then (0, 0) else (let (e, o) = count(n - 1) in if even(n) then (e + 1, o) else (e, o + 1)) in (count(10), odd)",
  "module Stack : { type T = [Int]; let empty : T; let push : (Int, T) -> T; let top : T -> + None + Some(Int) } = { type T = [Int]; let empty = []; let push = fun (x, s) -> x :: s; let top = fun s -> case s | [] => None | x :: _ => Some(x) end } in let s = Stack.push(1, Stack.push(2, Stack.empty)) in case Stack.top(s) | Some(n) => (n, s) | None => (0, Stack.empty) end",
  "module Shapes = { type Shape = + Circle(Float) + Rect((w = Float, h = Float)); module Area = { let of_rect = fun ((w = w, h = h) : (w = Float, h = Float)) -> w *. h; let circle = fun (r : Float) -> 3.14 *. r *. r }; let area = fun (s : Shape) -> case s | Circle(r) => Area.circle(r) | Rect(d) => Area.of_rect(d) end } in let shapes : [Shapes.Shape] = [Circle(1.0), Rect((w = 2.0, h = 3.0))] in case shapes | s :: _ => (Shapes.area(s), Shapes.Area.circle) | [] => (0.0, fun (r : Float) -> r) end",
  "type Config = (name = String, size = (w = Int, h = Int), flags = [Bool]) in let base : Config = (name = \"base\", size = (w = 1, h = 2), flags = [true]) in let resize = fun (c : Config, k : Int) -> ((flags = c.flags, name = c.name, size = (h = c.size.h * k, w = c.size.w * k)) : Config) in let bigger : Config = resize(base, 3) in let area = fun ((w = w, h = h) : (w = Int, h = Int)) -> w * h in (area(bigger.size), bigger.flags, (bigger.name, resize))",
  "type State = + Idle + Running((job = Int, left = Int)) + Failed(String) in type Event = + Start(Int) + Tick + Stop in let step : (State, Event) -> State = fun (s, e) -> case (s, e) | (Idle, Start(n)) => Running((job = n, left = 3)) | (Running((job = j, left = l)), Tick) => if l == 0 then Idle else Running((left = l - 1, job = j)) | (Running(_), Stop) => Failed(\"stopped\") | (Failed(m), _) => Failed(m) | _ => s end in let run = fun (s : State, es : [Event]) -> case es | [] => s | e :: rest => run(step(s, e), rest) end in run(Idle, [Start(1), Tick, Stop])",
  "let zero : (a -> a) -> a -> a = fun s -> fun z -> z in let succ : ((a -> a) -> a -> a) -> (b -> b) -> b -> b = ? in let two = typfun a -> fun (s : a -> a) -> fun (z : a) -> s(s(z)) in let plus = fun (m : poly a -> (a -> a) -> a -> a, n : poly a -> (a -> a) -> a -> a) -> typfun a -> fun (s : a -> a) -> fun (z : a) -> m@<a>(s)(n@<a>(s)(z)) in (plus(two, zero)@<Int>(fun (n : Int) -> n + 1)(0), plus(two, two)@<Bool>, succ)",
  "type Tree(a) = + Leaf + Node((l = Tree(a), v = a, r = Tree(a))) in let insert : (Int, Tree(Int)) -> Tree(Int) = fun (x, t) -> case t | Leaf => Node((l = Leaf, v = x, r = Leaf)) | Node((l = l, v = v, r = r)) => if x < v then Node((l = insert(x, l), v = v, r = r)) else Node((l = l, v = v, r = insert(x, r))) end in let depth = typfun a -> fun (t : Tree(a)) -> case t | Leaf => 0 | Node((l = l, v = _, r = r)) => (let (a, b) = (depth@<a>(l), depth@<a>(r)) in if a < b then b + 1 else a + 1) end in depth@<Int>(insert(1, insert(2, Leaf)))",
  "type Result(a, e) = + Ok(a) + Err(e) in let bind : (Result(a, e), a -> Result(b, e)) -> Result(b, e) = fun (r, f) -> case r | Ok(x) => f(x) | Err(m) => Err(m) end in let half : Int -> Result(Int, String) = fun n -> if n < 0 then Err(\"negative\") else Ok(n / 2) in let quarter = fun (n : Int) -> bind@<Int, String, Int>(half(n), half) in case quarter(8) | Ok(n) => (n, true) | Err(m) => (0, m == \"negative\") end",
  "let compose = typfun a, b, c -> fun (f : a -> b, g : b -> c) -> fun (x : a) -> g(f(x)) in let twice = typfun a -> compose@<a, a, a>(_, _) in let inc = fun (n : Int) -> n + 1 in let show = compose@<Int, Int, (Int, Bool)>(inc, fun (n : Int) -> (n, n < 5)) in (show(2), twice@<Int>(inc, inc)(1), compose@<Int, Bool, [Bool]>(_, fun (b : Bool) -> [b])(fun (n : Int) -> n == 0))",
  "let lookup = typfun v -> fun (key : String, table : [(String, v)], default : v) -> case table | [] => default | (k, v) :: rest => if k == key then v else lookup@<v>(key, rest, default) end in let env = [(\"x\", (1, true)), (\"y\", (2, false))] in let (n, b) = lookup@<(Int, Bool)>(\"y\", env, (0, true)) in if b then [n] else (case env | (_, (m, _)) :: _ => [n, m] | [] => [] end)",
  "module M : { type T = (Int, Bool); let mk : Int -> T; let swap : T -> (Bool, Int) } = { type T = (Int, Bool); let mk(n) = (n, n < 3); let swap((a, b) : T) = (b, a) } in module N = { module Inner = M; let x = Inner.swap(Inner.mk(1)); let y : Inner.T = (2, true) } in let (b, n) = N.x in (N.y, if b then n else fst(N.Inner.mk(2)))",
  "let describe = fun (xs : [(tag = String, value = ?)]) -> case xs | [] => (\"none\", 0) | [(tag = t, value = v)] => (t, v) | (tag = t, value = 1) :: _ => (t, 1) | _ :: rest => describe(rest) end in let checked : ((String, Int), Bool) = (describe([(value = 2, tag = \"b\"), (tag = \"a\", value = ?)]), test 1 + 1 == 2 end; true) in checked",
  "fix (f : poly a -> (poly b -> (b -> a) -> a)) -> typfun a -> typfun b -> fun (k : b -> a) -> f@<a>@<b>(k)",
  "(fix (f : (poly a -> (a -> Int))) -> (typfun b -> (fun (x : b) -> 1)) : (poly c -> (c -> Int)))@<Bool>",
  "let x = x in x",
  "let x = 1 in let x = (x, true) in let x = (x, x) in x",
  "type T = Int in let f = fun (x : T) -> x in type T = Bool in (f, (true : T))",
  "let r = fun (b : Bool) -> if b then r(false) else 1 in r(true)",
  "let r = fun (b : Bool) -> (r(b), 1) in r",
  "let (f, g) = (fun (x : Bool) -> if x then ? else g(x), fun (y : Bool) -> f(y)) in g(true)",
  "let f : poly a -> a -> a = fun x -> x in f@<Int -> Int>(f@<Int>)",
  "let id : a -> a = fun x -> x in (id@<Bool>(true), id)",
  "let c = fun (b : Bool, x : a, y : a) -> if b then x else y in c@<Int>(true, _, 2)",
  "type F = abs p, q -> (p -> q, [p]) in let v : F(Int, _)(Bool) = (fun n -> n < 1, [2]) in v",
  "type L = rec t -> (+ Nil + Cons((Bool, t))) in type R = (p = L, q = Int).p in (Cons((true, Nil)) : R)",
  "type G(a) = + End + Both((G((a, a)), a)) in case (? : G(Int)) | Both((next, n)) => (next, n) | End => ? end",
  "let q = (a = 1, c = (true, 2)) in let (a = x, c = (p, y)) = q in (x, y)",
  "let p : (Bool, a = Int) = (a = 1, true) in let (y, a = x) = p in (y, x)",
  "(fun (c = z, a = x) -> (x, z))((case ? | true => (a = 1, c = ?) | _ => (c = [true], a = ?) end))",
  "[(a = 2, b = ?, c = ?), (2, b = ?, c = 2)] : [(a = Int, b = Bool, c = Int)]",
  "let (a = x, b = y) : ((a = Int) ... (b = Bool)) = ((a = 1) ... (b = true)) in (x, y)",
  "(if ? then (_ = 1, true) else (2, _ = ?)) : (_ = Int, Bool)",
  "{ let a = 1; let b = { let c = true } } : (a = Int, b = (c = Bool))",
  "module M : { let x : Int; let z : Bool } = { let z = true; let x = 1; let y = 2 } in M",
  "module M : { module N : { let u : [Int] } } = { module N = { let u = 1 :: ? } } in M.N.u",
  "use Int in let f = fun (x : ?) -> x + 1 in (f(2), f)",
  "case (? : (Int, ?)) | (1, x) => (x : Bool) | (n, _) => n == 2 end",
  "case C0(1) | C0(a) => (fun (z : Int) -> z, ?) | C1(b) => (?, true) | _ => (fun z -> 1, 2) end",
  "let p = case C0(1) | C0(x) => (a = fun (z : Int) -> z, b = ?) | C1(y) => (a = fun (w : Int) -> w, b = true) end in (p.a, p.b)",
  "(if ? then (if ? then (1, ?) else (?, true)) else (?, ?)) : (Int, Bool)",
  "[[1], [?], true :: [], [] @ [2]]",
  "let f = fun x -> case x | (a, b) => a | _ => 1 end in f((true, 2))",
  "(1 : Bool) + (if true then 2 else \"two\")",
  "M.x + (let M = (x = 1) in M.x)",
  "let h = typfun a -> fun (x : (p = a, q = Int).p) -> [x] in h@<poly b -> b -> Int>",
  "let f = fun ((x : Int), (y : Bool)) -> (y, x) in let g = f(_, true) in (g, g(2))",
  "let x : Missing = 1 in case x | Gone(y) => y | _ => (x, undefined) end",
];

let unloaded = ref([]);

let chosen: option(list(string)) =
  Sys.getenv("SLICING_PROGRAMS") |> Option.map(~f=String.split_lines);

let uses_itself = (p: prog): bool => {
  let definitions =
    Id.Map.data(p.sm.map)
    |> List.concat_map(~f=(info: Info.t) =>
         switch (info) {
         | InfoExp({ user_term: { term: Let(pat, def, _), _ }, _ }) =>
           List.map(SliceMap.bound_ids(pat), ~f=id => (id, Exp.rep_id(def)))
         | _ => []
         }
       )
    |> Id.Map.of_alist_reduce(~f=(def, _) => def);
  Id.Map.exists(p.sm.map, ~f=info =>
    switch (info) {
    | InfoExp({ user_term: { term: Var(x), _ }, ctx, ancestors, _ }) =>
      Ctx.lookup_var(ctx, x)
      |> Option.bind(~f=({ id, _ }: Ctx.var_entry) =>
           Id.Map.find(definitions, id)
         )
      |> Option.exists(~f=def => List.mem(ancestors, def, ~equal=Id.equal))
    | _ => false
    }
  );
};

let is_matching = (p: prog): bool =>
  switch (Sys.getenv("SLICING_MATCH")) {
  | None => true
  | Some(wanted) =>
    String.split(wanted, ~on='|')
    |> List.exists(~f=substring =>
         String.equal(substring, "recursive")
           ? uses_itself(p)
           : String.is_substring(show_exp_src(p.e), ~substring)
       )
  };

type ty =
  | TI
  | TB
  | TF;

let pick = (rand, xs) =>
  List.nth_exn(xs, Stdlib.Random.State.int(rand, List.length(xs)));

let ovl_source = (~blocks, rand): string => {
  let env = ref([]);
  let rec component = (t, depth) => {
    let reuse =
      List.filter(env^, ~f=((_, t')) => t' == t) |> List.map(~f=fst);
    let base =
      switch (t) {
      | TI => [
          "1",
          "?",
          "id@<Int>(3)",
          "fst(pair@<Int>(4))",
          "twice@<Int>(fun z -> z)(5)",
        ]
      | TB => ["true", "?", "id@<Bool>(false)", "snd(pair@<Bool>(true))"]
      | TF => [
          "fun (z : Int) -> z",
          "fun z -> 1",
          "?",
          "id@<Int -> Int>(fun w -> w)",
          "fun z -> id@<Int>(z)",
          "twice@<Int -> Int>(fun g -> g)",
        ]
      };
    if (reuse != [] && depth > 0 && Stdlib.Random.State.int(rand, 3) == 0) {
      pick(rand, reuse);
    } else if (t == TI && depth > 0 && Stdlib.Random.State.int(rand, 5) == 0) {
      "(" ++ component(TF, depth - 1) ++ ")(2)";
    } else {
      pick(rand, base);
    };
  };
  let block = i => {
    let t1 = pick(rand, [TI, TB, TF]);
    let t2 = pick(rand, [TI, TB, TF]);
    let n = 2 + Stdlib.Random.State.int(rand, 3);
    let arm = k => {
      let pat =
        k == n - 1
          ? "_" : "C" ++ Int.to_string(k) ++ "(a" ++ Int.to_string(k) ++ ")";
      pat ++ " => (" ++ component(t1, 2) ++ ", " ++ component(t2, 2) ++ ")";
    };
    let name = "b" ++ Int.to_string(i);
    env :=
      [("fst(" ++ name ++ ")", t1), ("snd(" ++ name ++ ")", t2), ...env^];
    "let "
    ++ name
    ++ " = case C0(1) | "
    ++ String.concat(~sep=" | ", List.init(n, ~f=arm))
    ++ " end in ";
  };
  let prelude = "let id = typfun a -> fun (x : a) -> x in let pair = typfun a -> fun (x : a) -> (x, x) in let twice = typfun a -> fun (f : a -> a) -> fun (x : a) -> f(f(x)) in ";
  let defs = String.concat(~sep="", List.init(blocks, ~f=block));
  let uses = List.init(max(2, blocks / 2), ~f=_ => fst(pick(rand, env^)));
  prelude ++ defs ++ "(" ++ String.concat(~sep=", ", uses) ++ ")";
};

let parse = (src: string): option(Exp.t) =>
  switch (parse_exp(src)) {
  | exception _ => None
  | e => Some(e)
  };

let ovl_program = (~blocks, ~seed): option(prog) => {
  let rand = Stdlib.Random.State.make([|seed|]);
  let rec attempt = n =>
    n == 0
      ? None
      : (
        switch (
          parse(ovl_source(~blocks, rand))
          |> Option.bind(~f=load(~unit_test=true))
          |> Option.map(~f=(p: prog) =>
               {
                 ...p,
                 unit_test: false,
               }
             )
        ) {
        | Some(p) => Some(p)
        | None => attempt(n - 1)
        }
      );
  attempt(10);
};

let written: Lazy.t(list(prog)) =
  lazy(
    List.filter_map(Option.value(chosen, ~default=written_sources), ~f=src =>
      switch (load(~unit_test=true, parse_exp(src))) {
      | Some(p) => Some(p)
      | None =>
        unloaded := [src, ...unloaded^];
        None;
      }
    )
    |> List.filter(~f=is_matching)
  );

let random = (n: int): option(prog) =>
  (
    n mod C.kinds == C.kinds - 1
      ? ovl_program(~blocks=2 + n / C.kinds mod 3, ~seed=TypedGen.seed + n)
      : C.random(n)
        |> Option.bind(~f=(c: C.t) =>
             load(~unit_test=false, ~truth=c, c.exp)
           )
  )
  |> Option.filter(~f=is_matching);

let tables: ref(list(unit => unit)) = ref([]);

let table = () => {
  let tbl = Stdlib.Hashtbl.create(64);
  tables := [() => Stdlib.Hashtbl.reset(tbl), ...tables^];
  tbl;
};

let forget = () => List.iter(tables^, ~f=reset => reset());

let of_part = ((part, parts), n) => n mod parts == part;

let each =
    (
      ~part=(0, 1),
      ~until=() => false,
      ~random as count,
      name,
      f: prog => unit,
    )
    : int => {
  let checked = ref(0);
  let count =
    Option.is_some(chosen)
      ? 0
      : Int.min(
          TypedGen.env_int("SLICING_RANDOM", Int.max_value),
          count * TypedGen.long_factor,
        );
  let check = (what, n, total, p) => {
    C.G.report_progress(
      Printf.sprintf("%s: %s %d of %d", name, what, n + 1, total),
    );
    incr(checked);
    f(p);
    forget();
  };
  let written = Lazy.force(written);
  List.iteri(written, ~f=(n, p) =>
    if (of_part(part, n) && !until()) {
      check("written program", n, List.length(written), p);
    }
  );
  let only = Sys.getenv("SLICING_ONLY") |> Option.map(~f=Int.of_string);
  let wanted = n => Option.value_map(only, ~default=true, ~f=Int.equal(n));
  for (n in 0 to count - 1) {
    if (of_part(part, n) && wanted(n) && !until()) {
      Option.iter(random(n), ~f=check("random program", n, count));
    };
  };
  checked^;
};

let ty_of = (p: prog, id) => syn(p.sm, id);

let every_node = (~holes=false, e: Exp.t): list(Id.t) => {
  let found = ref([]);
  let visit = (rep, is_hole, continue, x) => {
    if (holes || !is_hole(x)) {
      found := [rep(x), ...found^];
    };
    continue(x);
  };
  let _ =
    Exp.map_term(
      ~f_exp=visit(Exp.rep_id, e => Exp.term_of(e) == EmptyHole),
      ~f_pat=visit(Pat.rep_id, p => Pat.term_of(p) == EmptyHole),
      ~f_typ=
        visit(Typ.rep_id, t =>
          switch (Typ.term_of(t)) {
          | Unknown(_) => true
          | _ => false
          }
        ),
      ~f_tpat=visit(TPat.rep_id, (tp: TPat.t) => tp.term == EmptyHole),
      ~f_mod=visit(IdTagged.rep_id, (m: Mod.t) => m.term == EmptyHole),
      ~f_mpat=visit(MPat.rep_id, (m: MPat.t) => m.term == EmptyHole),
      ~f_sig=visit(IdTagged.rep_id, (i: Sig.t) => i.term == EmptyHole),
      e,
    );
  found^;
};

let written_reps = (p: prog) => {
  let written = Id.Set.of_list(every_node(~holes=true, p.e));
  reps(p) |> List.filter(~f=((id, _)) => Id.Set.mem(written, id));
};

let pin_nodes = (p: prog) =>
  written_reps(p)
  |> List.filter_map(~f=((id, info: Info.t)) =>
       switch (info) {
       | InfoExp(_)
       | InfoPat({ user_term: { term: Var(_), _ }, _ }) =>
         ty_of(p, id) |> Option.map(~f=ty => (id, ty))
       | _ => None
       }
     );

let memo = (tbl, key, f) =>
  switch (Stdlib.Hashtbl.find_opt(tbl, key)) {
  | Some(v) => v
  | None =>
    let v = f();
    Stdlib.Hashtbl.replace(tbl, key, v);
    v;
  };

let linear = Slicing_Queries.linear;

let show_slice = (s: TypSlice.t): string =>
  TypSlice.is_bot(s) ? "□" : Typ.pretty_print(TypSlice.typ(s));

type tally = {
  mutable checked: int,
  mutable outside: int,
  mutable failures: list(string),
  mutable logged: list(string),
};

let report_progress = C.G.report_progress;

let expect = (t, ~theorem, p: prog, ok, msg: unit => string) => {
  if ((t.checked + t.outside) mod 250 == 249) {
    report_progress(
      Printf.sprintf(
        "  %d checks, %d failures",
        t.checked + t.outside + 1,
        List.length(t.failures),
      ),
    );
  };
  if (theorem) {
    t.checked = t.checked + 1;
    if (!ok) {
      let failure = "program: " ++ show_exp_src(p.e) ++ "\n  " ++ msg();
      Slicing_Corpus.G.report_failure("FAIL " ++ failure);
      t.failures = [failure, ...t.failures];
    };
  } else {
    t.outside = t.outside + 1;
    if (!ok && debug) {
      t.logged = [
        "program: " ++ show_exp_src(p.e) ++ "\n  " ++ msg(),
        ...t.logged,
      ];
    };
  };
};

let note = (p: prog, msg: unit => string) =>
  if (debug) {
    Printf.printf("program: %s\n  %s\n", show_exp_src(p.e), msg());
  };

let shown =
  Sys.getenv("SLICING_SHOW")
  |> Option.map(~f=int_of_string)
  |> Option.value(~default=4);

let property =
    (
      ~random,
      ~part=(0, 1),
      ~before=() => (),
      ~after=() => (),
      name,
      body: (tally, prog) => unit,
    ) =>
  Alcotest.test_case(
    snd(part) == 1
      ? name : Printf.sprintf("%s (%d/%d)", name, fst(part) + 1, snd(part)),
    `Slow,
    () => {
      ignore(Lazy.force(written));
      if (unloaded^ != []) {
        Alcotest.failf(
          "unit test programs failed to load: %s",
          String.concat(~sep="; ", unloaded^),
        );
      };
      let t = {
        checked: 0,
        outside: 0,
        failures: [],
        logged: [],
      };
      before();
      let checked =
        each(
          ~part,
          ~random,
          name,
          p => {
            let start = Stdlib.Sys.time();
            let before = t.checked + t.outside;
            body(t, p);
            report_progress(
              Printf.sprintf(
                "TIMED %d %.3f %d %s",
                Id.Map.length(p.sm.map),
                Stdlib.Sys.time() -. start,
                t.checked + t.outside - before,
                p.unit_test ? "hand" : "gen",
              ),
            );
          },
        );
      Printf.printf(
        "\n==== %s\n  programs %d, checks %d, failures %d, outside the theorem %d\n",
        name,
        checked,
        t.checked,
        List.length(t.failures),
        t.outside,
      );
      List.iteri(List.rev(t.failures), ~f=(i, s) =>
        if (i < shown) {
          print_endline("FAIL " ++ s);
        }
      );
      List.iteri(List.rev(t.logged), ~f=(i, s) =>
        if (i < shown / 2) {
          print_endline("LOG " ++ s);
        }
      );
      after();
      if (t.failures != []) {
        Alcotest.failf(
          "%s: %d of %d checks failed",
          name,
          List.length(t.failures),
          t.checked,
        );
      };
    },
  );

let in_parts = (parts: int, test: ((int, int)) => 'a): list('a) =>
  List.init(parts, ~f=i => test((i, parts)));

let in_rotation = (p: prog, choices: list('a)): list('a) =>
  if (!TypedGen.long) {
    let turn = Stdlib.Hashtbl.hash((TypedGen.seed, show_exp_src(p.e)));
    [List.nth_exn(choices, turn mod List.length(choices))];
  } else {
    choices;
  };

let is_hole = (t: Typ.t): bool =>
  switch (Typ.term_of(TypGap.unparen(t))) {
  | Unknown(_) => true
  | _ => false
  };

let part_sources = (map, ty: Typ.t, path): list(Id.t) =>
  switch (TypGap.at(ty, path)) {
  | Some(t) =>
    TypSource.sources(
      map,
      IdTagged.ids(Typ.strip_wrappers(t))
      |> List.filter(~f=id => !Id.equal(id, Id.invalid)),
    )
    |> List.dedup_and_sort(~compare)
  | None => []
  };

let prefix = (a, b) =>
  List.length(a) <= List.length(b)
  && List.equal(Int.equal, a, List.take(b, List.length(a)));

let shared_source = (map, ty: Typ.t): bool => {
  let st =
    [[], ...TypGap.subterm_paths(ty)]
    |> List.map(~f=p => (p, part_sources(map, ty, p)));
  List.exists(st, ~f=((a, sa)) =>
    List.exists(st, ~f=((b, sb)) =>
      !prefix(a, b)
      && !prefix(b, a)
      && List.exists(sa, ~f=id => List.mem(sb, id, ~equal=Id.equal))
    )
  );
};

let weakly_aliased = (p: prog): bool =>
  List.exists(reps(p), ~f=((_, info: Info.t)) =>
    switch (info) {
    | InfoExp({
        user_term: { term: Match(_, [_, _, ..._] as rules), _ },
        _,
      }) =>
      List.exists(rules, ~f=((_, b)) =>
        switch (syn(p.sm, Exp.rep_id(b))) {
        | Some(ty) => shared_source(p.sm.map, ty)
        | None => false
        }
      )
    | _ => false
    }
  );

type check = {
  probe: JointLive.probe,
  family: Slicing_Queries.family,
  focus: option(C.focus),
};

let probe_of = (id, side, query): JointLive.probe => {
  id,
  side,
  query,
};

let checks_tbl = table();

let node_probes = TypedGen.env_int("SLICING_NODE_PROBES", 20);

let node_queries = TypedGen.env_int("SLICING_NODE_QUERIES", 3);

let cover_min = TypedGen.env_int("SLICING_COVER_MIN", 10);

let form_of = (info: Info.t): string =>
  Info.sort_of(info)
  |> Sort.show
  |> (s => s ++ " " ++ Cls.show(Info.cls_of(info)));

let known_side = (p: prog, n: (Id.t, Slicer.side)) =>
  !
    TypSlice.is_bot(
      TypSlice.of_typ(
        TypGap.known(TypSlice.typ(JointLive.whole(p.sm, n))),
      ),
    );

let candidates = (p: prog) =>
  written_reps(p)
  |> List.concat_map(~f=((id, info: Info.t)) =>
       switch (info) {
       | InfoExp(_)
       | InfoPat(_) => [(id, info, Slicer.Syn), (id, info, Ana)]
       | InfoTyp(_) => [(id, info, Slicer.Syn)]
       | _ => []
       }
     )
  |> List.filter(~f=((id, _, side)) => known_side(p, (id, side)));

let rare_nodes = (p: prog): list((Id.t, list(Slicer.side))) => {
  let probed = Hashtbl.create((module String));
  let rand =
    Stdlib.Random.State.make([|TypedGen.seed, Id.Map.length(p.sm.map)|]);
  let pool =
    List.map(candidates(p), ~f=((id, info, side)) =>
      (Stdlib.Random.State.bits(rand), form_of(info), id, side)
    )
    |> List.sort(~compare=((a, _, _, _), (b, _, _, _)) =>
         Int.compare(a, b)
       )
    |> List.map(~f=((_, form, id, side)) => {
         Hashtbl.incr(probed, form);
         (Hashtbl.find_exn(probed, form), id, side);
       })
    |> List.stable_sort(~compare=((a, _, _), (b, _, _)) =>
         Int.compare(a, b)
       );
  let small = p.unit_test && Id.Map.length(p.sm.map) <= 250;
  List.take(pool, small ? List.length(pool) : node_probes)
  |> List.map(~f=((_, id, side)) => (id, [side]));
};

let checks_at =
    (~focus: option(C.focus)=?, p: prog, (id, side): (Id.t, Slicer.side))
    : list(check) => {
  let whole = JointLive.whole(p.sm, (id, side));
  let ctx = SliceMap.ctx_at(p.sm, id);
  let sources =
    Option.value_map(focus, ~default=[], ~f=(f: C.focus) =>
      List.map(f.sources, ~f=snd)
    );
  Slicing_Queries.families(ctx, ~sources, TypSlice.typ(whole))
  |> List.map(~f=((family, q)) =>
       {
         probe: probe_of(id, side, q),
         family,
         focus,
       }
     );
};

let checks = (p: prog): list(check) =>
  memo(checks_tbl, p.root, () => {
    switch (p.truth) {
    | Some(c) =>
      List.concat_map(Option.to_list(c.ill) @ c.foci, ~f=(f: C.focus) =>
        checks_at(~focus=f, p, (f.at, f.side))
      )
      @ List.concat_map(rare_nodes(p), ~f=((id, sides)) =>
          List.concat_map(sides, ~f=side =>
            List.take(checks_at(p, (id, side)), node_queries)
          )
        )
    | None =>
      checks_at(p, (p.root, Syn))
      @ List.concat_map(rare_nodes(p), ~f=((id, sides)) =>
          List.concat_map(sides, ~f=side =>
            List.take(checks_at(p, (id, side)), node_queries)
          )
        )
    }
  });

let root_check = (p: prog): list(check) => {
  let key = (p.root, Slicer.Syn);
  known_side(p, key)
    ? [
      {
        probe: probe_of(p.root, Syn, JointLive.whole(p.sm, key)),
        family: Whole,
        focus: None,
      },
    ]
    : [];
};

type usage = {
  exps: int,
  uses: int,
  variables: int,
  variables_used: int,
  aliases: int,
  aliases_used: int,
};

let no_usage = {
  exps: 0,
  uses: 0,
  variables: 0,
  variables_used: 0,
  aliases: 0,
  aliases_used: 0,
};

let add_usage = (a: usage, b: usage): usage => {
  exps: a.exps + b.exps,
  uses: a.uses + b.uses,
  variables: a.variables + b.variables,
  variables_used: a.variables_used + b.variables_used,
  aliases: a.aliases + b.aliases,
  aliases_used: a.aliases_used + b.aliases_used,
};

let usage = (p: prog): usage => {
  let written = Id.Set.of_list(every_node(~holes=true, p.e));
  let is_declared = id => Id.Map.mem(p.sm.map, id);
  let owner_of = (ctx, c) =>
    Ctx.lookup_ctr(ctx, c)
    |> Option.bind(~f=(e: Ctx.var_entry) => Ctx.result_head_name_of(e.typ))
    |> Option.bind(~f=Ctx.lookup_tvar_id(ctx))
    |> Option.to_list;
  let (exps, uses, variables, aliases, named) =
    Id.Map.fold(
      p.sm.map,
      ~init=(0, [], [], [], []),
      ~f=(~key, ~data, (exps, uses, variables, aliases, named) as acc) =>
      if (!Id.equal(key, Info.id_of(data)) || !Id.Set.mem(written, key)) {
        acc;
      } else {
        switch (data) {
        | InfoExp({ user_term: { term: Var(x), _ }, ctx, _ }) =>
          let found =
            Ctx.lookup_var(ctx, x)
            |> Option.map(~f=({ id, _ }: Ctx.var_entry) => id)
            |> Option.filter(~f=is_declared);
          (
            exps + 1,
            Option.to_list(found) @ uses,
            variables,
            aliases,
            named,
          );
        | InfoExp({ user_term: { term: TyAlias(tp, _, _), _ }, _ }) =>
          let name =
            switch (TPat.head_of(tp)) {
            | Some((_, head, _)) =>
              Option.value(
                TPat.place_of_name(head),
                ~default=TPat.rep_id(head),
              )
            | None => TPat.rep_id(tp)
            };
          (exps + 1, uses, variables, [name, ...aliases], named);
        | InfoExp({ user_term: { term: Constructor(c, _), _ }, ctx, _ }) => (
            exps + 1,
            uses,
            variables,
            aliases,
            owner_of(ctx, c) @ named,
          )
        | InfoPat({ user_term: { term: Constructor(c, _), _ }, ctx, _ }) => (
            exps,
            uses,
            variables,
            aliases,
            owner_of(ctx, c) @ named,
          )
        | InfoExp({ user_term: { term: Parens(_), _ }, _ }) => acc
        | InfoExp(_) => (exps + 1, uses, variables, aliases, named)
        | InfoPat({ user_term: { term: Var(_), _ }, _ }) => (
            exps,
            uses,
            [key, ...variables],
            aliases,
            named,
          )
        | InfoTyp({ user_term: { term: Var(x), _ }, ctx, _ }) => (
            exps,
            uses,
            variables,
            aliases,
            Option.to_list(Ctx.lookup_tvar_id(ctx, x)) @ named,
          )
        | _ => acc
        };
      }
    );
  let among = (names, found) =>
    List.count(names, ~f=Id.Set.mem(Id.Set.of_list(found)));
  {
    exps,
    uses: List.length(uses),
    variables: List.length(variables),
    variables_used: among(variables, uses),
    aliases: List.length(aliases),
    aliases_used: among(aliases, named),
  };
};

let effort_modes: list(JointExplain.mode) = [
  Full,
  Minimal(Min),
  Minimal(Med),
];

let explainer = (p: prog, mode: JointExplain.mode): JointExplain.t =>
  JointExplain.create(
    ~settings={
      mode,
      monotonic: true,
    },
    p.sm,
  );

let cover_percent = TypedGen.env_int("SLICING_COVER_PERCENT", 75);

let min_slices_tbl = table();

let min_slice = (p: prog, probe: JointLive.probe): JointExplain.slice =>
  memo(min_slices_tbl, (JointLive.key(probe), probe.query.key), () =>
    JointExplain.solve(explainer(p, Minimal(Min)), [probe])
  );

let slice_at = (p: prog, mode: JointExplain.mode, probe): JointExplain.slice =>
  mode == Minimal(Min)
    ? min_slice(p, probe) : JointExplain.solve(explainer(p, mode), [probe]);

let spots_tbl = table();

let spots = (p: prog): Stdlib.Seq.t(check) =>
  memo(
    spots_tbl,
    p.root,
    () => {
      let size = Id.Map.length(p.sm.map);
      let rand = Stdlib.Random.State.make([|TypedGen.seed, size|]);
      let shuffled = xs =>
        List.map(xs, ~f=x => (Stdlib.Random.State.bits(rand), x))
        |> List.sort(~compare=((a, _), (b, _)) => Int.compare(a, b))
        |> List.map(~f=snd);
      let nodes =
        List.map(candidates(p), ~f=((id, _, side)) => (id, side));
      let askable = Id.Set.of_list(List.map(nodes, ~f=fst));
      let goal = cover_percent * Id.Set.length(askable);
      let with_slice = (covered, { probe, _ }) =>
        Id.Set.union(
          covered,
          Id.Set.inter(askable, min_slice(p, probe).present),
        );
      let rec next = ((covered, asked, first, nodes)) => {
        let covered =
          Option.value_map(asked, ~default=covered, ~f=with_slice(covered));
        switch (first, nodes) {
        | ([check, ...first], _) =>
          Some((check, (covered, Some(check), first, nodes)))
        | ([], []) => None
        | ([], _) when 100 * Id.Set.length(covered) >= goal => None
        | ([], [(id, _), ...rest]) when Id.Set.mem(covered, id) =>
          next((covered, None, [], rest))
        | ([], [node, ...rest]) =>
          switch (List.hd(shuffled(checks_at(p, node)))) {
          | None => next((covered, None, [], rest))
          | Some(check) => Some((check, (covered, Some(check), [], rest)))
          }
        };
      };
      let first =
        root_check(p)
        @ (
          Option.bind(p.truth, ~f=(c: C.t) => c.ill)
          |> Option.to_list
          |> List.concat_map(~f=(f: C.focus) =>
               List.take(
                 shuffled(checks_at(~focus=f, p, (f.at, f.side))),
                 1,
               )
             )
        );
      Stdlib.Seq.unfold(next, (Id.Set.empty, None, first, shuffled(nodes)))
      |> Stdlib.Seq.memoize;
    },
  );

let covering = (p: prog): list(check) => Stdlib.List.of_seq(spots(p));

let some_checks = (p: prog): list(check) =>
  p.unit_test || TypedGen.long ? checks(p) : covering(p);

let questions = (p: prog): int =>
  Int.clamp_exn(Id.Map.length(p.sm.map) / 30, ~min=3, ~max=40);

let sampled = (~count=?, p: prog, xs: list('a)): list('a) =>
  TypedGen.long
    ? xs
    : Slicing_Queries.sample(
        Option.value_map(count, ~default=questions(p), ~f=count => count(p)),
        Id.Map.length(p.sm.map),
        xs,
      );

let gapped_types = (sm: SliceMap.t): list(Typ.t) =>
  InfoQuery.rep_infos(sm.map)
  |> List.concat_map(~f=((id, info: Info.t)) =>
       switch (info) {
       | InfoExp(_)
       | InfoPat(_) =>
         [Slicer.Syn, Slicer.Ana]
         |> List.filter_map(~f=side => SliceMap.view(sm, (id, side)))
       | _ => []
       }
     )
  |> List.filter(~f=TypGap.has_gap);

let cls_name = (info: Info.t): string => Cls.show(Info.cls_of(info));

let node_name = (sm: SliceMap.t, (id, side): JointLive.node): string =>
  switch (Id.Map.find(sm.map, id)) {
  | Some(info) =>
    cls_name(info) ++ (Poly.equal(side, Slicer.Syn) ? " syn" : " ana")
  | None => "?"
  };
