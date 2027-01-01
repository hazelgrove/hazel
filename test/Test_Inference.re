open Alcotest;
open Language;
open Test_Statics_Prelude;
module Written = Test_ImplicitQuantificationLaws;

/* In source rows a,b name consecutive implicit slots, t a written type
   hole, p a missing parameter, e an expression hole and l a list element.
   The fourth column locates ordinary errors. Conflicts go on the site. */
let rows = [
  (
    "01",
    "case None | Some(x) => (x + 1, x ++ \"a\") | None => (0, \"\") end",
    "a!Int/String",
    "",
    "(0,\"\")",
  ),
  (
    "02",
    "case None | Some(x) => (x ++ \"a\", x + 1) | None => (\"\", 0) end",
    "a!Int/String",
    "",
    "(\"\",0)",
  ),
  (
    "03",
    "case None@<?> | Some(x) => (x + 1, x ++ \"a\") | None => (0, \"\") end",
    "t!Int/String",
    "",
    "(0,\"\")",
  ),
  (
    "04",
    "fun () -> let n = None in ((n : Option(Int)), (n : Option(Bool)))",
    "a=Int a=Bool",
    "",
    "fn",
  ),
  (
    "05",
    "fun () -> let n = ? in ((n : Option(Int)), (n : Option(Bool)))",
    "e=Option(?)",
    "",
    "fn",
  ),
  (
    "06",
    "fun () -> let n = None@<?> in ((n : Option(Int)), (n : Option(Bool)))",
    "t!Bool/Int",
    "",
    "fn",
  ),
  ("07", "let f : ? = 2 in f(1)", "t=Int", "f", "2(1)"),
  ("08", "fun () -> let f : ? = 2 in f(1)", "t!Int/Int->?", "", "fn"),
  ("09", "let x : ? = 2 in x + 1", "t=Int", "", "3"),
  ("10", "let x : Int = 2 in x + 1", "-", "", "3"),
  (
    "11",
    "let x : ? = ? in (x + 1, x ++ \"a\")",
    "t=? e=?",
    "",
    "(?+1,?++\"a\")",
  ),
  (
    "12",
    "fun () -> let x = ? in (x + 1, x ++ \"a\")",
    "e!Int/String",
    "",
    "fn",
  ),
  (
    "13",
    "fun (x : ?) -> (x + 1, x ++ \"a\", if x then 1 else 0, x + 2)",
    "t!Bool/Int/String",
    "",
    "fn",
  ),
  (
    "14",
    "fun (x : ?) -> (if x then 1 else 0, x ++ \"a\", x + 2, x + 1)",
    "t!Bool/Int/String",
    "",
    "fn",
  ),
  ("15", "fun (f : ?) -> f(1)", "t=Int->?", "", "fn"),
  ("16", "fun (f : ?) -> f(1) + 2", "t=Int->Int", "", "fn"),
  (
    "17",
    "fun (f : ?) -> (f(1) + 2, f(true) + 3)",
    "t!Bool->Int/Int->Int",
    "",
    "fn",
  ),
  ("18", "let id : a -> a = fun x -> x in id(1)", "a=Int", "", "1"),
  ("19", "let id : a -> a = fun x -> x in id@<?>(1)", "t=Int", "", "1"),
  ("20", "let id : a -> a = fun x -> x in id@<Int>(1)", "-", "", "1"),
  (
    "21",
    "let id : a -> a = fun x -> x in id(?) + 1",
    "a=Int e=Int",
    "",
    "?+1",
  ),
  ("22", "let id : a -> a = fun x -> x in id(?)", "a=? e=?", "", "?"),
  (
    "23",
    "let pair : (a,a) -> a = fun (x,_) -> x in pair(1,true)",
    "a!Bool/Int",
    "",
    "1",
  ),
  (
    "24",
    "let pair : (a,a) -> a = fun (x,_) -> x in pair@<?>(1,true)",
    "t!Bool/Int",
    "",
    "1",
  ),
  (
    "25",
    "let pick : (a,a,a) -> a = fun (x,_,_) -> x in pick(1,true,\"s\")",
    "a!Bool/Int/String",
    "",
    "1",
  ),
  (
    "26",
    "let pick : (a,a,a) -> a = fun (x,_,_) -> x in pick(\"s\",1,true)",
    "a!Bool/Int/String",
    "",
    "\"s\"",
  ),
  ("27", "Some(3)", "a=Int", "", "Some(3)"),
  ("28", "Some@<?>(3)", "t=Int", "", "Some(3)"),
  ("29", "[None,Some(3)]", "a=Int a=Int", "", "[None,Some(3)]"),
  ("30", "case None | Some(x) => x + 1 | None => 0 end", "a=Int", "", "0"),
  (
    "31",
    "case None@<?> | Some(x) => x + 1 | None => 0 end",
    "t=Int",
    "",
    "0",
  ),
  ("32", "[L(1),R(true)]", "a=Int b=Bool a=Int b=Bool", "", "[L(1),R(true)]"),
  ("33", "[None,None]", "a=? a=?", "", "[None,None]"),
  (
    "34",
    "let len : [a] -> Int = fun xs -> length(xs) in len([None,None])",
    "a=Option(?) a=? a=?",
    "",
    "2",
  ),
  ("35", "[]", "l=?", "", "[]"),
  ("36", "1 :: []", "l=Int", "", "[1]"),
  ("37", "let xs : [?] = [true] in xs", "t=Bool", "", "[true]"),
  (
    "38",
    "let id : a -> a = fun x -> x in id([]) : [Int]",
    "a=[Int] l=Int",
    "",
    "[]",
  ),
  ("39", "[1,true]", "-", "[1,true]", "[1,true]"),
  ("40", "fun (w : Int) -> let border = ? in w - border", "e=Int", "", "fn"),
  ("41", "let border = ? in 10 - border", "e=?", "", "10-?"),
  ("42", "fun () -> let x = ? in fun (y : Int) -> y + x", "e=Int", "", "fn"),
  ("43", "fun () -> let g = fun () -> ? in g() + 1", "e=?", "", "fn"),
  ("44", "let f = fun (x : ?) -> x + 1 in f(2)", "t=Int", "", "3"),
  (
    "45",
    "let f = fun (x : ?) -> x + 1 in if true then 0 else f(true)",
    "t=Int",
    "true",
    "0",
  ),
  ("46", "fun (x : ?, y : ?) -> (x == y, y + 1)", "t=Int t=Int", "", "fn"),
  ("47", "fun (x : ?, y : ?) -> (x :: y, x + 1)", "t=Int t=[Int]", "", "fn"),
  ("48", "fun (x : ?) -> x :: x", "t!cycle", "", "fn"),
  (
    "49",
    "let twice : (a -> a,a) -> a = fun (f,x) -> f(f(x)) in twice(fun x -> [x],1)",
    "a!cycle/Int",
    "",
    "[[1]]",
  ),
  ("50", "let f = fun x -> ? in (f(1),f(true))", "p=? e=?", "", "(?,?)"),
  (
    "51",
    "module M = {let id : a -> a = fun x -> x} in M.id(1)",
    "a=Int",
    "",
    "1",
  ),
  ("52", "module M = {let x : ? = 2} in M.x + 1", "t=Int", "", "3"),
  (
    "53",
    "module M = {let x = ?} in (M.x + 1,M.x ++ \"a\")",
    "e=?",
    "",
    "(?+1,?++\"a\")",
  ),
  (
    "54",
    "module X : {type T; let v : T} = {type T = Int; let v = 1} in let id : a -> a = fun x -> x in id(X.v)",
    "a=X.T",
    "",
    "1",
  ),
  (
    "55",
    "module X : {type T; let v : T} = {type T = Int; let v = 1} in if true then 0 else X.v + 1",
    "-",
    "X.v",
    "0",
  ),
  (
    "56",
    "let poke : ((a -> Int) -> Int) -> Int = fun _ -> 1 in poke(fun k -> (let g : b -> Int = fun y -> k(y) in 1))",
    "a!scope",
    "",
    "1",
  ),
  (
    "57",
    "type Q(u) = Int in let f : Q(a) -> [a] = fun _ -> [] in f(1 : Q(Bool))",
    "l=a a=Bool",
    "",
    "[]",
  ),
  (
    "58",
    "type Q(u) = Int in let f : Q(a) -> [a] = fun _ -> [] in f(1 : Int)",
    "l=a a=?",
    "",
    "[]",
  ),
  (
    "59",
    "let p = (a=1,b=2) in let id : a -> a = fun x -> x in id([(10,3),p])",
    "a=[(a=Int,b=Int)]",
    "",
    "[(a=10,b=3),(a=1,b=2)]",
  ),
  ("60", "let id = fun x -> x in (id(1),id(true))", "p=?", "", "(1,true)"),
];

let compact = String.filter(~f=ch => !Char.is_whitespace(ch));
let show = (~explicit=false, exp) =>
  Haz3lcore.(
    ExpToSegment.exp_to_segment(
      ~ctx=ExpToSegment.in_scope_everywhere,
      ~settings=
        ExpToSegment.Settings.of_core(
          ~inline=true,
          {
            ...CoreSettings.on,
            show_implicit_quantifiers: explicit,
            evaluation: {
              ...CoreSettings.on.evaluation,
              project_tables: false,
              show_ascriptions: explicit,
            },
          },
        ),
      exp,
    )
    |> Printer.of_segment(~holes="?")
    |> compact
  );

let checked = Statics.mk(CoreSettings.on, Written.ctx);

let spell = (ctx, t) =>
  Written.text_of(~show_implicit_quantifiers=false, ctx, Solver.runtime(t))
  |> compact;

let answer = (info, a: Solver.answer) => {
  let slot =
    switch (a.place) {
    | Written => "t"
    | Parameter => "p"
    | Expression => "e"
    | Element => "l"
    | Argument(i) => i == 0 ? "a" : "b"
    };
  let text = spell(Info.ctx_of(info));
  slot
  ++ (
    switch (a.conflict) {
    | None => "=" ++ text(a.ty)
    | Some(reason) =>
      let prefix =
        switch (reason) {
        | Cycle => ["cycle"]
        | Escape => ["scope"]
        | ComparisonLimit => ["comparison"]
        | Disagreement => []
        };
      "!"
      ++ String.concat(
           prefix @ List.map(Lazy.force(a.choices), ~f=text),
           ~sep="/",
         );
    }
  );
};

let answers = (map: Statics.Map.t) =>
  Id.Map.fold(map, ~init=[], ~f=(~key as id, ~data as info, acc) =>
    Id.equal(Info.id_of(info), id)
      ? List.map(Inference.answers(map, id), ~f=answer(info)) @ acc : acc
  )
  |> List.sort(~compare=String.compare)
  |> (
    fun
    | [] => "-"
    | answers => String.concat(answers, ~sep=" ")
  );

let ordinary = (map: Statics.Map.t) =>
  marked(map)
  |> List.filter_map(~f=info => {
       let conflict =
         fun
         | Mark.InferenceConflict(_) => true
         /* All other marks come from ordinary checking. */
         | _ => false;
       let solutions = Inference.answers(map, Info.id_of(info));
       let marked = List.count(Info.marks_of(info), ~f=conflict);
       let failures =
         List.count(solutions, ~f=(a: Solver.answer) =>
           Option.is_some(a.conflict)
         );
       check(int, "each failed slot is marked at its site", failures, marked);
       Option.some_if(
         List.exists(Info.marks_of(info), ~f=Fn.non(conflict)),
         compact(Haz3lcore.ErrorPrint.term_string_of(info)),
       );
     })
  |> String.concat(~sep=" ");

let run = elab => {
  let v = Written.result(elab);
  Exp.is_fun(v) ? "fn" : show(v);
};

/* The actual arguments that the evaluator receives at a site. */
let inserted = elab => {
  let found = ref(Id.Map.empty);
  let rec args = (e: Exp.t) =>
    switch (e.term) {
    | TypAp(fn, arg) when ImplicitQuantification.is_implicit_typap(e) =>
      args(fn) @ TypDeferral.slots(arg)
    /* This stops at the original expression. */
    | _ => []
    };
  ignore(
    Exp.map_term(
      ~f_exp=
        (continue, e) => {
          if (ImplicitQuantification.is_implicit_typap(e)) {
            found := Id.Map.set(found^, ~key=Exp.rep_id(e), ~data=args(e));
          };
          continue(e);
        },
      elab,
    ),
  );
  found^;
};
let check_origins = (map, elab) => {
  let args = inserted(elab);
  Id.Map.iteri(map, ~f=(~key as id, ~data as info) =>
    if (Id.equal(Info.id_of(info), id)) {
      let inferred = Inference.answers(map, id);
      List.iter(
        inferred,
        ~f=(a: Solver.answer) => {
          let conflict =
            List.exists(
              Info.marks_of(info),
              ~f=
                fun
                | Mark.InferenceConflict(place, _) =>
                  Solver.equal_place(place, a.place)
                /* This law is specific to the originating mark. */
                | _ => false,
            );
          check(
            bool,
            "the answer and the mark agree",
            Option.is_some(a.conflict),
            conflict,
          );
          let ty =
            List.is_empty(TypWalk.hidden_in(a.ty))
              ? Solver.runtime(a.ty) : Typ.temp(Unknown(Internal));
          let ctx = Info.ctx_of(info);
          if (conflict) {
            check(
              bool,
              "conflicts stay unknown",
              true,
              Typ.is_unknown(ctx, ty),
            );
          };
          switch (a.place) {
          | Argument(i) =>
            let applied = Id.Map.find_exn(args, id);
            let arg = List.nth_exn(applied, i);
            check(
              bool,
              "elaborated argument",
              true,
              Typ.equal_up_to_aliases(
                Ctx.empty_post_elaboration,
                StaticsBase.embedded_typ(ctx, ty),
                arg,
              ),
            );
          | Written
          | Parameter
          | Expression
          | Element => ()
          };
        },
      );
    }
  );
};

/* The numbered programs specify the answers by occurrence. Read
   positions from the segment as in Written.shows_its_variables. */
let in_source_order = (segment, map) => {
  let positions =
    Haz3lcore.Segment.ids(segment)
    |> List.foldi(~init=Id.Map.empty, ~f=(n, m, id) =>
         Id.Map.set(m, ~key=id, ~data=n)
       );
  let sites =
    Id.Map.to_alist(map)
    |> List.filter_map(~f=((id, info)) =>
         if (Id.equal(Info.id_of(info), id)) {
           switch (Inference.answers(map, id)) {
           | [] => None
           | xs => Some((Id.Map.find_exn(positions, id), info, xs))
           };
         } else {
           None;
         }
       )
    |> List.sort(~compare=((i, _, _), (j, _, _)) => Int.compare(i, j));
  List.concat_map(sites, ~f=((_, info, xs)) =>
    List.map(xs, ~f=x => (info, x))
  );
};

/* Every argument in [None, None] and len([None, None]) mentions the
   same single open part, even under Option in the type argument to len. */
let shared_argument = sites => {
  let parts = (a: Solver.answer) => {
    let found = ref([]);
    ignore(
      Typ.replace_open(
        (id, path) => {
          found := [(id, path), ...found^];
          Typ.temp(Unknown(Internal));
        },
        a.ty,
      ),
    );
    List.dedup_and_sort(found^, ~compare=Poly.compare);
  };
  switch (List.map(sites, ~f=((_, x)) => parts(x))) {
  | [[p], ...rest] => List.for_all(rest, ~f=Poly.equal([p]))
  /* A gradual hole or several distinct parts would print the same. */
  | _ => false
  };
};

let table_answers = (number, segment, map) => {
  let sites = in_source_order(segment, map);
  if (String.equal(number, "33") || String.equal(number, "34")) {
    check(bool, "one shared open argument", true, shared_argument(sites));
  };
  switch (sites) {
  | [] => "-"
  | [_, ..._] =>
    List.map(sites, ~f=((info, a)) => answer(info, a))
    |> String.concat(~sep=" ")
  };
};

let row = (~ordered, (number, src, want, errors, result)) =>
  test_case(
    number ++ " " ++ src,
    `Quick,
    () => {
      let (exp, segment) = AtOnce.exp_and_segment(src);
      let (map, elab) = checked(exp);
      check_origins(map, elab);
      let expected = want ++ " | " ++ errors ++ " | " ++ result;
      let found =
        ordered ? table_answers(number, segment, map) : answers(map);
      let got = found ++ " | " ++ ordinary(map) ++ " | " ++ run(elab);
      Option.iter(Stdlib.Sys.getenv_opt("VERDICTS"), ~f=file =>
        Out_channel.with_file(~append=true, file, ~f=ch =>
          Printf.fprintf(
            ch,
            "%s\t%s\t%s\t%s\t%s\n",
            number,
            expected,
            got,
            show(~explicit=true, elab),
            String.concat(messages(map), ~sep=" "),
          )
        )
      );
      check(string, src, expected, got);
    },
  );

/* Written.gen_typ and gen_exp already vary aliases, tuples, options,
   lists and the values at a requested type. Add repeated demands for one
   argument (including an expected result) and permutations of those uses. */
type demands = {
  types: list(string),
  values: list(string),
};
let generate_demands = (~arguments=false, ()) => {
  let gen = rs => {
    open Written;
    let draw = () =>
      gen_typ(~aliases="lib.", ~first_order=true, [], 4, rs) |> expand;
    let first = draw();
    let ts = List.init(3, ~f=i => i == 0 || Gen.bool(rs) ? first : draw());
    let value = t => {
      let e = gen_exp(~arguments, ~ill=false, ref(0), empty_env, 1, t, rs);
      "(" ++ e.implicit ++ " : " ++ print(t) ++ ")";
    };
    {
      types: List.map(ts, ~f=print),
      values: List.map(ts, ~f=value),
    };
  };
  QCheck.make(gen, ~print=d => String.concat(d.values, ~sep=", "));
};

let demands = generate_demands();

let joined_owners = (~owners, ~flip, ~by_case) => {
  open Test_ModuleBranches;
  let kinds = List.map(owners, ~f=_ => Module) @ [Listed];
  let from = Of(Inside("X"));
  let left = Parts(List.map(kinds, ~f=_ => from));
  let right = Parts(List.map(owners, ~f=x => Of(Inside(x))) @ [Empty]);
  let branches = flip ? [right, left] : [left, right];
  let text = i =>
    branch_text(
      ~moved_out=[],
      {
        form: Tuple,
        kinds,
        branches,
      },
      List.nth_exn(branches, i),
    );
  let how =
    by_case ? Case([Branch(0), Branch(1)]) : If(Branch(0), Branch(1));
  let many =
    List.length(List.dedup_and_sort(owners, ~compare=String.compare)) > 1;
  /* Returning a precise private type through a tuple can itself be
     an escape. Observe single answers at the join inside the scope. */
  let bind = many ? "fun (i : Int) -> " : "let i = 0 in ";
  signature ++ bind ++ grouped(text, how);
};
let owners =
  QCheck.make(
    ~print=fst,
    rs => {
      open QCheck.Gen;
      let names = List.init(int_bound(3, rs), ~f=_ => bool(rs) ? "Y" : "Z");
      let code =
        joined_owners(~owners=names, ~flip=bool(rs), ~by_case=bool(rs));
      (code, List.dedup_and_sort(names, ~compare=String.compare));
    },
  );

let holes = QuickAndSlow.aim("inference holes");
let conflicts = QuickAndSlow.aim("conflicting holes");
let observe = src => {
  /* The demands above are expanded. None of these programs needs to
     check the generator's sample module at each observation. */
  let exp = AtOnce.exp(src);
  let (map, elab) = checked(exp);
  let top = Option.value_exn(Statics.Map.lookup_exp(Exp.rep_id(exp), map));
  (map, elab, top);
};
let solutions = (map: Statics.Map.t) =>
  Id.Map.to_alist(map)
  |> List.concat_map(~f=((site, info)) =>
       Id.equal(site, Info.id_of(info)) ? Inference.answers(map, site) : []
     );

let visible_types = (m, a: Solver.answer) => {
  let ctx = Info.ctx_of(Id.Map.find_exn(m, a.site));
  (
    switch (a.conflict) {
    | Some(Disagreement) => Lazy.force(a.choices)
    | None => Solver.hidden(a) ? [] : [a.ty]
    /* A cycle or an escape cannot realize an owner. */
    | Some(_) => []
    }
  )
  |> List.map(~f=spell(ctx));
};

/* All returned owners of X and only those are the solutions
   at the empty list. With none, the sole solution is hidden. */
let owners_of_empty_list = ((src, names)) => {
  let (m, elab, _) = observe(src);
  check_origins(m, elab);
  let elements =
    List.filter(solutions(m), ~f=(a: Solver.answer) =>
      Solver.equal_place(a.place, Element)
    );
  let want = List.map(names, ~f=x => x ++ ".T");
  switch (elements) {
  | [a]
      when
        Bool.equal(List.length(want) > 1, Option.is_some(a.conflict))
        && Bool.equal(List.is_empty(want), Solver.hidden(a))
        && List.equal(String.equal, want, visible_types(m, a))
        && !List.is_empty(Lazy.force(a.sources))
        && String.is_empty(ordinary(m)) =>
    true
  /* Every draw contains exactly one []. Report missing and extra answers too. */
  | _ =>
    QCheck.Test.fail_reportf(
      "%s gave %s: %s",
      src,
      answers(m),
      String.concat(messages(m), ~sep=", "),
    )
  };
};

/* Neither form of None can receive X.T here. Both have that
   hidden solution and the same elaboration up to inserted syntax. */
let hidden_option = () => {
  let check_one = suffix => {
    let src =
      Test_ModuleHoles.s0
      ++ "case (if true then "
      ++ Test_ModuleHoles.hides("X", "Some@<X.T>(X.x)")
      ++ " else None"
      ++ suffix
      ++ ") | Some(_) => 1 | None => 0 end";
    let (m, elab, _) as seen = observe(src);
    check_origins(m, elab);
    check(list(string), src, [], messages(m));
    check(
      int,
      "one hidden solution",
      1,
      List.count(solutions(m), ~f=Solver.hidden),
    );
    seen;
  };
  (check_one(""), check_one("@<?>"));
};
let pick = (arg, d) =>
  "let pick : (a,a,a) -> a = fun (x,_,_) -> x in pick"
  ++ arg
  ++ "("
  ++ String.concat(d.values, ~sep=", ")
  ++ ")";

let at_use = (map: Statics.Map.t) =>
  solutions(map)
  |> List.filter(~f=(a: Solver.answer) =>
       switch (a.place) {
       | Written => true
       | Argument(_) =>
         switch (Id.Map.find(map, a.site)) {
         | Some(InfoExp({ user_term: { term: Var("pick"), _ }, _ })) =>
           true
         /* Other calls generated as part of a value have their own arguments. */
         | _ => false
         }
       | Element
       | Parameter
       | Expression => false
       }
     );

let same_observations = ((m, x, a: Info.exp), (n, y, b: Info.exp)) =>
  Typ.equal_up_to_aliases(a.typ_ctx, a.syn_ty, b.syn_ty)
  && Typ.equal_up_to_aliases(a.typ_ctx, a.elab_syn_ty, b.elab_syn_ty)
  && String.equal(ordinary(m), ordinary(n))
  && String.equal(show(~explicit=true, x), show(~explicit=true, y))
  && Written.same_result(Written.result(x), Written.result(y));

/* Writing out the unique inferred argument preserves what is checked and run. */
let acceptance = d => {
  let v = List.hd_exn(d.values);
  let same = {
    ...d,
    values: [v, v, v],
  };
  let (map, _, _) as before = observe(pick("", same));
  switch (at_use(map)) {
  | [a] when Option.is_none(a.conflict) && !Typ.is_open(a.ty) =>
    let ty = spell(Written.ctx, a.ty);
    let (m, _, _) as after = observe(pick("@<" ++ ty ++ ">", same));
    List.is_empty(messages(map))
    && List.is_empty(messages(m))
    && same_observations(before, after);
  | _ => QCheck.Test.fail_reportf("no unique answer: %s", answers(map))
  };
};

/* Writing the type argument of a constructor preserves its own cast. */
let constructor_instance = d => {
  let t = List.hd_exn(d.types);
  let at = (name, ty) => {
    let use = arg => observe("(" ++ name ++ arg ++ " : " ++ ty ++ ")");
    let (m, elab, _) as inferred = use("");
    let (n, _, _) as written = use("@<" ++ t ++ ">");
    let applied = ref(false);
    Test_Statics_Prelude.iter_exp(
      e =>
        if (Test_Statics_ParameterizedTypes.is_typ_ap_of_constructor(name, e)) {
          applied := true;
        },
      elab,
    );
    List.is_empty(messages(m))
    && List.is_empty(messages(n))
    && applied^
    && same_observations(inferred, written);
  };
  let result = "Option(" ++ t ++ ")";
  at("None", result) && at("Some", t ++ " -> " ++ result);
};

/* Keep both the multi-binder and nested forms of a fully written
   application. Constructor uses inside the arguments are written too. */
let explicit_programs = {
  let gen = rs => {
    let d = QCheck.gen(generate_demands(~arguments=true, ()), rs);
    let nested = QCheck.Gen.bool(rs);
    let poly = nested ? "poly a -> poly b" : "poly a,b";
    let binder = nested ? "typfun a -> typfun b" : "typfun a,b";
    let name = QCheck.Gen.bool(rs) ? "(pair)" : "pair";
    let args =
      String.concat(~sep=nested ? ">@<" : ",", List.take(d.types, 2));
    let values =
      "(" ++ String.concat(~sep=",", List.take(d.values, 2)) ++ ")";
    let source =
      "let pair : "
      ++ poly
      ++ " -> (a,b) -> (a,b) = "
      ++ binder
      ++ " -> fun (x:a,y:b) -> (x,y) in "
      ++ name
      ++ "@<"
      ++ args
      ++ ">"
      ++ values;
    (source, values);
  };
  QCheck.make(~print=fst, gen);
};

/* Fully explicit programs acquire neither binders nor arguments, and
   the written application returns the two supplied values. */
let fully_explicit = ((source, values)) => {
  let (m, e, top) = observe(source);
  let (v, pair, expected) = observe(values);
  List.is_empty(messages(m))
  && List.is_empty(messages(v))
  && String.equal(answers(m), "-")
  && !Written.inserts(e)
  && Id.Map.is_empty(inserted(e))
  && Typ.equal_up_to_aliases(top.typ_ctx, top.syn_ty, expected.syn_ty)
  && Written.same_result(Written.result(e), Written.result(pair));
};

let same_answer = (a: Solver.answer, b: Solver.answer) =>
  Poly.equal(a.conflict, b.conflict)
  && Typ.equal_up_to_aliases(Written.ctx, a.ty, b.ty)
  && List.equal(
       Typ.equal_up_to_aliases(Written.ctx),
       Lazy.force(a.choices),
       Lazy.force(b.choices),
     );

/* Deleting a different field leaves the evidence at the matched
   one intact, and causes an ordinary error on the argument. */
let sibling_evidence = d => {
  let call = rest => {
    let src =
      "let pick : {let x:a;let y:Int} -> a = fun m -> m.x in let p = {let x="
      ++ List.hd_exn(d.values)
      ++ rest
      ++ "} in pick(p)";
    let (m, _, _) = observe(src);
    (at_use(m), ordinary(m));
  };
  switch (call("; let y=0"), call("")) {
  | (([a], ""), ([b], "p")) =>
    !Typ.is_unknown(Written.ctx, a.ty)
    && Option.is_none(a.conflict)
    && same_answer(a, b)
  /* Both programs have one use of pick. Only the second is ill-typed. */
  | _ => false
  };
};

/* An implementation's private abbreviation and a type family using
   it can supply a public type. The suggestion itself must stand alone. */
let member_scope = d => {
  let value = List.hd_exn(d.values);
  let pair = "(" ++ value ++ "," ++ value ++ ")";
  let src =
    "module M : {type Box(a) = (a,a); let x : ?} = {type H = "
    ++ List.hd_exn(d.types)
    ++ "; type Box(a) = (a,a); let x : Box(H) = "
    ++ pair
    ++ "} in M.x";
  let (m, _, _) = observe(src);
  let (_, _, expected) = observe(pair);
  switch (at_use(m)) {
  | [a] =>
    List.is_empty(messages(m))
    && !Typ.needs_owner(a.ty)
    && Typ.equal_up_to_aliases(Written.ctx, a.ty, expected.elab_syn_ty)
  /* The only inference site considered here is x's annotation. */
  | _ => false
  };
};

/* Omission and a written hole have the same answer, marks, elaboration and result. */
let omission = d => {
  let (m, _, _) as left = observe(pick("", d));
  let (n, _, _) as right = observe(pick("@<?>", d));
  switch (at_use(m), at_use(n)) {
  | ([a], [b]) =>
    QuickAndSlow.reach(holes);
    if (Option.is_some(a.conflict)) {
      QuickAndSlow.reach(conflicts);
    };
    same_answer(a, b) && same_observations(left, right);
  | _ =>
    QCheck.Test.fail_reportf(
      "missing argument: %s vs %s",
      answers(m),
      answers(n),
    )
  };
};

let uses = (name, types) =>
  "("
  ++ String.concat(
       List.map(types, ~f=t => "(" ++ name ++ " : " ++ t ++ ")"),
       ~sep=", ",
     )
  ++ ")";

/* Reordering demands preserves the answer and the menu order. */
let permutation = d => {
  let inspect = ts => {
    let (m, _, _) = observe("fun (x : ?) -> " ++ uses("x", ts));
    (answers(m), Written.marks(m));
  };
  /* A draw like A,B,A is its own reverse. Put equal uses together
     so that any two different demands change order. */
  let types = List.sort(d.types, ~compare=String.compare);
  let a = inspect(types);
  !String.equal(fst(a), "-") && Poly.equal(a, inspect(List.rev(types)));
};

/* In x=[y], y=[x], each side keeps its own demand and the
   list of the other's demand, whichever side we ask about first. */
let mutual_cycle = d => {
  let t = List.hd_exn(d.types);
  let side = "(x : (" ++ t ++ ",Int))";
  let uses = [side, "(y : String)", "x :: y", "y :: x"];
  let inspect = uses => {
    let text =
      "fun ((x,y) : (?,?)) -> (" ++ String.concat(uses, ~sep=",") ++ ")";
    let (exp, segment) = AtOnce.exp_and_segment(text);
    let (m, _) = checked(exp);
    let sites = in_source_order(segment, m);
    let slots = List.map(sites, ~f=snd);
    let both = (a: Solver.answer) =>
      Poly.equal(a.conflict, Some(Cycle))
      && List.length(Lazy.force(a.choices)) == 2;
    if (List.length(slots) != 2 || !List.for_all(slots, ~f=both)) {
      QCheck.Test.fail_reportf("%s gave %s", text, answers(m));
    };
    (
      List.map(sites, ~f=((info, a)) => answer(info, a)),
      Written.marks(m),
    );
  };
  Poly.equal(inspect(uses), inspect(List.rev(uses)));
};

/* Reversing the uses of a cyclic variable preserves its error
   and the alternative supplied by an independent use. */
let growing_cycle = d => {
  let ann = "(x : T((" ++ List.hd_exn(d.types) ++ ")))";
  let inspect = (a, b) => {
    let src = "type T(a) = [T([a])] in fun (x:?) -> (" ++ a ++ "," ++ b ++ ")";
    let (m, _, _) = observe(src);
    switch (at_use(m)) {
    | [{ conflict: Some(Cycle), choices, _ }]
        when List.length(Lazy.force(choices)) == 1 => (
        answers(m),
        ordinary(m),
      )
    /* The annotation on x is the only site. */
    | _ => QCheck.Test.fail_reportf("%s gave %s", src, answers(m))
    };
  };
  Poly.equal(inspect(ann, "x :: x"), inspect("x :: x", ann));
};

let both_sources = (a: Solver.answer) =>
  Lazy.force(a.sources)
  |> List.map(~f=(s: Typ.source) => s.id)
  |> List.dedup_and_sort(~compare=Id.compare)
  |> List.length
  |> Int.equal(2);

/* Equal abbreviations resolve every field and both uses contribute
   to the answer for the second slot, in either order. */
let aliased_fields = d => {
  let first = List.hd_exn(d.types);
  let second = List.last_exn(d.types);
  let prefix =
    "type T0 = " ++ second ++ " in type T1 = " ++ second ++ " in fun (x: ?)->";
  let fields = ["(?,T0)", "(?,T1)", "(" ++ first ++ ",?)"];
  let (_, _, expected) =
    observe("fun (x:(" ++ first ++ "," ++ second ++ ")) -> (x,x,x)");
  let all = (types, second_slot) => {
    let (exp, segment) = AtOnce.exp_and_segment(prefix ++ uses("x", types));
    let (m, _) = checked(exp);
    let actual =
      Option.value_exn(Statics.Map.lookup_exp(Exp.rep_id(exp), m));
    let holes = List.map(in_source_order(segment, m), ~f=snd);
    List.length(holes) == 4
    && List.is_empty(messages(m))
    && both_sources(List.nth_exn(holes, second_slot))
    && List.for_all(holes, ~f=(a: Solver.answer) =>
         !Typ.has_unknown(a.ty) && !List.is_empty(Lazy.force(a.sources))
       )
    && Typ.equal_up_to_aliases(
         Written.ctx,
         actual.elab_syn_ty,
         expected.elab_syn_ty,
       );
  };
  all(fields, 3) && all(List.rev(fields), 1);
};

let field_answers = types => {
  let (exp, segment) =
    AtOnce.exp_and_segment("fun (x: ?) -> " ++ uses("x", types));
  let (m, _) = checked(exp);
  let sites = in_source_order(segment, m);
  switch (sites) {
  | [(_, root), ...fields] when List.length(fields) == List.length(types) => (
      root,
      List.map(fields, ~f=snd),
    )
  /* Each use introduces one field, in addition to the parameter. */
  | _ => QCheck.Test.fail_report(answers(m))
  };
};

/* A type such as Option(Bool) needs its checked family application. */
let expected_field = t => expected_typ(parse_typ(t));

/* Repeating a field never deprives a later occurrence of its answer. */
let each_field = d => {
  let t = List.hd_exn(d.types);
  let ty = expected_field(t);
  let tuple = s =>
    "(" ++ String.concat(List.init(51, ~f=_ => s), ~sep=",") ++ ")";
  let source = "fun (x:" ++ tuple("?") ++ ") -> (x:" ++ tuple(t) ++ ")";
  let (program, _) = AtOnce.exp_and_segment(source);
  let (m, _) = checked(program);
  let slots = solutions(m);
  List.length(slots) == 51
  && List.is_empty(messages(m))
  && List.for_all(slots, ~f=(a: Solver.answer) =>
       Solver.equal_place(a.place, Written)
       && Typ.equal_up_to_aliases(Written.ctx, ty, a.ty)
       && !List.is_empty(Lazy.force(a.sources))
     );
};

/* Opposite fields give two choices to each other, including when
   they differ only outside the open part. */
let opposite_fields = d => {
  let t = "(" ++ List.hd_exn(d.types) ++ ",Int)";
  let fields = [
    "(?," ++ t ++ ")",
    "(?,String)",
    "(" ++ t ++ ",?)",
    "(String,?)",
  ];
  let disagrees = (a: Solver.answer, n) =>
    Poly.equal(a.conflict, Some(Disagreement))
    && List.length(Lazy.force(a.choices)) == n;
  let choices = List.map([t, "String"], ~f=expected_field);
  let inspect = types => {
    let (root, slots) = field_answers(types);
    disagrees(root, 4)
    && List.for_all(slots, ~f=a =>
         disagrees(a, 2)
         && both_sources(a)
         && List.for_all(choices, ~f=ty =>
              List.mem(
                Lazy.force(a.choices),
                ty,
                ~equal=Typ.equal_up_to_aliases(Written.ctx),
              )
            )
       );
  };
  inspect(fields)
  && inspect(List.rev(fields))
  && inspect(List.rev_map(fields, ~f=t => "[" ++ t ++ "] -> Int"));
};

/* Distinct fixed labels separate evidence. Only the two matching
   fields supply one another, also below a positional pair. */
let named_fields = d => {
  let t = "(" ++ List.hd_exn(d.types) ++ ",Int)";
  let fields = [
    "(f=?,Int)",
    "(g=?,Int)",
    "(f=" ++ t ++ ",?)",
    "(g=String,?)",
  ];
  let expected = List.map([t, "String", "Int", "Int"], ~f=expected_field);
  let filled = (types, expected) => {
    let (root, slots) = field_answers(types);
    Poly.equal(root.conflict, Some(Disagreement))
    && List.length(Lazy.force(root.choices)) == 2
    && List.for_all2_exn(slots, expected, ~f=(a: Solver.answer, wanted) =>
         Typ.equal_up_to_aliases(Written.ctx, a.ty, wanted)
         && Option.is_none(a.conflict)
         && !List.is_empty(Lazy.force(a.sources))
       );
  };
  filled(fields, expected)
  && filled(
       List.rev_map(fields, ~f=t => "(" ++ t ++ ",Int)"),
       List.rev(expected),
     )
  && filled(List.map(fields, ~f=t => "Int -> [" ++ t ++ "]"), expected);
};

/* The type, elaboration and marks of a function are independent of its clients. */
let callers = d => {
  let source = "let f = fun (x : ?) -> " ++ uses("x", d.types) ++ " in ";
  let definition = body => {
    let (m, _, _) = observe(source ++ body);
    let binding =
      Id.Map.data(m)
      |> List.find_map(
           ~f=
             fun
             | Info.InfoExp({ user_term: { term: Fun(_), _ }, _ } as i) =>
               Some(i)
             /* There is only one function in this generated program. */
             | _ => None,
         )
      |> Option.value_exn;
    let scope =
      Test_Exp.ids_of_exp(binding.user_term)
      |> List.fold(~init=Id.Map.empty, ~f=(acc, id) =>
           switch (Id.Map.find(m, id)) {
           | None => acc
           | Some(info) => Id.Map.set(acc, ~key=id, ~data=info)
           }
         );
    (
      spell(binding.ctx, binding.elab_syn_ty),
      show(~explicit=true, binding.elab_term),
      answers(scope),
      Written.marks(scope),
    );
  };
  Poly.equal(definition("()"), definition("f(1)"));
};

/* A call cannot tell the function what its captured parameter was. */
let captured_callers = d => {
  let source = "fun x -> let f = fun () -> x in ";
  let answer = body => {
    let (m, _, _) = observe(source ++ body);
    (answers(m), ordinary(m));
  };
  let (before, uncalled) = answer("()");
  let (after, called) = answer(uses("f()", d.types));
  String.equal(before, "p=?")
  && String.equal(before, after)
  && String.is_empty(uncalled)
  && String.is_empty(called);
};

/* A use later in the enclosing function gives the same evidence
   inside the definition as writing the captured parameter's type. */
let captured_argument = d => {
  let ty = List.hd_exn(d.types);
  let check = body => {
    let src =
      "let pick : a -> a = fun z -> z in " ++ body ++ " in (x : " ++ ty ++ ")";
    let (m, _, _) = observe(src);
    (at_use(m), ordinary(m));
  };
  let known = "fun (x : " ++ ty ++ ") -> let f = fun () -> pick(x)";
  let later = "fun x -> let bridge = fun y -> let f = fun () -> pick(y) in [x,y]";
  switch (check(known), check(later)) {
  | (([a], ""), ([b], "")) =>
    !Typ.is_unknown(Written.ctx, a.ty)
    && Option.is_none(a.conflict)
    && same_answer(a, b)
  /* Both bodies need one application and no errors. */
  | _ => false
  };
};

/* Replacing a polymorphic definition by an expression hole adds no error. */
let replacement = d => {
  let source = def => {
    let types = List.map(d.types, ~f=t => "Option(" ++ t ++ ")");
    "fun () -> let n = "
    ++ def
    ++ " in let g = fun () -> "
    ++ uses("n", List.take(types, 2))
    ++ " in (n, g(), "
    ++ uses("n", List.drop(types, 2))
    ++ ")";
  };
  let errors = def => {
    let (m, _, _) = observe(source(def));
    messages(m);
  };
  List.is_empty(errors("None")) && List.is_empty(errors("?"));
};

/* Use a definition directly and under a type application or a
   selection. Vary which occurrence is first and which is wrapped. */
let mixed_uses = {
  let gen = rs => {
    module Gen = QCheck.Gen;
    let d = QCheck.gen(demands, rs);
    let name = Gen.bool(rs) ? "(n)" : "n";
    let (def, use, head) =
      if (Gen.bool(rs)) {
        (
          "None",
          "(n : Option(" ++ List.hd_exn(d.types) ++ "))",
          name ++ "@<" ++ List.nth_exn(d.types, 1) ++ ">",
        );
      } else {
        let a = List.hd_exn(d.values);
        let b = List.nth_exn(d.values, 1);
        let label = Gen.bool(rs) ? ".a" : ".b";
        (
          "(a=" ++ a ++ ",b=" ++ b ++ ")",
          "[n,(" ++ a ++ "," ++ b ++ ")]",
          name ++ label,
        );
      };
    let (x, y) = Gen.bool(rs) ? (head, use) : (use, head);
    (def, "(" ++ x ++ "," ++ y ++ ")");
  };
  QCheck.make(gen, ~print=((def, body)) =>
    "let n=" ++ def ++ " in " ++ body
  );
};

/* Replacing the definition keeps every use free of errors, including
   the head of an explicit type application or a projection. */
let replacing_mixed = ((def, body)) => {
  let succeeds = term => {
    let (m, _, _) = observe("fun () -> let n=" ++ term ++ " in " ++ body);
    switch (messages(m)) {
    | [] => true
    | errors =>
      QCheck.Test.fail_reportf(
        "%s: %s",
        term,
        String.concat(errors, ~sep=", "),
      )
    };
  };
  succeeds(def) && succeeds("?");
};

/* Replacing a polymorphic definition preserves the common product
   head even when its instances recur by different names. */
let recursive_instances = d => {
  let check = def => {
    let src =
      "type F(a) = (a,F(a)) in type T = (Int,T) in type S = (Bool,S) in type R = ("
      ++ List.hd_exn(d.types)
      ++ ",R) in fun () -> let x = "
      ++ def
      ++ " in "
      ++ uses("x", ["T", "S", "R"]);
    let (m, _, _) = observe(src);
    switch (messages(m)) {
    | [] => answers(m)
    | errors =>
      QCheck.Test.fail_reportf(
        "%s\n%s",
        src,
        String.concat(errors, ~sep="\n"),
      )
    };
  };
  ignore(check("typfun a -> (? : F(a))"));
  String.equal(check("?"), "e=((?),(?))");
};

let law = (~quick=2, ~aims=[], name, holds) =>
  QuickAndSlow.law(~quick, ~count=100, ~aims, name, demands, holds);
let replacements = QuickAndSlow.aim("definitions replaced");
let definitions =
  QCheck.make(
    Programs.gen_typed({
      ...Programs.running,
      unknowns: false,
      size: 2,
    }),
    ~print=(p: Programs.typed) =>
    p.types ++ p.value ++ " : " ++ p.typ
  );

/* Replacing a well-typed let definition adds no error. The generated
   types have inhabitants, excluding the bare variable exception. */
let replace_definition = (p: Programs.typed) => {
  let check = def => {
    let src =
      p.types
      ++ "fun () -> let candidate = "
      ++ def
      ++ " in ((candidate : "
      ++ p.typ
      ++ "), (candidate : "
      ++ p.typ
      ++ "))";
    let (m, _) = checked(Programs.parse(src));
    switch (messages(m)) {
    | [] => true
    | errors =>
      QCheck.Test.fail_reportf(
        "%s\n%s",
        src,
        String.concat(errors, ~sep="\n"),
      )
    };
  };
  let original = check("(" ++ p.value ++ " : " ++ p.typ ++ ")");
  QuickAndSlow.reach(replacements);
  original && check("?");
};

let id = "let id : a -> a = fun x -> x in ";
let call_chains = {
  let gen = rs => {
    let d = QCheck.gen(generate_demands(~arguments=true, ()), rs);
    let n = 8 + QCheck.Gen.int_bound(4, rs);
    let pair = QCheck.Gen.bool(rs);
    let def = pair ? "let id : (a,Int) -> a = fun (v,_) -> v in " : id;
    let name = () => QCheck.Gen.bool(rs) ? "(id)" : "id";
    let call = v =>
      (QCheck.Gen.bool(rs) ? "@<?>" : "") ++ "(" ++ v ++ (pair ? ",0)" : ")");
    let value = List.hd_exn(d.values);
    let first = name() ++ call(name());
    let rest =
      String.concat(List.init(n - 1, ~f=_ => call(name()))) ++ call(value);
    let calls =
      QCheck.Gen.bool(rs)
        ? "(fun () -> let f = " ++ first ++ " in f" ++ rest ++ ")()"
        : first ++ rest;
    (n + 1, def ++ calls, value);
  };
  QCheck.make(gen, ~print=((_, text, _)) => text);
};

/* Each polymorphic result can be applied again. All of its slots
   are filled and evaluating the chain returns the final argument. */
let call_results = ((n, calls, value)) => {
  let (m, e, top) = observe(calls);
  let (v, last, expected) = observe(value);
  let slots = solutions(m);
  List.is_empty(messages(m))
  && List.is_empty(messages(v))
  && List.length(slots) == n
  && List.for_all(slots, ~f=(a: Solver.answer) =>
       Option.is_none(a.conflict) && !Typ.is_open(a.ty)
     )
  && Typ.equal_up_to_aliases(top.typ_ctx, top.syn_ty, expected.syn_ty)
  && Written.same_result(Written.result(e), Written.result(last));
};

let ap = "let ap : (a -> b, a) -> b = fun (f, x) -> f(x) in ";
let mk = "let mk : a -> [b] = fun _ -> [] in ";

/* What a program without errors is. */
let pair = "let pair : (a,a) -> [a] = fun (x,y) -> [x,y] in ";
let extra = [
  (
    "instances of a signature preserve the sibling reference",
    "fun () -> let x = ? in ((x:{type T;let x:T;let y:Int}),(x:{type T;let x:T;let y:Bool}))",
    "e={typeT;letx:T;lety:?}",
    "",
    "fn",
  ),
  (
    "cons requires a list even under a failed cast",
    "fun () -> ((1 :: ?) : Int)",
    "e!Int/[Int]",
    "1::?",
    "fn",
  ),
  (
    "linked element below another list",
    "fun (x : ?) -> type T = [?] in ((x : [T]), (x : [[Int]]))",
    "t=Int t=[[Int]]",
    "",
    "fn",
  ),
  (
    "linked element under an alias",
    "fun (x : ?) -> type T = [?] in ((x : T), (x : [Int]))",
    "t=Int t=[Int]",
    "",
    "fn",
  ),
  (
    "linked element in a sibling scope",
    "fun (x : ?) -> ((x : [Int]), (type T = [?] in (x : T)))",
    "t=Int t=[Int]",
    "",
    "fn",
  ),
  (
    "open field beside literal",
    "let x : (?, a=Bool) = ((true, true) : ?) in x",
    "t=(Bool,a=Bool) t=Bool",
    "",
    "(true,a=true)",
  ),
  (
    "open field beside fix",
    "let x : (a=?, Bool) = fix (p0, a=p1) -> ((true, a=true) : ?) in snd(x)",
    "t=(a=Bool,Bool) t=Bool",
    "",
    "true",
  ),
  ("in scope name", "type Z = Int in (None : Option(Z))", "a=Z", "", "None"),
  (
    "written at name",
    "type Z = Int in (None@<?> : Option(Z))",
    "t=Z",
    "",
    "None",
  ),
  (
    "independent open use",
    "fun () -> let n = ? in (n, (n : Option(Int)), (n : Option(Bool)))",
    "e=Option(?)",
    "",
    "fn",
  ),
  (
    "alias disagreement",
    "type Z = Int in fun (x : ?) -> ((x : Z), (x : Int), (x : String))",
    "t!Int/String",
    "",
    "fn",
  ),
  (
    "reversed alias disagreement",
    "type Z = Int in fun (x : ?) -> ((x : String), (x : Int), (x : Z))",
    "t!Int/String",
    "",
    "fn",
  ),
  (
    "independent open part",
    "fun () -> let n = ? in ((n : [Option(Int)]), (n : [?]), (n : [Option(Bool)]))",
    "e=[Option(?)] t=?",
    "",
    "fn",
  ),
  ("type function", "typfun a -> let x = ? in x + 1", "e=Int", "", "fn"),
  (
    "permuted binders",
    "let g : poly a,b -> (a,b) -> ? = typfun b,a -> fun (x,y) -> (y,x) in g(1,true)",
    "a=Int b=Bool t=(b,a)",
    "",
    "(true,1)",
  ),
  (
    "nested instances",
    "fun () -> let n = ? in let g = fun () -> (n : Option(Int)) in (g(), (n : Option(Bool)))",
    "e=Option(?)",
    "",
    "fn",
  ),
  (
    "captured calls",
    "fun () -> let f = ? in let g = fun () -> f(1)+1 in (f(true) ++ \"\",g())",
    "e=?->?",
    "",
    "fn",
  ),
  (
    "two named clients",
    "fun () -> let f = ? in let g = fun () -> f(1)+1 in let h = fun () -> !f(true) in (g(),h())",
    "e=?->?",
    "",
    "fn",
  ),
  (
    "implicit binder in scope",
    "let g : a -> ? = fun x -> x in g(2)",
    "a=Int t=a",
    "",
    "2",
  ),
  (
    "explicit binder in scope",
    "let g : poly a -> a -> ? = typfun a -> fun x -> x in g(2)",
    "a=Int t=a",
    "",
    "2",
  ),
  (
    "lifted binder in scope",
    "let g : (l=a -> ?) = fun x -> x in g@<Int>.l(2)",
    "t=a",
    "",
    "2",
  ),
  (
    "module signature",
    "module A : { type T = ?; let start : T } = { type T = Int; let start = 0 } in A.start",
    "t=Int",
    "",
    "0",
  ),
  (
    "named signature",
    "type C = { type T = ?; let start : T } in module A : C = { type T = Int; let start = 0 } in A.start",
    "t=Int",
    "",
    "0",
  ),
  (
    "signature functions",
    "type C = { type T = ?; let start : T; let next : T -> T; let read : T -> Int } in module A : C = { type T = Int; let start = 0; let next(n)=n+1; let read(n)=n } in A.read(A.next(A.start))",
    "t=Int",
    "",
    "1",
  ),
  /* Older error cases from 458027fc97. A later expected result now
     contributes evidence in exactly the same way as an argument. */
  (
    "nested pair",
    id ++ pair ++ "pair(id(1),true)",
    "a!Bool/Int a!Bool/Int",
    "",
    "[1,true]",
  ),
  (
    "recursive caller",
    id
    ++ "let g = fun n -> if n < 1 then id(1) else g(n - 1) in let b : Bool = g(1) in b",
    "a=Int p=Int",
    "g(1)",
    "1",
  ),
  (
    "list pattern",
    id ++ {|case id([1]) | x :: _ => id(x) ++ "a" | [] => "" end|},
    "a!Int/String a![Int]/[String]",
    "",
    {|1++"a"|},
  ),
  (
    "constructor case",
    id
    ++ "let f = fun (o : Option(Int)) -> (case id(o) | Some(x) => [id(x)] | None => [] end) in let s : [String] = f(None) in s",
    "a=Int a=Int a=Option(Int) l=Int",
    "f(None)",
    "[]",
  ),
  (
    "case demand",
    id
    ++ pair
    ++ "let o : Option(Int) = Some(1) in case id(o) | Some(h) => pair(h,true) | None => [] end",
    "a!Bool/Int a!Option(Bool)/Option(Int) a=Int l!Bool/Int",
    "",
    "[1,true]",
  ),
  (
    "through module",
    id
    ++ ap
    ++ {|ap(fun x -> (module M = {let v=x} in let y=id(M.v) in y ++ "a"),3)|},
    "a!Int/String a!Int/String b=String",
    "",
    {|3++"a"|},
  ),
  (
    "no generalization",
    "let f = fun x -> x in f@<Int>(1)",
    "p=?",
    "f",
    "^^fold((funx->x))@<Int>(1)",
  ),
  (
    "ascribed result",
    id ++ "let b : Bool = id(1) in b",
    "a!Bool/Int",
    "",
    "1",
  ),
  ("failed join left", "fun (x:?) -> [x,1,true]", "t=?", "[x,1,true]", "fn"),
  ("failed join right", "fun (x:?) -> [1,true,x]", "t=?", "[1,true,x]", "fn"),
  (
    "alias site",
    "fun () -> type A = ? in fun (x:A) -> x + 1",
    "t=Int",
    "",
    "fn",
  ),
  (
    "named tuple field",
    "type Id(a) = a in type F0(b) = (?, b=b) in let x : Id(F0(Bool)) = (true, b=true) in x",
    "t=Bool",
    "",
    "(true,b=true)",
  ),
  (
    "two aliases",
    "fun () -> type A = ? in type B = ? in fun (x:A,y:B) -> (x+1,!y)",
    "t=Bool t=Int",
    "",
    "fn",
  ),
  (
    "named alias under list",
    "fun () -> type A = [?] in let l:A=[true] in l",
    "t=Bool",
    "",
    "fn",
  ),
  (
    "pair of tuple demands",
    "let id : a -> a = fun x -> x in let pair : (a,a) -> [a] = fun (x,y) -> [x,y] in pair((1,2),(id(true),3))",
    "a!((Bool),Int)/((Int),Int) a!Bool/Int",
    "",
    "[(1,2),(true,3)]",
  ),
  (
    "field beside conditional",
    "let id : a -> a = fun x -> x in let p=(a=1,b=2) in let w=(a=p) in id@<[(a=(a=Int,b=Int))]>([(if true then p else p),w])",
    "-",
    "p p",
    "[(a=1,b=2),(a=(a=1,b=2))]",
  ),
  (
    "scope through a module",
    "module X : {type T; let v:T} = {type T = Int; let v = 1} in let id : a -> a = fun x -> x in id@<X.T>(X.v)",
    "-",
    "",
    "1",
  ),
  (
    "shared name",
    "fun () -> let n = ? in (n(1)+1, n(true) ++ \"hi\")",
    "e=?->?",
    "",
    "fn",
  ),
  ("dynamic", "fun (x : Any) -> (x + 1, x ++ \"s\")", "-", "", "fn"),
  (
    "dynamic evidence",
    "fun (x : Any) -> let y : ? = x in y",
    "t=Any",
    "",
    "fn",
  ),
  (
    "second instance",
    "let id : a -> a = fun x -> x in id(id)(1)",
    "a=Int a=a->a",
    "",
    "1",
  ),
  (
    "apply the result of a binding",
    "(let id : a -> a = fun x -> x in id)(1)",
    "a=Int",
    "",
    "1",
  ),
  (
    "constructor under bindings",
    "type T = Int in let x : T = 1 in None",
    "a=?",
    "",
    "None",
  ),
  (
    "ninth instance",
    "let id : a -> a = fun x -> x in id(id)(id)(id)(id)(id)(id)(id)(id)(1)",
    "a=Int a=a->a a=a->a a=a->a a=a->a a=a->a a=a->a a=a->a a=a->a",
    "",
    "1",
  ),
  ("unresolved type application", "fun (f:Any) -> f@<?>(1)", "t=?", "", "fn"),
  (
    "a disproved application gives no type to its argument",
    id ++ "fun (x:?) -> let f = id(id) in (f(x)+1,f+1)",
    "a!Int/a->a t=?",
    "",
    "fn",
  ),
  (
    "local call alongside a conflicting result demand",
    id ++ "fun () -> let f = id(id) in (f(1), f+1)",
    "a!Int/a->a",
    "",
    "fn",
  ),
  (
    "later use of a projected result",
    id ++ "fun () -> let f = (id(id),1) in let (g,n) = f in g@<?>(1)",
    "a=a->a t=Int",
    "",
    "fn",
  ),
  (
    "applying local result",
    id ++ "fun () -> let f = id(id) in f@<?>(1)",
    "a=a->a t=Int",
    "",
    "fn",
  ),
  (
    "applying local result without a slot",
    id ++ "fun () -> let f = id(id) in f(1)",
    "a=Int a=a->a",
    "",
    "fn",
  ),
  (
    "applying projected result",
    id ++ "let first : (a,Int) -> a = fun (f,n) -> f in first@<?>(id,0)@<?>(1)",
    "t=Int t=a->a",
    "",
    "1",
  ),
  (
    "after an application through a wrapper",
    id ++ "(id@<?>(id))@<?>(1)",
    "t=Int t=a->a",
    "",
    "1",
  ),
  ("written calls", id ++ "id@<?>(id)@<?>(1)", "t=Int t=a->a", "", "1"),
  (
    "written argument of a result",
    id ++ "id(id)@<?>(1)",
    "a=a->a t=Int",
    "",
    "1",
  ),
  (
    "omitted argument of a result",
    id ++ "id@<?>(id)(1)",
    "a=Int t=a->a",
    "",
    "1",
  ),
  ("wrapper", "let id : a -> a = fun x -> x in (id)(1)", "a=Int", "", "1"),
  (
    "bare variable",
    "fun () -> let n = ? in ((n : Int), (n : Bool))",
    "e!Bool/Int",
    "",
    "fn",
  ),
  (
    "fresh uses",
    "fun () -> let f = ? in (f(1) + 1, if f(true) then 1 else 0)",
    "e=?->?",
    "",
    "fn",
  ),
  (
    "tuple uses",
    "fun () -> let x = ? in ((x : (Int,Bool)),(x : (Bool,Int)))",
    "e=((?),(?))",
    "",
    "fn",
  ),
  ("implicit parameter", "fun x -> x + 1", "p=Int", "", "fn"),
  (
    "implicit conflict",
    "fun x -> (x + 1,x ++ \"!\")",
    "p!Int/String",
    "",
    "fn",
  ),
  (
    "captured parameter",
    "fun x -> let f = fun (y : ?) -> [x,y] in (f(true),x+1)",
    "p=Int t=Int",
    "true",
    "fn",
  ),
  (
    "captured argument",
    "let id : a -> a = fun z -> z in fun x -> let f = fun () -> id(x) in (f() ++ \"\",x+1)",
    "a=Int p=Int",
    "f()",
    "fn",
  ),
  (
    "through a named function",
    "fun x -> let f = fun () -> x in let y : ? = f() in (y, x+1)",
    "p=Int t=Int",
    "",
    "fn",
  ),
  (
    "two captured parameters",
    "fun (x : ?, z : ?) -> let f = fun (y : ?) -> ([x,y],[z,y]) in x+1",
    "t=Int t=Int t=Int",
    "",
    "fn",
  ),
  (
    "named functions at two depths",
    "fun (x : ?) -> let f = fun (y : ?) -> let g = fun (z : ?) -> [y,z] in ([x,y],g) in x+1",
    "t=Int t=Int t=Int",
    "",
    "fn",
  ),
  (
    "local member",
    "fun () -> module M = {let x : ? = ?} in M.x + 1",
    "e=Int t=Int",
    "",
    "fn",
  ),
  (
    "local member instances",
    "fun () -> module M = {let x = ?} in ((M.x : Option(Int)),(M.x : Option(Bool)))",
    "e=Option(?)",
    "",
    "fn",
  ),
  (
    "captured",
    "fun x -> let f = fun y -> (x,y) in (f(1),x+1)",
    "p=? p=Int",
    "",
    "fn",
  ),
  (
    "result conflict",
    "let id : a -> a = fun x -> x in if true then \"s\" else id(1) ++ \"s\"",
    "a!Int/String",
    "",
    "\"s\"",
  ),
  ("outer", "fun x -> let f = fun () -> x + 1 in f()", "p=Int", "", "fn"),
];

/* Calls through callbacks, labels, modules and partial applications
   from the examples and through_unknown tables in #3804. */
let examples = [
  ("(a=1,b=2) :: [(10,3)]", "[(a=1,b=2),(a=10,b=3)]"),
  (
    "type First(a) = + Shared(a) + One in type Second(a) = + Shared(a) + Two in let x : First(Int) = Shared(1) in x",
    "Shared(1)",
  ),
  ("length([None, None])", "2"),
  ("None == None", "true"),
  ("(None,None) == (Some(1),None)", "false"),
  ("let f = fun x -> x == None in (f(None), f(Some(1)))", "(true,false)"),
  (
    "let f = fun o -> case o | None => true | _ => false end in f(None)",
    "true",
  ),
  ("let f = fun x -> if true then x else None in f(Some(1))", "Some(1)"),
  ("let f = fun g -> if false then None else g(1) in f(Some)", "Some(1)"),
  ("let f = fun xs -> case xs | [None] => 1 | _ => 0 end in f([None])", "1"),
  (
    "let f = fun p -> case p | (None, n) => n | _ => 100 end in f((None, 1))",
    "1",
  ),
  (
    "module M = { type T(a) = + Pack(a) + E; let e = E; let mk = fun x -> Pack(x) } in [M.e, M.mk(true)]",
    "type T(a) = + Pack(a) + E in [E@<?>, Pack@<?>(true)]",
  ),
  (
    "let e = (type T(a) = + Pack(a) + E in E) in let mk = (type T(a) = + Pack(a) + E in fun x -> Pack(x)) in [mk(1),e]",
    "type T(a) = + Pack(a) + E in [Pack@<?>(1), E@<?>]",
  ),
  ("let n = None in case n | None => 0 | Some(x) => x end", "0"),
  (
    "let r = (name=\"a\", age=None) in case r.age | None => 0 | Some(x) => x end",
    "0",
  ),
  (
    "let f = fun (x : Int) -> None in case f(3) | None => 0 | Some(x) => x end",
    "0",
  ),
  ("case (None, Some(1)) | (None, Some(y)) => y | _ => 0 end", "1"),
  (
    "type Result(e,a) = + Error(e) + Ok(a) in let fail = fun m -> Error(m) in if false then Ok(1) else fail(\"neg\")",
    "Error(\"neg\")",
  ),
  ("let n = (None) in n@<Int>", "None@<Int>"),
  ("let f : ? = Some in f@<Int>(3)", "Some@<Int>(3)"),
  (id ++ "id(1)", "1"),
  (id ++ "1 |> id", "1"),
  (id ++ "(id)(1)", "1"),
  (id ++ "id(id)(1)", "1"),
  (id ++ "id(id(id(1)))", "1"),
  (id ++ "id(?)", "?"),
  (id ++ "id([])", "[]"),
  (mk ++ "mk(1)", "[]"),
  (mk ++ "let l = mk(1) in l :: [[2]]", "[[],[2]]"),
  (id ++ "map([1], id)", "[1]"),
  (
    "let prefix : ([a],Int) -> [a] = fun (xs,n) -> if n == 0 then [] else (case xs | [] => [] | x :: ys => x :: prefix(ys,n - 1) end) in let first3 = prefix(_,3) in first3([1,2,3,4])",
    "[1,2,3]",
  ),
  ("let one : [a] -> Int = fun _ -> 1 in one(?)", "1"),
  /* also where another use is found to make it, and the type is not a part. */
  (
    id
    ++ "type C(x, y) = x in let one : C(Int, a) -> Int = fun _ -> 1 in one(id(?))",
    "1",
  ),
  (id ++ "id(fun x -> x + 1)(1)", "2"),
  (id ++ "id(fun (x, y) -> [x, y])(1, 2)", "[1, 2]"),
  (id ++ "let h : (Int -> Int) -> Int = fun f -> f(1) in h(id)", "1"),
  ("(typfun a -> fun (x : a) -> x)(1)", "1"),
  (
    "let k : poly a -> poly b -> a -> b -> a = typfun a -> typfun b -> fun x -> fun y -> x in k(1)(true)",
    "1",
  ),
  ("let fst : (a, b) -> a = fun (x, y) -> x in fst(_, 2)(true)", "true"),
  ("module M = { let id : a -> a = fun x -> x } in M.id(1)", "1"),
  /* Only the literal tuple can supply the label for a computed field. */
  (id ++ "let (l=x) : (l=Int) = (l=id(1)) in x", "1"),
  (id ++ "let (l=f) : (l=(Int -> Int)) = (l=id) in f(1)", "1"),
  /* What a function takes says what its parameter is, */
  (ap ++ "ap(fun x -> x + 1, 3)", "4"),
  (ap ++ "ap(fun r -> r.l, (l=1, m=true))", "1"),
  (ap ++ "let g : Int -> Int = fun x -> x in ap(fun f -> f(1), g)", "1"),
  /* what is expected fills in what is not given, */
  (mk ++ "let l : [Int] = mk(true) in l", "[]"),
  (mk ++ "mk(true) :: [[2]]", "[[], [2]]"),
  /* and so does what stands beside. */
  (mk ++ "if true then mk(1) else [1]", "[]"),
  (mk ++ "[mk(1), [1]]", "[[], [1]]"),
  (mk ++ "case mk(1) | [] => 0 | x :: _ => x end", "0"),
  (mk ++ "mk(1) == [1]", "false"),
  /* What is found in a module's scope is read outside of it. */
  (
    id
    ++ ap
    ++ "ap(fun x -> (module M : { type T = Int; let b : T } = { type T = Int; let b = 1 } in id(M.b)), true)",
    "1",
  ),
  /* A definition's uses are solved in it, */
  (id ++ "let a = (let b = id(1) in id(b)) in id(a + 1)", "2"),
  (id ++ "let f = fun (x : Int) -> id(x) in f(3)", "3"),
  /* also where the function calls itself, also at another type. */
  (
    "let len : [a] -> Int = fun l -> case l | [] => 0 | _ :: xs => 1 + len(xs) end in len([1, 2])",
    "2",
  ),
  (
    "let nest : (Int, a) -> Int = fun (n, x) -> if n < 1 then 0 else 1 + nest(n - 1, [x]) in nest(3, true)",
    "3",
  ),
  (
    id
    ++ "let sum = fun n -> if n < 1 then id(0) else id(n) + sum(id(n) - 1) in sum(3)",
    "6",
  ),
];
let map_def = "let map : ([a], a -> b) -> [b] = fun (xs, f) -> case xs | [] => [] | x :: ys => f(x) :: map@<a, b>(ys, f) end in ";
let len = "let len : [a] -> Int = fun xs -> 7 in ";
let through_unknown = {
  let append = "let app : ([a],[a]) -> [a] = fun (xs,ys) -> xs @ ys in ";
  let rev = "let rev : [a] -> [a] = fun xs -> reverse(xs) in ";
  [
    (
      len ++ map_def ++ "let run = fun xss -> map(xss,len) in run([[1]])",
      "[7]",
    ),
    (
      "type Either(a,b) = + Left(a) + Right(b) in let left : a -> Either(a,b) = fun x -> Left(x) in "
      ++ map_def
      ++ "map([1],left)",
      "[Left(1)]",
    ),
    (len ++ "let apply = fun f -> f([1,2]) in apply(len)", "7"),
    (len ++ "let apply = fun f -> f([1,2]) in len |> apply", "7"),
    (
      "let hd : [a] -> a = fun xs -> case xs | x :: _ => x | [] => ? end in let apply = fun (f,xs) -> f(xs) in apply(hd,[1,2])",
      "1",
    ),
    (
      len
      ++ rev
      ++ "let compose = fun (f,g) -> fun x -> f(g(x)) in compose(len,rev)([1,2])",
      "7",
    ),
    (
      "let tl : [a] -> [a] = fun xs -> case xs | _ :: ys => ys | [] => [] end in let twice = fun f -> fun x -> f(f(x)) in twice(tl)([1,2,3])",
      "[3]",
    ),
    (
      append ++ "let flip = fun f -> fun (x,y) -> f(y,x) in flip(app)([1],[2])",
      "[2,1]",
    ),
    (
      len
      ++ "let mymap = fun (f,xs) -> case xs | [] => [] | x :: ys => f(x) :: mymap(f,ys) end in mymap(len,[[1],[2]])",
      "[7,7]",
    ),
    (
      append
      ++ "let myfold = fun (f,z,xs) -> case xs | [] => z | x :: ys => myfold(f,f(z,x),ys) end in myfold(app,[],[[1],[2]])",
      "[1,2]",
    ),
    (
      "let empty : [a] -> Bool = fun xs -> case xs | [] => true | _ => false end in let count = fun (xs,p) -> length(filter(xs,p)) in count([[],[1],[]],empty)",
      "2",
    ),
    (rev ++ "let f : ? = rev in f([1,2])", "[2,1]"),
    (len ++ "type T = + H(?) in case H(len) | H(f) => f([1]) end", "7"),
    (len ++ "case Some(len) | Some(f) => f([1]) | None => 0 end", "7"),
    (
      len ++ "let fs : [?] = [len] in case fs | f :: _ => f([1]) | [] => 0 end",
      "7",
    ),
    (len ++ "let (f,xs) : (?,?) = (len,[1]) in f(xs)", "7"),
    (len ++ "module M = { let run = fun f -> f([1]) } in M.run(len)", "7"),
    (id ++ "let f : ? = id in f@<Int>(3)", "3"),
    (
      "let k : poly a -> poly b -> a -> b -> a = typfun a -> typfun b -> fun x -> fun y -> x in let f : ? = k in f(1)(true)",
      "1",
    ),
  ];
};

let example = ((src, value)) =>
  test_case(
    "applied " ++ src,
    `Quick,
    () => {
      let (map, elab) = checked(AtOnce.exp(src));
      check(list(string), src, [], messages(map));
      check(
        Test_Evaluator_Prelude.testable_exp(
          ~ignore_constructor_types=true,
          (),
        ),
        src,
        Written.result(snd(checked(AtOnce.exp(value)))),
        Written.result(elab),
      );
    },
  );

/* Vary the position, labels and join as in #3653. In the neighbor
   case the parameter occurs in a written tuple with no labels and the
   Boolean occurs in a named or written tuple with all its labels. */
let joined = (~neighbor, rs) => {
  module Gen = QCheck.Gen;
  let n = neighbor ? 2 + Gen.int_bound(2, rs) : 1 + Gen.int_bound(3, rs);
  let labels =
    Gen.shuffle_list(["a", "b", "c", "d"], rs) |> List.take(_, n);
  let fields =
    List.map(labels, ~f=l =>
      neighbor || n == 1 || Gen.bool(rs) ? l ++ "=" : ""
    );
  let i = Gen.int_bound(n - 1, rs);
  let tuple = (value, fields) =>
    "("
    ++ String.concat(
         List.mapi(fields, ~f=(j, l) => l ++ (i == j ? value : "0")),
         ~sep=", ",
       )
    ++ ")";
  let x = tuple("x", neighbor ? List.map(fields, ~f=_ => "") : fields);
  let other = tuple("true", fields);
  let (pre, other) =
    neighbor && Gen.bool(rs)
      ? ("let p = " ++ other ++ " in ", "p") : ("", other);
  let (a, b) = Gen.bool(rs) ? (x, other) : (other, x);
  let (a, b) =
    !neighbor && Gen.bool(rs)
      ? ("(" ++ a ++ ",1)", "(" ++ b ++ ",2)") : (a, b);
  let body =
    Gen.oneof_list(
      [
        "[" ++ a ++ ", " ++ b ++ "]",
        "if true then " ++ a ++ " else " ++ b,
        "case false | true => " ++ a ++ " | false => " ++ b ++ " end",
      ],
      rs,
    );
  pre ++ "let f = fun x -> " ++ body ++ " in f(1)";
};
/* The paired Boolean constrains the parameter before its caller runs. */
let joined_entries = src => {
  let (m, _) = checked(AtOnce.exp(src));
  String.equal(answers(m), "p=Bool") && String.equal(ordinary(m), "1");
};

let joined_examples = [
  "let f = fun x -> [(x,3),(true,4)] in f(1)",
  "let f = fun x -> [(a=x,b=3),(a=true,b=4)] in f(1)",
  "let f = fun x -> [((x,3),1),((true,4),2)] in f(1)",
];
/* The expression that supplied a type stays attached to it across
   either ordering of a join, and through the result of a call. */
let evidence = ((src, want)) =>
  test_case(
    src,
    `Quick,
    () => {
      let (m, _, _) = observe(src);
      let facts =
        at_use(m)
        |> List.concat_map(~f=(a: Solver.answer) =>
             Lazy.force(a.sources)
             |> List.map(~f=(origin: Typ.source) => {
                  let from =
                    Option.value_exn(Statics.Map.lookup_exp(origin.id, m));
                  (show(from.user_term), spell(from.ctx, origin.ty));
                })
           );
      List.iter(want, ~f=pair0 =>
        check(
          bool,
          fst(pair0) ++ " supplies " ++ snd(pair0),
          true,
          List.mem(facts, pair0, ~equal=Poly.equal),
        )
      );
    },
  );

/* A missing sibling leaves the ordinary error and the two demands
   on the shared field or constructor payload, in both spellings. */
let missing_sibling = (prefix, argument) => {
  let src = prefix ++ " in let b:Bool = pick" ++ argument ++ "(p) in b";
  test_case(
    src,
    `Quick,
    () => {
      let (m, elab, _) = observe(src);
      check_origins(m, elab);
      check(string, "ordinary argument error", "p", ordinary(m));
      check(
        string,
        "both sources disagree",
        (String.is_empty(argument) ? "a" : "t") ++ "!Bool/Int",
        answers(m),
      );
    },
  );
};
let evidence_examples = [
  ("fun (x:?) -> [x,1]", [("1", "Int")]),
  ("fun (x:?) -> [1,x]", [("1", "Int")]),
  (
    "let pick : a -> a = fun x -> x in pick(1) ++ \"a\"",
    [("1", "Int"), ("pick(1)", "String")],
  ),
];

let definition_answer = m =>
  Id.Map.to_alist(m)
  |> List.concat_map(~f=((id, _)) => Inference.answers(m, id))
  |> List.find_exn(~f=(a: Solver.answer) =>
       Solver.equal_place(a.place, Expression)
     );

/* Constructor order and the choice of a fresh binder do not matter. */
let common_instance = (src, expected) =>
  test_case(
    src,
    `Quick,
    () => {
      let (m, elab, _) = observe(src);
      check_origins(m, elab);
      check(list(string), "no messages", [], messages(m));
      check(string, "result", "fn", run(elab));
      let a = definition_answer(m);
      let ctx = Info.ctx_of(Id.Map.find_exn(m, a.site));
      check(bool, "an open part", true, Typ.is_open(a.ty));
      check(
        bool,
        expected,
        true,
        Typ.equal_up_to_aliases(
          ctx,
          Solver.runtime(a.ty),
          expected_typ(parse_typ(expected)),
        ),
      );
    },
  );

/* In the common shape, equal disagreements share one fresh part.
   Erasing the solution to gradual syntax would hide this distinction. */
let sharing = (calls, same) =>
  test_case(
    calls,
    `Quick,
    () => {
      let (m, _, _) = observe("fun () -> let f = ? in " ++ calls);
      let answer = definition_answer(m);
      let ctx = Info.ctx_of(Id.Map.find_exn(m, answer.site));
      let (domain, result) =
        Option.value_exn(MatchedTyp.arrow(ctx, answer.ty));
      check(
        bool,
        "both parts are open",
        true,
        Typ.is_open(domain) && Typ.is_open(result),
      );
      check(bool, "the same variable", same, Typ.equal(domain, result));
    },
  );

let tests = (
  "Inference",
  List.map(rows, ~f=row(~ordered=true))
  @ law("acceptance", acceptance)
  @ law(
      ~quick=1,
      "a constructor takes its type before its own cast",
      constructor_instance,
    )
  @ QuickAndSlow.law(
      ~quick=1,
      ~count=100,
      "applying another result",
      call_chains,
      call_results,
    )
  @ QuickAndSlow.law(
      ~quick=1,
      ~count=100,
      "fully explicit input",
      explicit_programs,
      fully_explicit,
    )
  @ law(~aims=[holes, conflicts], "omission", omission)
  @ law("a missing member preserves evidence", sibling_evidence)
  @ law("permutation", permutation)
  @ law(~quick=1, "each aliased field", aliased_fields)
  @ law(~quick=1, "each repeated field", each_field)
  @ law(~quick=1, "permutation with a growing cycle", growing_cycle)
  @ law(~quick=1, "both sides of a cycle", mutual_cycle)
  @ law(~quick=1, "opposite fields", opposite_fields)
  @ law(~quick=1, "fixed labels", named_fields)
  @ law("callers", callers)
  @ law("captured callers", captured_callers)
  @ law("captured argument", captured_argument)
  @ law(~quick=1, "member scope", member_scope)
  @ QuickAndSlow.law(
      ~quick=2,
      ~count=100,
      "owners of an empty list",
      owners,
      owners_of_empty_list,
    )
  @ List.map(
      [[], ["Y", "Z"], ["Y", "Y"]],
      ~f=names => {
        let src = joined_owners(~owners=names, ~flip=false, ~by_case=false);
        let distinct = List.dedup_and_sort(names, ~compare=String.compare);
        test_case(
          "solutions at [] with "
          ++ Int.to_string(List.length(distinct))
          ++ " visible owners",
          `Quick,
          () =>
          ignore(owners_of_empty_list((src, distinct)))
        );
      },
    )
  @ [
    test_case(
      "two signatures of a missing definition are instances of a module",
      `Quick,
      () => {
        let src = "fun () -> let n=? in ((n:{let x:Int}), (n:{let y:Bool}))";
        let (m, _, _) = observe(src);
        check(list(string), src, [], messages(m));
        check(string, src, "e={?}", answers(m));
      },
    ),
    test_case(
      "a parameter inferred from the named call supplies its field order",
      `Quick,
      () => {
        let src = "fun (f:? -> {type T;let x:T}) -> let _:f(1,2).T=f(b=2,a=1).x in 0";
        let (m, _, _) = observe(src);
        check(string, src, "t=(b=Int,a=Int)", answers(m));
        check(string, src, "f(b=2,a=1).x", ordinary(m));
      },
    ),
    test_case(
      "a standalone argument hole beside b cannot acquire label a",
      `Quick,
      () => {
        let src = "type P=(a=Int,b=Int) in fun (f:P -> {type T;let x:T},p:P) -> let _:f(b=p.b,?).T=f(p).x in 0";
        let (m, _, _) = observe(src);
        check(
          bool,
          src,
          true,
          List.exists(
            messages(m),
            ~f=String.is_substring(~substring="Missing label a"),
          ),
        );
      },
    ),
    test_case(
      "a projection keeps the labels on a positional literal open",
      `Quick,
      () => {
        let src = "type P = ? in fun (p:P) -> ((p.c,p.d):P)";
        let (m, _, _) = observe(src);
        check(list(string), src, [], messages(m));
        check(string, src, "t=(?=(?),?=(?))", answers(m));
      },
    ),
    test_case(
      "a case tests the parameter supplied to the constructor",
      `Quick,
      () => {
        let src = "type O(a) = + No + Yes(a) in case Yes(1) | Yes(v) => if v then 1 else 0 | _ => 0 end";
        let (m, _, _) = observe(src);
        check(string, src, "a!Bool/Int", answers(m));
        check(string, "the conflict is on Yes", "", ordinary(m));
      },
    ),
    test_case(
      "a constructor cannot carry a local abstract type out of a function",
      `Quick,
      () => {
        let src = "type O(a) = + No + Yes(a) in fun () -> module X : {type T; let x:T} = {type T = Int; let x = 1} in Yes(X.x)";
        let (m, _, _) = observe(src);
        check(string, src, "a=X.T", answers(m));
        check(
          bool,
          src,
          true,
          List.exists(
            messages(m),
            ~f=String.is_substring(~substring="X goes out of scope"),
          ),
        );
      },
    ),
    test_case(
      "hidden option argument",
      `Quick,
      () => {
        let ((_, x, _) as a, (_, y, _) as b) = hidden_option();
        check(
          string,
          "elaboration",
          show(~explicit=true, x),
          show(~explicit=true, y),
        );
        check(
          bool,
          "omission and a written hole",
          true,
          same_observations(a, b),
        );
      },
    ),
  ]
  @ law("replacement", replacement)
  @ QuickAndSlow.law(
      ~quick=2,
      ~count=100,
      "replacement at mixed uses",
      mixed_uses,
      replacing_mixed,
    )
  @ List.map(
      [
        ("None", "((n:Option(Int)),n@<Bool>)"),
        ("(a=1,b=2)", "([n,(1,2)],n.a)"),
      ],
      ~f=((_, body) as sample) =>
      test_case("replace before " ++ body, `Quick, () =>
        check(bool, body, true, replacing_mixed(sample))
      )
    )
  @ law(
      ~quick=1,
      "common product of recursive instances",
      recursive_instances,
    )
  @ [
    test_case(
      "growing arguments opposite the same hole",
      `Slow,
      () => {
        let src = "type T(a) = (T((a,a)), a) in type S = (S, ?) in ((? : S) : T(Int))";
        let (map, elab) = checked(AtOnce.exp(src));
        check(string, src, "e!comparison t!comparison", answers(map));
        ignore(ordinary(map));
        ignore(Written.result(elab));
      },
    ),
    common_instance(
      "type T = + C(Int) + D in type S = + D + C(Bool) in fun () -> let x = ? in ((x:T),(x:S))",
      "+ C(?) + D",
    ),
    common_instance(
      "fun () -> let x = ? in ((x:poly a -> a -> Int),(x:poly b -> b -> Bool),(x:poly c -> c -> String))",
      "poly r -> r -> ?",
    ),
    sharing("(f(1) + 1, !f(true))", true),
    sharing("(!f(1), f(true) + 1)", false),
  ]
  @ List.map(extra, ~f=row(~ordered=false))
  @ List.map(evidence_examples, ~f=evidence)
  @ List.concat_map(
      [
        "let pick : {let x:a;let y:Int} -> a = fun m -> m.x in let p = {let x=1}",
        "let pick : {let x:a;let y:Int} -> a = fun m -> m.x in let p = {type T=Int;let x:T=1;let y=true}",
        "type X = + A(Int) + B in let pick : (+ A(a)) -> a = fun m -> (case m | A(x) => x end) in let p : X = A(1)",
      ],
      ~f=prefix =>
      List.map(["", "@<?>"], ~f=missing_sibling(prefix))
    )
  @ QuickAndSlow.law(
      ~quick=2,
      ~count=100,
      ~aims=[replacements],
      "replacement at named types",
      definitions,
      replace_definition,
    )
  @ List.map(examples @ through_unknown, ~f=example)
  @ List.map(
      [
        "let (l=x) : (l=Int) = id(1) in x",
        "let (l=f) : (l=(Int -> Int)) = id in f(1)",
      ],
      ~f=body =>
      test_case(
        body,
        `Quick,
        () => {
          let (m, e, _) = observe(id ++ body);
          check_origins(m, e);
          check(
            bool,
            "the computed value lacks the field",
            false,
            List.is_empty(messages(m)),
          );
          check(
            bool,
            "no field in the elaboration",
            false,
            Test_LabelsWhereWritten.contains("l", e),
          );
        },
      )
    )
  @ List.map(
      [
        ("let p = (a=1,b=2) in [p,(10,3)]", "[(a=1,b=2),(a=10,b=3)]"),
        ("let p = (a=1,b=2) in [(10,3),p]", "[(a=10,b=3),(a=1,b=2)]"),
        ("let p = (a=1,b=2) in if true then (10,3) else p", "(a=10,b=3)"),
        ("let p = (a=1,b=2) in if false then p else (10,3)", "(a=10,b=3)"),
        (
          "let sub : (a=Int,b=Int) -> Int = fun (a=x,b=y) -> x-y in let g = fun f -> f(if true then (10,3) else (a=1,b=2)) in g(sub)",
          "7",
        ),
      ],
      ~f=example,
    )
  @ List.map(
      [
        "[p,q]",
        "[q,p]",
        "[p,(a=10,3)]",
        "[(10,b=3),p]",
        "if true then q else p",
      ],
      ~f=body => {
        let src = "let p=(a=1,b=2) in let q=(10,3) in " ++ body;
        test_case(
          src,
          `Quick,
          () => {
            let (m, _, _) = observe(src);
            check(
              string,
              "the join stays marked",
              compact(body),
              ordinary(m),
            );
          },
        );
      },
    )
  @ List.map(joined_examples, ~f=src =>
      test_case(src, `Quick, () =>
        check(bool, src, true, joined_entries(src))
      )
    )
  @ QuickAndSlow.law(
      ~quick=4,
      ~count=100,
      "equal tuple labels join entries",
      QCheck.make(joined(~neighbor=false), ~print=Fn.id),
      joined_entries,
    )
  @ QuickAndSlow.law(
      ~quick=3,
      ~count=100,
      "a neighbor labels the written tuple at a join",
      QCheck.make(joined(~neighbor=true), ~print=Fn.id),
      joined_entries,
    ),
);
