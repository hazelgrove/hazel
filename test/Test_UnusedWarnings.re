open Alcotest;
open Language;
open Test_Statics_Prelude;

/* The names called unused, each by [key], as often as it is said. */
let unused_by = (key, s: Statics.Map.t) =>
  List.concat_map(Test_Statics_Prelude.infos_in(s), ~f=info =>
    List.map(Info.warnings_of(info), ~f=(Warning.Pat(UnusedVar(name))) =>
      key(Info.id_of(info), name)
    )
  );
let unused_warnings = s =>
  unused_by((_, name) => name, s) |> List.sort(~compare=String.compare);

let check_unused = (name, input, expected_unused) =>
  test_case(
    name,
    `Quick,
    () => {
      let exp = parse_exp(input);
      let s = statics(exp);
      let actual = unused_warnings(s);
      let expected = List.sort(~compare=String.compare, expected_unused);
      check(list(string), name, expected, actual);
    },
  );

/* The Info of the theorem's name in `input`. */
let theorem_name = (input): Info.hyp => {
  let found =
    Id.Map.fold(
      statics(parse_exp(input)),
      ~init=None,
      ~f=(~key as _id, ~data as info: Info.t, acc) =>
      switch (info) {
      | InfoHyp(h) => Some(h)
      | InfoLabel(_)
      | InfoExp(_)
      | InfoPat(_)
      | InfoTyp(_)
      | InfoTPat(_)
      | InfoMod(_)
      | InfoSig(_)
      | InfoMPat(_)
      | InfoDrv(_)
      | Secondary(_) => acc
      }
    );
  switch (found) {
  | Some(h) => h
  | None => fail("no name info in " ++ input)
  };
};

/* --- A module that is mentioned anywhere is used --- */

/* A random program binds modules one after another, each of a few names, so that
   they shadow each other, and mentions them in every place that a type or an
   expression can stand. The model is which binding each mention is of; the
   others are the unused ones. No expression is a hole, beside which nothing is
   called unused. */
module Mentions = {
  module Gen = QCheck.Gen;
  open Gen;

  /* The modules in scope, each name with the number of its binding, the newest
     first; and a piece of a program, with the numbers of those it mentions, a
     number for each mention. A module that a signature declares is mentioned
     once, after it, and has the number [declared]. */
  type scope = list((string, int));
  type piece = (string, list(int));

  /* Only `m` can also be bound by a `let`. */
  let names = ["A", "B", "m"];
  let declared = (-1);

  /* Pieces put together. */
  let around = (pieces: list(piece), text: list(string) => string): piece => (
    text(List.map(pieces, ~f=fst)),
    List.concat_map(pieces, ~f=snd),
  );

  let mention = (scope: scope, ~member): t(piece) => {
    let bound =
      List.filter(names, ~f=List.Assoc.mem(scope, ~equal=String.equal));
    switch (bound) {
    | [] => return((String.equal(member, "T") ? "Int" : "1", []))
    | [_, ..._] =>
      oneof_list(bound)
      >|= (
        name => (
          name ++ "." ++ member,
          [List.Assoc.find_exn(scope, name, ~equal=String.equal)],
        )
      )
    };
  };

  /* Every form of a type, around types and expressions that mention. A module `B`
     that a signature declares hides the one outside for the items after it. */
  let rec typ = (depth, scope: scope): t(piece) =>
    if (depth == 0) {
      oneof_weighted([
        (4, mention(scope, ~member="T")),
        (1, oneof_list([("Int", []), ("?", [])])),
      ]);
    } else {
      let part = typ(depth - 1, scope);
      let one = form =>
        part >|= (ty => around([ty], tys => form(List.hd_exn(tys))));
      let two = form =>
        map2(
          (a, b) =>
            around([a, b], tys =>
              form(List.nth_exn(tys, 0), List.nth_exn(tys, 1))
            ),
          part,
          part,
        );
      oneof([
        part,
        one(Printf.sprintf("[%s]")),
        one(Printf.sprintf("(a=%s)")),
        one(Printf.sprintf("(poly a -> a -> %s)")),
        one(Printf.sprintf("(rec a -> (a, %s))")),
        one(Printf.sprintf("Option(%s)")),
        one(Printf.sprintf("{ type U = %s; let y : U }")),
        two(Printf.sprintf("(%s, %s)")),
        two(Printf.sprintf("(%s -> %s)")),
        two(Printf.sprintf("(+L(%s) +R(%s))")),
        two(Printf.sprintf("Result(%s, %s)")),
        /* two types where one is wanted: a hole that holds both */
        two(Printf.sprintf("(%s %s)")),
        map2(
          ((a, used_a), (b, used_b)) =>
            (
              Printf.sprintf(
                "{ let z : %s; module B : { type T = %s }; let y : B.T }",
                a,
                b,
              ),
              [declared, ...used_a @ used_b],
            ),
          part,
          part,
        ),
      ]);
    }
  /* Every form of an expression with a type or a pattern in it. */
  and exp = (depth, scope: scope): t(piece) =>
    if (depth == 0) {
      mention(scope, ~member="x");
    } else {
      let ty = typ(depth - 1, scope);
      let of_type = form => ty >|= (((ty, used)) => (form(ty), used));
      oneof([
        mention(scope, ~member="x"),
        exp(depth - 1, scope)
        >|= (
          ((e, used)) => (
            Printf.sprintf("(theorem t = (%s) == 1 in 0)", e),
            used,
          )
        ),
        map2(
          (a, b) =>
            around([a, b], es => "(" ++ String.concat(~sep=", ", es) ++ ")"),
          exp(depth - 1, scope),
          exp(depth - 1, scope),
        ),
        of_type(Printf.sprintf("(undefined : %s)")),
        of_type(Printf.sprintf("(fun (y : %s) -> y)")),
        of_type(Printf.sprintf("(fun ((y : %s), z) -> (y, z))")),
        of_type(Printf.sprintf("(fix (y : %s) -> y)")),
        of_type(Printf.sprintf("(forall (y : %s) -> y == y)")),
        of_type(Printf.sprintf("(typfun a -> fun (y : a) -> y)@<%s>")),
        of_type(Printf.sprintf("(type U = %s in 1)")),
        of_type(Printf.sprintf("(type U(a) = (a, %s) in 1)")),
        of_type(Printf.sprintf("(type U = +K(%s) in 1)")),
        of_type(Printf.sprintf("(let (y : %s) = undefined in y)")),
        of_type(Printf.sprintf("(let f(y : %s) = y in f)")),
        of_type(Printf.sprintf("(let (y, [z : %s]) = undefined in (y, z))")),
        of_type(
          Printf.sprintf(
            "(case undefined | (y : %s)::_ => y | _ => undefined end)",
          ),
        ),
        of_type(Printf.sprintf("(use %s in 1)")),
        of_type(Printf.sprintf("{ type U = %s; let y = 1 }.y")),
        of_type(Printf.sprintf("{ let y : %s = undefined }.y")),
        of_type(
          Printf.sprintf(
            "(module P : { let y : %s } = { let y = undefined } in P.y)",
          ),
        ),
      ]);
    };

  /* One binding, with the modules that it mentions itself. */
  let binding = (scope, name): t(piece) => {
    let* keyword =
      String.equal(name, "m")
        ? oneof_list(["let", "module"]) : return("module");
    let bind = (~at="", ty, x) =>
      Printf.sprintf(
        "%s %s%s = { type T = %s; let x = %s } in ",
        keyword,
        name,
        at,
        ty,
        x,
      );
    oneof([
      typ(1, scope) >|= (((ty, used)) => (bind(ty, "1"), used)),
      exp(1, scope) >|= (((e, used)) => (bind("Int", e), used)),
      typ(1, scope)
      >|= (
        ((ty, used)) => (
          bind(
            ~at=Printf.sprintf(" : { type T = Int; let x : %s }", ty),
            "Int",
            "undefined",
          ),
          used,
        )
      ),
    ]);
  };

  type program = {
    text: string,
    /* Position in the outer bindings, spelling, and mention count. */
    mentions: list(((int, string), int)),
  };
  let sorted = xs => List.sort(xs, ~compare=Poly.compare);
  let show = mentions =>
    List.map(mentions, ~f=(((index, name), n)) =>
      Printf.sprintf("%s[%d] %d times", name, index, n)
    )
    |> String.concat(~sep=", ");

  let program: t(program) = {
    let rec go = (n, scope: scope, text, used) =>
      if (n == 4) {
        let+ (body, used_there) = exp(3, scope);
        let used = used_there @ used;
        {
          text: text ++ body,
          mentions: {
            let times = n => List.count(used, ~f=Int.equal(n));
            sorted(
              List.map(scope, ~f=((name, n)) => ((n, name), times(n)))
              @ List.init(times(declared), ~f=_ => ((declared, "B"), 1)),
            );
          },
        };
      } else {
        let* name = oneof_list(names);
        let* (def, used_there) = binding(scope, name);
        go(n + 1, [(name, n), ...scope], text ++ def, used_there @ used);
      };
    go(0, [], "", []);
  };

  /* The generator numbers the enclosing bindings in source order.
     Read the ids from their patterns, independently of which binding
     statics thinks each use refers to. Only signatures add other Bs. */
  let key_of = program => {
    let rec outer = (e: Exp.t) =>
      switch (e.term) {
      | ModuleExp(mp, _, body) => [
          Option.value_exn(MPat.name_id(mp)),
          ...outer(body),
        ]
      | Let(p, _, body) => [
          List.hd_exn(Pat.bindings(p)).id,
          ...outer(body),
        ]
      | _ => []
      };
    let ids = outer(program);
    (id, name) => (
      List.findi(ids, ~f=(_, candidate) => Id.equal(candidate, id))
      |> Option.value_map(~f=fst, ~default=declared),
      name,
    );
  };
  let found = (key, m: Statics.Map.t) =>
    Id.Map.fold(m, ~init=[], ~f=(~key as id, ~data as info: Info.t, found) =>
      switch (info) {
      | InfoPat({ user_term: { term: Var(name), _ }, _ })
      | InfoMPat({ user_term: { term: Var(name), _ }, _ })
          when
            Id.equal(id, Info.id_of(info))
            && List.mem(names, name, ~equal=String.equal) =>
        let referring =
          Statics.Map.ids_referencing_binding(m, id)
          |> Id.Set.to_list
          |> List.count(~f=id' =>
               !Id.equal(id, id')
               && Option.exists(Id.Map.find(m, id'), ~f=info =>
                    Id.equal(id', Info.id_of(info))
                  )
             );
        [(key(id, name), referring), ...found];
      /* Only a module has one of these names. */
      | _ => found
      }
    )
    |> sorted;

  let shadowed =
    test_case(
      "a reference to an older module counts at that binder",
      `Quick,
      () => {
        let text = "module B={let x=1} in module B={let x=B.x} in module B={let x=3} in module B={let x=4} in 0";
        let program = parse_exp(text);
        let m = statics_unchecked(program);
        check(
          Alcotest.(list(pair(string, int))),
          text,
          [("B", 1), ("B", 0), ("B", 0), ("B", 0)],
          List.map(found(key_of(program), m), ~f=(((_, name), n)) =>
            (name, n)
          ),
        );
      },
    );

  let law =
    QuickAndSlow.law(
      ~quick=4,
      ~count=500,
      "what mentions a module refers to its name, and it is unused if nothing does",
      QCheck.make(
        ~print=({ text, mentions }) => text ++ "\n" ++ show(mentions),
        program,
      ),
      ({ text, mentions }) => {
        let exp = parse_exp(text);
        let key = key_of(exp);
        let m = statics_unchecked(exp);
        let unused =
          List.filter(unused_by(key, m), ~f=((_, name)) =>
            List.mem(names, name, ~equal=String.equal)
          )
          |> sorted;
        let unmentioned =
          List.filter_map(mentions, ~f=((name, n)) =>
            n == 0 ? Some(name) : None
          );
        if (!Poly.equal(unused, unmentioned)) {
          QCheck.Test.fail_reportf(
            "called unused: %s",
            String.concat(
              ~sep=", ",
              List.map(unused, ~f=((i, x)) =>
                Printf.sprintf("%s[%d]", x, i)
              ),
            ),
          );
        };
        let actual = found(key, m);
        Poly.equal(actual, mentions)
        || QCheck.Test.fail_reportf("referred to: %s", show(actual));
      },
    );
};

/* A hole can still use x, but only the written, unbound name is free. */
let check_hole_scope = (name, bind, hole) => {
  let body = name ++ (hole ? " + ?" : "");
  let inner = bind ? "let " ++ name ++ " = 2 in " ++ body : body;
  let source = "let x = 1 in " ++ inner;
  let exp = AtOnce.exp(source);
  let m = statics(exp);
  let refs = Statics.Map.refs_in(m, Exp.rep_id(exp));
  check(
    list(string),
    source ++ " free names",
    bind ? [] : [name],
    List.map(refs, ~f=(b: Binding.t) => b.name),
  );
  check(
    list(string),
    source ++ " unused binders",
    hole ? [] : ["x"],
    unused_warnings(m),
  );
};

let hole_scope_law =
  test_case(
    "Holes suppress unused warnings without adding free names", `Quick, () =>
    List.iter(["$hole", "other"], ~f=name =>
      List.iter([false, true], ~f=bind =>
        List.iter([false, true], ~f=check_hole_scope(name, bind))
      )
    )
  );

/* A binding, and the names that are to be called unused in it */
type binding_case = {
  src: string,
  expected_unused: list(string),
};

/* For each form vary the spelling, the use and the presence of a hole.
   A theorem name never binds a variable. */
let binding_cases: list(binding_case) = {
  let ( let* ) = (options, f) => List.concat_map(options, ~f);
  let* var = ["x", "_x"];
  let* used = [true, false];
  let* has_hole = [true, false];
  let body_for = var =>
    switch (used, has_hole) {
    | (true, true) => Printf.sprintf("(%s, ?)", var)
    | (true, false) => var
    | (false, true) => "(1, ?)"
    | (false, false) => "1"
    };
  let body = body_for(var);
  let is_warned = !used && !has_hole;
  let unused = is_warned && !String.is_prefix(var, ~prefix="_") ? [var] : [];
  let binds = src => {
    src,
    expected_unused: unused,
  };
  [
    binds(Printf.sprintf("let %s = 1 in %s", var, body)),
    binds(Printf.sprintf("let %s : (a=Int) = (a=1) in %s", var, body)),
    /* A parameter that is called as the label of its type is lifted into the
       tuple. */
    binds(
      Printf.sprintf(
        "let _ : (%s=Int) -> ? = fun %s -> %s in 0",
        var,
        var,
        body,
      ),
    ),
    /* Only the next parameter's type can use the lifted binding. */
    binds(
      Printf.sprintf(
        "let _ : ((%s={type T=Int}), Int) -> ? = fun (%s, y : %s) -> %s in 0",
        var,
        var,
        used ? var ++ ".T" : "Int",
        has_hole ? "(y, ?)" : "y",
      ),
    ),
    binds(Printf.sprintf("let %s(p)(q) : Int = p + q in %s", var, body)),
    binds(Printf.sprintf("module N = { let n(%s) = %s } in N", var, body)),
    binds(Printf.sprintf("case 1 | _ => 0 | %s => %s end", var, body)),
    {
      /* The head of an application is no variable, but it has one inside. */
      src:
        Printf.sprintf(
          "case 1 | %s(p) => %s | _ => 0 end",
          var,
          body_for("p"),
        ),
      expected_unused: is_warned ? ["p"] : [],
    },
    {
      /* The name of a theorem need not be used. */
      src: Printf.sprintf("theorem %s = true in %s", var, body),
      expected_unused: [],
    },
    {
      src: Printf.sprintf("theorem %s(p) = true in %s", var, body_for("p")),
      expected_unused: [],
    },
  ];
};

let bindings_are_warned_of =
  List.chunks_of(binding_cases, ~length=24)
  |> List.mapi(~f=(i, cases) =>
       test_case(
         Printf.sprintf(
           "only unused bindings are warned about, once each (%d)",
           i + 1,
         ),
         `Quick,
         () =>
         List.iter(cases, ~f=({ src, expected_unused }) =>
           check(
             list(string),
             src,
             expected_unused,
             unused_warnings(statics(AtOnce.exp(src))),
           )
         )
       )
     );

let lifted = {
  open QCheck.Gen;
  let* name = oneof_list(["x", "y"]);
  let* depth = int_range(1, 6);
  let+ used = bool;
  let label = Printf.sprintf("(%s=%s)", name);
  let ty = Fn.apply_n_times(~n=depth, label, "{type T=Int}");
  let parameter = used ? name ++ ".T" : "Int";
  let bind =
    Printf.sprintf("let _ : (%s, Int) -> Int = fun (%s, z : %s) -> z in 0");
  let source = bind(ty, name, parameter);
  (source, used ? [] : [(true, name)]);
};

/* A sibling type uses the lifted parameter, otherwise its written binder gets one warning. */
let lifted_warning = ((source, expected)) => {
  let program = AtOnce.exp(source);
  let written = Test_Statics_Messages.ids_of(program);
  let map = statics(program);
  let at_site = (id, name) => (Id.Set.mem(written, id), name);
  List.is_empty(errors(map))
  && Poly.equal(expected, unused_by(at_site, map));
};

let tests = (
  "Unused Variable Warnings",
  [
    check_unused(
      "An unnamed function can use a sibling",
      "let (f, _) = (fun _ -> 2, fun _ -> f(0)) in 1",
      [],
    ),
    check_unused(
      "A function in a larger tuple uses the recursive name",
      "let (f,x) = (fun _ -> 2,(a=fun _ -> f(0), b=1)) in x.a(0)",
      [],
    ),
    check_unused(
      "A nested function uses the recursive name",
      "let (f,x) = (fun _ -> 2,(a=fun _ -> f(0))) in x.a(0)",
      [],
    ),
    check_unused(
      "A function used only by its sibling is used",
      "let (f,g,x) = (fun n -> g(n),fun n -> n,3) in f(x)",
      [],
    ),
    test_case(
      "A recursive call and an eager call go to different binders",
      `Quick,
      () => {
        let source = "let f = fun _ -> 8 in let x = 3 in let (f, x) = (fun n -> if n < 1 then x else f(n - 1), f(2)) in f(1)";
        let program = AtOnce.exp(source);
        let m = statics(program);
        switch (program.term) {
        | Let(
            outer,
            _,
            { term: Let(x, _, { term: Let(pair, _, _), _ }), _ },
          ) =>
          let bindings = Pat.bindings(pair);
          let inner = List.hd_exn(bindings).id;
          let unused = List.last_exn(bindings).id;
          let count = target =>
            List.length(
              Id.Set.to_list(Statics.Map.ids_referencing_binding(m, target)),
            )
            - 1;
          check(
            int,
            "only the eager call uses outer f",
            1,
            count(Pat.rep_id(outer)),
          );
          check(int, "call and recursion use inner f", 2, count(inner));
          check(int, "function reads outer x", 1, count(Pat.rep_id(x)));
          check(
            bool,
            "only the plain x is unused",
            true,
            List.equal(Id.equal, [unused], unused_by((id, _) => id, m)),
          );
        | _ => fail("expected nested lets")
        };
      },
    ),
    check_unused(
      "a tuple sibling names a module in a type",
      "let (m : { type T = Int }, x : m.T) = ({ type T = Int }, 1) in x",
      [],
    ),
    check_unused(
      "a list sibling names a module in a type",
      "case ? | [m : { type T = ? }, x : m.T] => x | _ => ? end",
      [],
    ),
    check_unused(
      "a cons tail names the module at the head",
      "case ? | (m : { type T = ? }) :: (xs : [m.T]) => xs | _ => ? end",
      [],
    ),
    check_unused(
      "a sibling type uses the inner of two modules",
      "let m = { type T = Int } in let (m : { type T = Bool }, x : m.T) = ({ type T = Bool }, true) in x",
      ["m"],
    ),
    check_unused(
      "an earlier sibling uses the outer of two modules",
      "let m = { type T = Int } in let (x : m.T, m : { type T = Bool }) = (1, { type T = Bool }) in x",
      ["m"],
    ),
    check_unused(
      "a module hole may use an outer variable",
      "let x = 1 in { ? }",
      [],
    ),
    check_unused(
      "a module hole may use a shadowed member",
      "{ let x = 1; ?; let x = 2 }",
      [],
    ),
    check_unused(
      "a module hole does not use a later binding",
      "{ ?; let x = 1; let x = 2 }",
      ["x"],
    ),
    check_unused(
      "a type in a nested module declaration uses its module",
      "module A = { type T = Int } in { type U = { module B : { type T = A.T } }; let y = 1 }.y",
      [],
    ),
    check_unused(
      "theorem: declaration needs no reference",
      "theorem t = true in 0",
      [],
    ),
    check_unused(
      "theorem: a variable use does not refer to a fact",
      "theorem t = true in t",
      [],
    ),
    check_unused(
      "theorem: shadowed declarations",
      "theorem t = true in theorem t = true in 0",
      [],
    ),
    check_unused(
      "theorem: a name that isn't a variable binds nothing",
      "theorem (x, y) = true in 0",
      [],
    ),
    check_unused(
      "theorem: ordinary bindings still warn",
      "let x = 1 in theorem t = true in fun y -> 0",
      ["x", "y"],
    ),
    check_unused(
      "theorem: its name does not use an outer binding",
      "let t = 1 in theorem t = true in 0",
      ["t"],
    ),
    check_unused(
      "theorem: statement uses outer binding",
      "let x = 1 in theorem t = x == x in 0",
      [],
    ),
    check_unused(
      "theorem: statement uses outer binding (name not a variable)",
      "let x = 1 in theorem (a, b) = x == x in 0",
      [],
    ),
    test_case("theorem: its name is a fact name", `Quick, () =>
      check(
        option(string),
        "the name",
        Some("t"),
        Hyp.name(theorem_name("theorem t = true in 0").user_term),
      )
    ),
    check_unused("forall: used binder", "forall (x : Int) -> x == x", []),
    check_unused("forall: unused binder", "forall (x : Int) -> true", ["x"]),
    check_unused(
      "forall: tuple partial use",
      "forall (x : Int, y : Int) -> x == x",
      ["y"],
    ),
    check_unused(
      "forall: nested binders both used",
      "forall (x : Int) -> forall (y : Int) -> x == y",
      [],
    ),
    check_unused(
      "forall: nested unused inner binder",
      "forall (x : Int) -> forall (y : Int) -> x == x",
      ["y"],
    ),
    check_unused(
      "forall: shadowed outer binder unused",
      "forall (x : Int) -> forall (x : Int) -> x == x",
      ["x"],
    ),
    check_unused(
      "forall: both shadowed binders unused",
      "forall (x : Int) -> forall (x : Int) -> true",
      ["x", "x"],
    ),
    check_unused(
      "forall: let shadows binder",
      "forall (x : Int) -> let x = 1 in x == x",
      ["x"],
    ),
    check_unused(
      "forall: bound use does not escape",
      "let x = 1 in forall (x : Int) -> x == x",
      ["x"],
    ),
    check_unused(
      "forall: free use reaches outer binding",
      "let x = 1 in forall (y : Int) -> x == y",
      [],
    ),
    check_unused(
      "forall: hole suppresses warning",
      "forall (x : Int) -> ?",
      [],
    ),
    /* ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
       LET BINDINGS
       ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━ */
    check_unused("let: used variable", "let x = 1 in x + 1", []),
    check_unused("let: unused variable", "let x = 1 in 2", ["x"]),
    check_unused(
      "let: underscore-prefixed suppresses warning",
      "let _x = 1 in 2",
      [],
    ),
    check_unused(
      "let: multiple bindings, one unused",
      "let x = 1 in let y = 2 in x",
      ["y"],
    ),
    check_unused(
      "let: multiple bindings, both unused",
      "let x = 1 in let y = 2 in 3",
      ["x", "y"],
    ),
    check_unused(
      "let: tuple destructuring, partial use",
      "let (x, y) = (1, 2) in x",
      ["y"],
    ),
    check_unused(
      "let: tuple destructuring, both used",
      "let (x, y) = (1, 2) in x + y",
      [],
    ),
    /* ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
       LET: HOLES SUPPRESS WARNINGS
       If the body contains a hole, we don't know
       what it will eventually become — it might use
       the variable. So suppress the warning.
       ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━ */
    check_unused(
      "let: hole in body suppresses warning",
      "let x = 1 in 0 + ?",
      [],
    ),
    hole_scope_law,
    check_unused(
      "let: a binder named $hole does not hide a hole",
      "let x = 1 in let $hole = 2 in ?",
      [],
    ),
    /* ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
       LET: UNDERSCORE PREFIX IN PATTERNS
       ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━ */
    check_unused(
      "let: underscore-prefixed pattern suppresses warning",
      "let _x = 1 in 2",
      [],
    ),
    /* ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
       LET: RECURSION
       A let of a function is recursive: the definition's
       uses of the let's own name are to itself, not to an
       outer binding of that name.
       ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━ */
    check_unused(
      "let rec: shadowed outer binding is unused",
      "let go = 1 in let go = fun i -> if i == 0 then 0 else go(i - 1) in go(3)",
      ["go"],
    ),
    check_unused(
      "let rec: shadowed outer binding is unused (function sugar)",
      "let f = 5 in let f(n) = if n == 0 then 0 else f(n - 1) in f(2)",
      ["f"],
    ),
    check_unused(
      "let rec: outer binding read by a recursive function is used",
      "let go = 1 in let f = fun i -> if i == 0 then go else f(i - 1) in f(3)",
      [],
    ),
    check_unused(
      "let: non-recursive shadowing reads the outer binding",
      "let x = 1 in let x = x + 1 in x",
      [],
    ),
    /* ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
       FUNCTIONS
       ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━ */
    check_unused("fun: used parameter", "fun x -> x + 1", []),
    check_unused("fun: unused parameter", "fun x -> 1", ["x"]),
    check_unused(
      "fun: underscore-prefixed parameter suppresses warning",
      "fun _x -> 1",
      [],
    ),
    /* ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
       CASE: BASIC CO-CONTEXT BEHAVIOR
       Each branch's pattern should be checked against
       only its own branch body's co-context.
       ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━ */
    check_unused(
      "case: all branches use their variable",
      "let s = 1 in case s | x => x + 1 | y => y + 2 end",
      [],
    ),
    check_unused(
      "case: one branch unused",
      "let s = 1 in case s | x => x + 1 | y => 0 end",
      ["y"],
    ),
    check_unused(
      "case: all branches unused",
      "let s = 1 in case s | x => 0 | y => 1 end",
      ["x", "y"],
    ),
    /* ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
       CASE: CO-CONTEXT INDEPENDENCE BETWEEN BRANCHES
       A variable used in branch 1 should NOT suppress
       the warning for the same-named variable in branch 2.
       ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━ */
    check_unused(
      "case: same var name, used in first branch only",
      "let s = 1 in case s | x => x | x => 0 end",
      ["x"],
    ),
    /* ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
       CASE: OUTER CO-CONTEXT PROPAGATION
       Pattern-bound variables should NOT leak into
       the outer co-context. An outer let binding that
       is only referenced inside a match branch body
       via a same-named pattern var should still be
       considered unused at the outer level.
       ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━ */
    check_unused(
      "case: outer variable shadowed by pattern, outer is unused",
      "let x = 1 in let s = 2 in case s | x => x end",
      ["x"],
    ),
    /* ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
       CASE: CONSTRUCTOR PATTERNS
       ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━ */
    check_unused(
      "case: constructor pattern, payload used",
      "type T = A(Int) + B(Int) in let s : T = A(1) in case s | A(x) => x | B(y) => y end",
      [],
    ),
    check_unused(
      "case: constructor pattern, payload unused",
      "type T = A(Int) + B(Int) in let s : T = A(1) in case s | A(x) => 0 | B(y) => 1 end",
      ["x", "y"],
    ),
    check_unused(
      "case: constructor pattern, one payload unused",
      "type T = A(Int) + B(Int) in let s : T = A(1) in case s | A(x) => x | B(y) => 0 end",
      ["y"],
    ),
    /* ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
       MODULE: EXPRESSION DOT ACCESS
       ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━ */
    check_unused(
      "module: used via expression dot access",
      "module M = { let x = 1 } in M.x",
      [],
    ),
    check_unused(
      "module: let binding used via expression dot access",
      "let m = { let x = 1 } in m.x",
      [],
    ),
    /* ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
       MODULE: QUALIFIED TYPE ACCESS
       ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━ */
    check_unused(
      "module: used via qualified type in pattern annotation",
      "module M = { type T = Int } in let x : M.T = 5 in x",
      [],
    ),
    check_unused(
      "module: a signature's own module member is not a use",
      "module P = { type T = Int } in let m : { module P : { type T = Bool }; let x : P.T } = { module P = { type T = Bool }; let x = true } in m",
      ["P"],
    ),
    check_unused(
      "module: a path before a same-named module member means the outer module",
      "module P = { type T = Int } in let m : { let x : P.T; module P : { type T = Bool } } = { let x = 1; module P = { type T = Bool } } in m",
      [],
    ),
    check_unused(
      "module: used via qualified type inside a signature literal",
      "module M = { type T = Int } in let s : { let y : M.T } = { let y = 1 } in s",
      [],
    ),
    check_unused(
      "module: used via qualified type inside a signature alias",
      "module M = { type T = Int } in type S = { let y : M.T } in let s : S = { let y = 1 } in s",
      [],
    ),
    check_unused(
      "module: used via qualified type in a module signature's type member",
      "module M = { type T = Int } in module N : { type U = M.T } = { type U = Int } in N",
      [],
    ),
    check_unused(
      "module: used via qualified type in expression ascription",
      "module M = { type T = Int } in (5 : M.T) + 0",
      [],
    ),
    check_unused(
      "module: used via qualified type in type alias",
      "module M = { type T = Int } in type D = M.T in 5",
      [],
    ),
    /* ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
       MODULE: UNUSED
       ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━ */
    check_unused(
      "module: unused module",
      "module M = { let x = 1 } in 5",
      ["M"],
    ),
    /* ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
       SIGNATURES: NO WARNINGS
       ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━ */
    check_unused(
      "sig: variables in signatures never have unused warnings",
      "let m : { let x : Int } = { let x = 1 } in m.x",
      [],
    ),
    check_unused(
      "sig: signature vars not flagged even when module is unused",
      "let m : { let x : Int } = { let x = 1 } in 5",
      ["m"],
    ),
    /* ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
       TUPLE EXTENSION: CO-CONTEXT PROPAGATION
       The ... operator should propagate co-contexts
       from both operands.
       ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━ */
    check_unused(
      "tuple extension: variable used in base of spread",
      "let x = (a=1, b=2) in x ... (a=3)",
      [],
    ),
    check_unused(
      "tuple extension: variable used in extension of spread",
      "let x = 1 in (a=1, b=2) ... (a=x)",
      [],
    ),
    check_unused(
      "tuple extension: fun param used in spread",
      "fun e -> e ... (a=1)",
      [],
    ),
    check_unused(
      "tuple extension: unused variable not in spread",
      "let x = 1 in (a=1, b=2) ... (a=3)",
      ["x"],
    ),
    check_unused(
      "tuple extension: one used one unused",
      "let x = (a=1, b=2) in let y = 1 in x ... (a=3)",
      ["y"],
    ),
    check_unused(
      "tuple extension: both operands use different variables",
      "let x = (a=1, b=2) in let y = 3 in x ... (a=y)",
      [],
    ),
    check_unused(
      "malformed label: variable used left of = in a tuple",
      "let x = 1 in (x + 1 = 2, 3)",
      [],
    ),
    check_unused(
      "malformed label: variable used left of = in a singleton",
      "let x = 1 in (x + 1 = 2)",
      [],
    ),
    check_unused(
      "malformed label: variable used as a projected label",
      "let x = 1 in (a=1).(x + 1)",
      [],
    ),
    check_unused(
      "malformed label: variable used left of = in a deferred argument",
      "let x = 1 in let f = fun (a=y, b=z) -> y + z in f(x + 1 = 2, _)",
      [],
    ),
    check_unused(
      "select_labels: variable in label position",
      {|let k = 1 in select_labels((x=2), k)|},
      [],
    ),
    check_unused(
      "group_by_label: variable in pivot position",
      {|let k = 1 in group_by_label([(x="a")], k)|},
      [],
    ),
    check_unused(
      "partial select_labels: variable in label position",
      {|let k = 1 in select_labels(_, k)|},
      [],
    ),
    check_unused(
      "livelit: a variable of its name is not read",
      "let slider = 1 in ^slider(5)",
      ["slider"],
    ),
    check_unused(
      "livelit that cannot expand: only its model reads variables",
      "let slider = 1 in let n = 2 in ^slider(n)",
      ["slider"],
    ),
    check_unused(
      "livelit that does not exist: a variable of its name is not read",
      "let foo = 1 in ^foo(5)",
      ["foo"],
    ),
    check_unused(
      "select_labels: hole in label position",
      {|let y = 1 in select_labels((x=2), ?)|},
      [],
    ),
    ...bindings_are_warned_of,
  ]
  @ [Mentions.shadowed]
  @ Mentions.law
  @ QuickAndSlow.law(
      ~quick=2,
      ~count=200,
      "lifted_warning",
      QCheck.make(~print=fst, lifted),
      lifted_warning,
    ),
);
