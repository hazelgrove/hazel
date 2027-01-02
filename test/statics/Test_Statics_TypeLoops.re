open Language;
open Test_Statics_Prelude;

let parse_menhir_exp = Test_Statics_ParameterizedTypes.parse_menhir_exp;

/* Recursive types, and definitions that only lead back to themselves, which are
   `?` (Definition.is_contractive), over random chains of aliases

     type A0(t, u) = … in type A1(t, u) = … in …

   whose definitions may be a parameter, a type former, a projection, or an
   application of an earlier alias or of the alias itself. Many are not
   contractive. No hole is written. */

let alias = Printf.sprintf("A%d");

/* A type over [vars] and the aliases A0 to A[count - 1]. */
let rec typ = (~vars, ~count, fuel, rs): string => {
  open QCheck.Gen;
  let sub = typ(~vars, ~count, fuel - 1);
  let leaf = oneof_list(vars @ ["Int"]);
  let applied = rs => {
    let head = alias(int_bound(count - 1, rs));
    Printf.sprintf("%s(%s, %s)", head, sub(rs), sub(rs));
  };
  let projected = rs => Printf.sprintf("(l=%s, m=%s)..l", sub(rs), sub(rs));
  let list = rs => "[" ++ sub(rs) ++ "]";
  fuel <= 0
    ? leaf(rs)
    : oneof_weighted(
        [(2, leaf), (1, projected), (1, list)]
        @ (count > 0 ? [(4, applied)] : []),
        rs,
      );
};

type chain = {
  aliases: list(string),
  left: string,
  right: string,
};

let binder = i => alias(i) ++ "(t, u)";
let declaration = (i, rhs) =>
  Printf.sprintf("type %s = %s in ", binder(i), rhs);

let chain: QCheck.Gen.t(chain) = rs => {
  let count = QCheck.Gen.int_range(1, 4, rs);
  let aliases =
    List.init(count, ~f=i =>
      declaration(i, typ(~vars=["t", "u"], ~count=i + 1, 2, rs))
    );
  let closed = typ(~vars=["Bool"], ~count, 2);
  {
    aliases,
    left: closed(rs),
    right: closed(rs),
  };
};

let source = ({ aliases, left, right }) =>
  Printf.sprintf(
    "%slet x : (%s) = ? in 0",
    String.concat(aliases),
    [left, right, "Int", "Bool", "String"] |> String.concat(~sep=", "),
  );

/* The annotation on the only hole in the generated program. */
let at_hole = infos => {
  let { ctx, ana, _ }: Info.exp =
    info_where(
      infos,
      fun
      | EmptyHole => true
      /* Only the hole is sought. */
      | _ => false,
    );
  (ctx, ana);
};

let alias_uses = ({ aliases, _ }) => {
  let uses = List.mapi(aliases, ~f=(i, _) => alias(i) ++ "(Int, Bool)");
  Printf.sprintf(
    "%slet x : (%s, Int) = ? in 0",
    String.concat(aliases),
    String.concat(uses, ~sep=", "),
  );
};

let loops = QuickAndSlow.aim(~minimum=1, "self-only aliases");
let inherited =
  QuickAndSlow.aim(
    "aliases inheriting an unknown without a mark of their own",
  );

/* Each generated name is fresh. A literal re-export must therefore
   name a missing outer alias, never a cycle. */
let check_alias = (~marks, ~declaration_text, ~after_unknown, i, unknown) => {
  let has = mark => List.mem(marks, mark, ~equal=equal_mark);
  let loop = has(Mark.TypOnlyItself(alias(i)));
  let free = has(Mark.TypFreeTypeVariable(alias(i)));
  if (String.equal(declaration_text, declaration(i, binder(i)))) {
    free
    && !loop
    && unknown
    || QCheck.Test.fail_reportf("%s must be an unbound re-export", alias(i));
  } else if (free) {
    QCheck.Test.fail_reportf("%s unexpectedly unbound", alias(i));
  } else if (loop) {
    QuickAndSlow.reach(loops);
    unknown || QCheck.Test.fail_reportf("%s is marked but known", alias(i));
  } else if (unknown && after_unknown) {
    QuickAndSlow.reach(inherited);
    true;
  } else {
    !unknown
    || QCheck.Test.fail_reportf("%s is unknown without a mark", alias(i));
  };
};

/* The first unknown is marked at a cycle or an unbound re-export. */
let first_unknown_is_marked = ({ aliases, _ } as chain) => {
  let infos = statics_unchecked(parse_menhir_exp(alias_uses(chain)));
  let (ctx, ana) = at_hole(infos);
  let marks = marked(infos) |> List.concat_map(~f=Info.marks_of);
  switch (Typ.view(ctx, ana)) {
  | Prod(entries) when List.length(entries) == List.length(aliases) + 1 =>
    let unknown =
      List.map(entries, ~f=entry =>
        Typ.is_unknown(ctx, TupleEntry.value(entry))
      );
    let first = List.findi(unknown, ~f=(_, u) => u);
    List.take(unknown, List.length(aliases))
    |> List.for_alli(~f=(i, u) =>
         check_alias(
           ~marks,
           ~declaration_text=List.nth_exn(aliases, i),
           ~after_unknown=Option.exists(first, ~f=((j, _)) => j < i),
           i,
           u,
         )
       );
  /* Every alias has an entry before the final Int. */
  | _ => QCheck.Test.fail_report("the annotation is a tuple")
  };
};

let make = (~contractive=false, name, prop) =>
  QuickAndSlow.law(
    ~quick=30,
    ~count=500,
    name,
    QCheck.make(chain, ~print=source),
    c => {
      let infos = statics_unchecked(parse_menhir_exp(source(c)));
      if (contractive) {
        QCheck.assume(List.is_empty(errors(infos)));
      };
      let (ctx, ana) = at_hole(infos);
      switch (Typ.written_term(Typ.head(ctx, ana))) {
      | Prod(entries) =>
        switch (List.map(entries, ~f=TupleEntry.value)) {
        | [left, right, int, bool, string] =>
          prop(ctx, left, right, [int, bool, string])
        | _ => QCheck.Test.fail_report("the annotation has five types")
        }
      /* The program annotates a tuple, so any other type is a failure. */
      | _ => QCheck.Test.fail_report("the annotation is a tuple")
      };
    },
  );

/* How a type is seen through recursion (Typ.head), over chains of
   aliases that take their arguments in every way there is, and name entries of
   recursive tuples. */
type style =
  /* `type A(t, u) = …` */
  | Together
  /* `type A = abs t -> abs u -> …` */
  | Curried
  /* `type A = B(…)` or `B(…, _)`, which lacks the last argument. */
  | Partial;

let seen_through: QCheck.Gen.t(string) = rs => {
  open QCheck.Gen;
  let pick = xs => oneof_list(xs, rs);
  let use = ((name, style), x, y) =>
    switch (style) {
    | Together => Printf.sprintf("%s(%s, %s)", name, x(), y())
    | Curried => Printf.sprintf("%s(%s)(%s)", name, x(), y())
    | Partial => Printf.sprintf("%s(%s)", name, y())
    };
  let rec typ = (~vars, ~aliases, fuel): string => {
    let sub = () => typ(~vars, ~aliases, fuel - 1);
    switch (fuel == 0 ? 0 : int_bound(7, rs)) {
    | 0
    | 1 => pick(["Int", ...vars])
    | 2 => "[" ++ sub() ++ "]"
    | 3 => Printf.sprintf("(l=%s, m=%s)", sub(), sub())
    | 4 =>
      /* A type takes two dots. Also try a mistaken module selection. */
      let dot = pick(["..", "..", "..", "."]);
      Printf.sprintf("(%s)%s%s", sub(), dot, pick(["l", "m"]));
    | _ => List.is_empty(aliases) ? "Int" : use(pick(aliases), sub, sub)
    };
  };
  let rec chain = (aliases, n) => {
    let name = alias(n);
    let partial =
      List.filter(aliases, ~f=((_, style)) => !Poly.equal(style, Partial));
    let style =
      pick([Together, Curried, ...List.is_empty(partial) ? [] : [Partial]]);
    let here = [(name, style), ...aliases];
    let body = vars => typ(~vars, ~aliases=here, 2);
    let def =
      switch (style) {
      | Together => Printf.sprintf("%s(t, u) = %s", name, body(["t", "u"]))
      | Curried =>
        Printf.sprintf("%s = abs t -> abs u -> %s", name, body(["t", "u"]))
      | Partial =>
        switch (pick(partial)) {
        | (of_, Together) =>
          Printf.sprintf("%s = %s(%s, _)", name, of_, body([]))
        | (of_, Curried | Partial) =>
          Printf.sprintf("%s = %s(%s)", name, of_, body([]))
        }
      };
    Printf.sprintf("type %s in ", def)
    ++ (
      n == 0
        ? Printf.sprintf(
            "let x : (%s) = ? in 0",
            typ(~vars=[], ~aliases=here, 3),
          )
        : chain(here, n - 1)
    );
  };
  chain([], int_range(0, 3, rs));
};

let annotation = src => at_hole(statics(parse_menhir_exp(src)));

/* Taking the head again leaves it unchanged. */
let stable_head = (ctx, shape) => Typ.equal(shape, Typ.head(ctx, shape));

/* Matching sees the same head. */
let same_head = (ctx, ty, shape) =>
  Typ.fast_equal(shape, MatchedTyp.head(ctx, ty));

/* No unfolding, application or selection remains at the head. */
let reduced = shape =>
  switch (Typ.written_term(shape)) {
  | Rec(_)
  | TypParamAp(_)
  | Path(_)
  | ProdProjection(_)
  | ProdExtension(_) => false
  | _ => true
  };

/* There are no module values in these programs, so a single dot at the
   head of the annotation must give an unknown type. */
let wrong_dot_is_unknown = (ty, shape) =>
  switch (Typ.written_term(Typ.strip_wrappers(ty))) {
  | Path(Select(_, TypeStep, _)) => Typ.written_unknown(shape)
  | _ => true
  };

let exposed =
  QuickAndSlow.law(
    ~quick=30,
    ~count=500,
    "a type seen through recursion is not recursive, and is reduced",
    QCheck.make(seen_through, ~print=Fn.id),
    src => {
      let (ctx, ty) = annotation(src);
      /* It ends, which it would not if a projection were unfolded within
         the type it projects from. */
      ignore(Typ.normalize(ctx, ty): Typ.t);
      let shape = Typ.head(ctx, ty);
      let check = (name, ok) =>
        ok
        || QCheck.Test.fail_report(name ++ ": " ++ Typ.pretty_print(shape));
      check("stable head", stable_head(ctx, shape))
      && check("same head when matching", same_head(ctx, ty, shape))
      && check("reduced head", reduced(shape))
      && check(
           "a single dot gives an unknown type",
           wrong_dot_is_unknown(ty, shape),
         );
    },
  );

/* Families that each lead to the one before them, of which none is a loop. */
let family_chain = n =>
  List.init(n, ~f=i =>
    Printf.sprintf("type F%d(a) = Fst(F%d(a), F%d(a)) in ", i + 1, i, i + 1)
  )
  |> String.concat
  |> Printf.sprintf(
       "type Fst(a, b) = a in type F0(a) = Fst(a, F0(a)) in %slet x : F%d([Int]) = [] in x",
       _,
       n,
     );

/* A curried family applied to itself, 2^5 deep. */
let curried_nest =
  List.init(5, ~f=i =>
    Printf.sprintf("type A%d(z) = A%d(A%d(z)) in ", i + 1, i, i)
  )
  |> String.concat
  |> Printf.sprintf(
       "type Fst(a, b) = a in type C = abs a -> abs b -> Fst(a, C(a)(b)) in type A0(z) = C(z)(Int) in %stype D(z) = A5([D(z)]) in let x : D(Int) = [] in x",
     );

/* The same in a module, each type using the one before it twice. What a
   module exports keeps its applications (TypeDecl.bind_constructors), but
   not those in their arguments, which would double at every type. */
let module_chain = n =>
  List.init(n, ~f=i =>
    Printf.sprintf("; type F%d(a) = Fst(F%d(a), F%d(a))", i + 1, i, i)
  )
  |> String.concat
  |> Printf.sprintf(
       "module M = { type Fst(a, b) = a; type F0(a) = [a]%s } in let x : M.F%d(Int) = [1] in x",
       _,
       n,
     );

/* A type function that gives itself, so that it takes arguments without end. It
   is an error, and unknown. */
let endless = [
  "type T = abs a -> T in let x : T(Int) = ? in x",
  "type T(a) = abs b -> T(a) in let x : T(Int)(Bool) = ? in x",
  "type T = abs a -> abs b -> T(b) in let x : T(Int)(Bool)(Int) = ? in x",
  "module M = { type T = abs a -> T } in let x : M.T(Int) = ? in x",
  "type T = abs a -> T in let x : T(Int) = ? in let y : T(Bool) = x in y",
];

let has_no_errors = src =>
  Alcotest.check(
    Alcotest.int,
    src,
    0,
    List.length(errors(statics(parse_menhir_exp(src)))),
  );

/* A type whose head is found through twenty entries, and a use of it. Every check
   says the same, whatever was found of it before. */
let through_entries = {
  let chain =
    List.init(20, ~f=i => Printf.sprintf(", c%d=[T..c%d]", i + 1, i))
    |> String.concat;
  let definition = Printf.sprintf("type T = (c0=Int%s) in ", chain);
  let at_each_check = (name, errors_each_time) =>
    List.map(
      [
        (
          "right",
          "let f : T..c20 -> Int = fun _ -> 0 in let _ = f([]) in 1",
          [],
        ),
        (
          "wrong",
          "let f : T..c20 -> Int = fun _ -> 0 in let _ = f(true) in 1",
          ["T..c20 but got inconsistent type Bool"],
        ),
        (
          "wrong, of an entry before it",
          "let v : T..c18 = true in 1",
          ["T..c18 but got inconsistent type Bool"],
        ),
        (
          "wrong, of an entry that takes it",
          "let f : (T..c20, T..c2) -> Int = fun _ -> 0 in let _ = f((1, true)) in 1",
          [
            "T..c20 but got inconsistent type Int",
            "T..c2 but got inconsistent type Bool",
          ],
        ),
      ],
      ~f=((use, text, expected)) =>
      Alcotest.test_case(
        "a type through twenty entries, " ++ name ++ ": a use that is " ++ use,
        `Quick,
        () => {
          let errors = errors_each_time(text);
          Alcotest.(check(list(list(string))))(
            text,
            List.map(errors, ~f=_ => List.hd_exn(errors)),
            errors,
          );
          let is_expected = (e, substring) =>
            String.is_substring(e, ~substring);
          Alcotest.(check(bool))(
            String.concat(~sep="\n", List.hd_exn(errors)),
            true,
            List.equal(is_expected, List.hd_exn(errors), expected),
          );
        },
      )
    );
  let in_a_signature =
    Alcotest.test_case(
      "a signature with types through twenty entries, checked four times",
      `Quick,
      () => {
        let entries =
          List.init(20, ~f=i =>
            Printf.sprintf(
              "type c%d=[S..c%d]; let v%d : S..c%d",
              i + 1,
              i,
              i + 1,
              i + 1,
            )
          )
          |> String.concat(~sep="; ");
        List.iter(
          ["[v, true]", "f(v)", "case v | [a] => a | _ => 1 end"],
          ~f=text => {
            let errors = {
              let (ctx, _) =
                annotation(
                  Printf.sprintf(
                    "type S = {type c0=Int; %s} in fun (f : S -> Int, v : S) -> ?",
                    entries,
                  ),
                );
              errors_each_time(~ctx, parse_menhir_exp(text));
            };
            Alcotest.(check(list(list(string))))(
              text,
              List.map(errors, ~f=_ => List.hd_exn(errors)),
              errors,
            );
          },
        );
      },
    );
  [in_a_signature]
  @ at_each_check("checked four times", text =>
      errors_each_time(parse_menhir_exp(definition ++ text))
    )
  @ at_each_check("checked four times in one scope", text => {
      let (ctx, _) = annotation(definition ++ "?");
      errors_each_time(~ctx, parse_menhir_exp(text));
    })
  @ at_each_check("and three keys", text => {
      let z =
        Test_Editing.parse_zipper("let k = 1¦ in " ++ definition ++ text);
      let typed =
        List.folding_map(
          ["2", "3", "4"],
          ~init=z,
          ~f=(z, key) => {
            let z = EditorWork.perform(z, [Insert(key)]);
            (z, z);
          },
        );
      List.map([z, ...typed], ~f=z =>
        Haz3lcore.ErrorPrint.all(EditorWork.statics(z).info_map)
      );
    });
};

/* A long way down a type is no error, wherever it is gone. */
let (long_chains, shorter_chains) = {
  let chain = (name, last, n) =>
    Printf.sprintf(
      "type %s = (%s, s%d=([%s], %s..s0)) in ",
      name,
      List.init(n, ~f=i =>
        Printf.sprintf("s%d=([%s..s%d], %s..s0)", i, name, i + 1, name)
      )
      |> String.concat(~sep=", "),
      n,
      last,
      name,
    );
  let both = n => chain("A", "Int", n) ++ chain("B", "String", n);
  let row = (~speed=`Quick, name, program, said) =>
    Alcotest.test_case(name, speed, () =>
      Alcotest.(check(bool))(
        said,
        true,
        statics(parse_menhir_exp(program))
        |> Haz3lcore.ErrorPrint.all
        |> List.exists(~f=String.is_substring(~substring=said)),
      )
    );
  /* [a] is used 24 calls further on, and [c] nowhere. */
  let calls = (a, c) =>
    Printf.sprintf(
      "type R = {%s; type s24(a, c) = (a, R..s0(a, c))} in fun (x : R..s0(Int, Int)) -> (x : R..s0(%s, %s))",
      List.init(24, ~f=i =>
        Printf.sprintf("type s%d(a, c) = [R..s%d(a, c)]", i, i + 1)
      )
      |> String.concat(~sep="; "),
      a,
      c,
    );
  let long = [
    Alcotest.test_case(
      "an argument that is used nowhere in 24 calls", `Slow, () =>
      Alcotest.(check(list(string)))(
        "no error",
        [],
        statics(parse_menhir_exp(calls("Int", "Bool")))
        |> Haz3lcore.ErrorPrint.all,
      )
    ),
    row(
      ~speed=`Slow,
      "an argument that is used after 24 calls",
      calls("Bool", "Int"),
      "inconsistent",
    ),
    row(
      ~speed=`Slow,
      "two types that differ after 50 entries",
      both(50) ++ "fun (x : A..s0) -> (x : B..s0)",
      "inconsistent",
    ),
    row(
      ~speed=`Slow,
      "two types that differ after 95 entries",
      both(95) ++ "fun (x : A..s0) -> (x : B..s0)",
      "inconsistent",
    ),
    row(
      ~speed=`Slow,
      "a function after 100 entries",
      chain("A", "Int -> Int", 100) ++ "fun (x : A..s0) -> x == x",
      "has no equality",
    ),
    row(
      ~speed=`Slow,
      "a function after 200 entries",
      chain("A", "Int -> Int", 200) ++ "fun (x : A..s0) -> x == x",
      "has no equality",
    ),
  ];
  /* The same at a size for the quick run. */
  let shorter = [
    /* Its message says where they differ, which takes as long again. */
    Alcotest.test_case("two types that differ after 5 entries", `Quick, () =>
      Alcotest.(check(int))(
        "errors",
        1,
        both(5)
        ++ "fun (x : A..s0) -> (x : B..s0)"
        |> parse_menhir_exp
        |> statics
        |> Test_Statics_Prelude.errors
        |> List.length,
      )
    ),
    row(
      "a function after 30 entries",
      chain("A", "Int -> Int", 30) ++ "fun (x : A..s0) -> x == x",
      "has no equality",
    ),
  ];
  (long, shorter);
};

let tests = (
  "Statics.TypeLoops",
  [
    Alcotest.test_case(
      "a path through a recursive sibling stays folded", `Quick, () =>
      List.iter(
        [
          "type R = { module Self : R; type T = [Self.T] } in let x : R..T = ? in 0",
          "type R = { type Self = Bool; module Self : R; type T = [Self.Self.T] } in let x : R..T = ? in 0",
          "type R(a) = { module Self : R([a]); type T = (a, [Self.Self.T]) } in let x : R(Int)..T = ? in 0",
        ],
        ~f=src => {
          has_no_errors(src);
          let (ctx, ty) = annotation(src);
          Alcotest.check(
            Alcotest.bool,
            src,
            true,
            Option.is_some(Typ.folded(ctx, Typ.normalize(ctx, ty))),
          );
        },
      )
    ),
    /* So one text is asked once whether it comes back (Question.first_staying). F and T
       come back, and are given last to a text that was met before with another. */
    Alcotest.test_case(
      "what applies or extends a parameter is unknown, whatever it is given",
      `Quick,
      () => {
        let apply = "type F(a) = (a, F(a)) in type Ap(f) = f(Int) in ";
        let extend = "type T = (t=T) in type E(a) = a ... (y=Int) in ";
        let functor_ = "module Q = { type F(a) = (a, F(a)) } in let g = fun (x : { type F(a) = ? }) -> { type T = x.F(Int) } in module R = g(Q) in module P = { type F(a) = R.T } in module S = g(P) in ";
        List.iter(
          [
            apply ++ "let x : Ap(F) = ? in 0",
            apply ++ "let x : Ap(abs a -> Ap(F)) = ? in 0",
            extend ++ "let x : E(T) = ? in 0",
            extend ++ "let x : E(E(T)) = ? in 0",
            functor_ ++ "let x : R.T = ? in 0",
            functor_ ++ "let x : S.T = ? in 0",
          ],
          ~f=src => {
            let (ctx, ty) = annotation(src);
            Alcotest.(check(bool))(
              src,
              true,
              Typ.written_unknown(Typ.normalize(ctx, ty)),
            );
          },
        );
      },
    ),
    Alcotest.test_case(
      "a projection after applying a recursive member stays folded", `Quick, () =>
      List.iter(
        [
          {|type R = { type F(a) = { type T = (a, Option(R..F(a)..T)); let x : T } } in
fun (m : R..F(Int)) -> m.x|},
          {|type R = { type F(a) = { type G(b) = { type T = (a, b, Option(R..F(a)..G(b)..T)) } } } in
let x : R..F(Int)..G(Bool)..T = (1, true, None) in x|},
        ],
        ~f=has_no_errors,
      )
    ),
    Alcotest.test_case(
      "one unfolding of what grows is stopped, and says so", `Quick, () =>
      List.iter(
        [
          {|type F(a) = { let x : a; let m : F([a]) } in
type G(a) = { let x : a; let m : { let x : [a]; let m : G([ [a] ]) } } in
let f : F(Int) = ? in let g : G(Int) = f in g|},
          {|type R = { type F(a) = (a, Option(R..F([a]))) } in
type S = { type G(a) = (a, Option(([a], Option(S..G([ [a] ]))))) } in
let f : R..F(Int) = (1, None) in let g : S..G(Int) = f in g|},
        ],
        ~f=src =>
        Alcotest.check(
          Alcotest.(list(bool)),
          src,
          [true],
          statics(parse_menhir_exp(src))
          |> Haz3lcore.ErrorPrint.all
          |> List.map(
               ~f=String.is_substring(~substring="Hazel stopped comparing"),
             ),
        )
      )
    ),
    Alcotest.test_case("a seal keeps recursive submodules folded", `Quick, () =>
      List.iter(
        [
          "type R={type T; module S:R} in fun (m:R) -> (module Q:R={type T=m.T;module S=m.S} in Q)",
          "type R(a)={type T; module S:R([a])} in fun (m:R(Int)) -> (module Q:R(Int)={type T=m.T;module S=m.S} in Q)",
          {|type Stream = { type T = Int; let cur : T; let next : () -> Stream } in
let mk = fix (f : Int -> Stream) -> fun (n : Int) -> ({
  type T = Int; let cur = n; let next() = f(n + 1)
} : Stream) in
let x : mk(1).T = mk(1).cur in x|},
        ],
        ~f=has_no_errors,
      )
    ),
    Alcotest.test_case(
      "a type function that gives itself is unknown", `Quick, () =>
      List.iter(
        endless,
        ~f=src => {
          let (ctx, ty) = annotation(src);
          Alcotest.check(
            Alcotest.bool,
            src,
            true,
            Typ.is_consistent(ctx, ty, Atom(Int) |> Typ.temp),
          );
        },
      )
    ),
    Alcotest.test_case(
      "A blocked path does not expand its own prefix", `Quick, () =>
      List.iter(
        ["A..x..y", "A..x..y(_)(Int)"],
        ~f=body => {
          let src = "type A = (x=(y=" ++ body ++ ")) in let a : A..x = ? in 0";
          let (ctx, typ) = annotation(src);
          let normal = Typ.normalize(ctx, typ);
          let products = ref(0);
          TypWalk.each(
            ty =>
              switch (Typ.written_term(ty)) {
              | Prod(_) => incr(products)
              /* Count the products only. */
              | _ => ()
              },
            normal,
          );
          /* One for x, and at most the two in A at the start of the
             blocked projection. */
          Alcotest.check(Alcotest.bool, src, true, products^ <= 3);
        },
      )
    ),
    Alcotest.test_case(
      "A blocked field never needs a discarded sibling", `Quick, () =>
      List.iter(
        ["(x=A..b,y=A..a)..x", "((x=A..b) ... (y=A..a))..x"],
        ~f=body => {
          let src =
            "type A = (a=[" ++ body ++ "], b=A..b) in let x : A..a = ? in 0";
          let normal = src => {
            let (ctx, typ) = annotation(src);
            Typ.normalize(ctx, typ);
          };
          let expected =
            normal("type A = (a=[A..b], b=A..b) in let x : A..a = ? in 0");
          let actual = normal(src);
          Alcotest.check(
            Alcotest.bool,
            Typ.pretty_print(actual),
            true,
            Typ.fast_equal(expected, actual),
          );
        },
      )
    ),
    Alcotest.test_case(
      "A reference through an argument to a bad callee stays finite",
      `Quick,
      () => {
        let src = "type A = (f=rec R -> Int(Int)(R), x=(rec S -> (y=A..f(A..x)))..y) in let x : A..x = ? in 0";
        let (ctx, typ) = annotation(src);
        let normal = Typ.normalize(ctx, typ);
        Alcotest.check(
          Alcotest.bool,
          src,
          true,
          Typ.fast_equal(normal, Typ.normalize(ctx, normal)),
        );
      },
    ),
    /* Deciding each family twice would double the work at every one. */
    Test_TypWalk.at_once(
      ~count=TypWalk.work,
      ~n=3,
      "a chain of families is decided in one pass",
      n =>
      has_no_errors(family_chain(n))
    ),
    Test_TypWalk.at_once(
      ~count=TypWalk.work,
      ~n=5,
      "a chain of families in a module is decided in one pass",
      n =>
      has_no_errors(module_chain(n))
    ),
    Alcotest.test_case(
      "longer chains of families, and a curried one, are decided in one pass",
      `Slow,
      () =>
      List.iter(
        [family_chain(30), curried_nest, module_chain(12)],
        ~f=has_no_errors,
      )
    ),
  ]
  @ List.concat([
      /* So `x : T` cannot carry a value from one base type to another. */
      make(
        ~contractive=true,
        "a type without holes is consistent with at most one base type",
        (ctx, left, _, bases) =>
        List.count(bases, ~f=Typ.is_consistent(ctx, left)) <= 1
      ),
      exposed,
      QuickAndSlow.law(
        ~quick=15,
        ~parts=4,
        ~count=500,
        ~aims=[loops, inherited],
        "a loop is unknown and the first unknown alias is marked",
        QCheck.make(chain, ~print=alias_uses),
        first_unknown_is_marked,
      ),
      make("consistency is symmetric", (ctx, left, right, _) =>
        Bool.equal(
          Typ.is_consistent(ctx, left, right),
          Typ.is_consistent(ctx, right, left),
        )
      ),
      make("consistency agrees with normal forms", (ctx, left, right, bases) =>
        List.for_all([right, ...bases], ~f=other =>
          Bool.equal(
            Typ.is_consistent(ctx, left, other),
            Typ.is_consistent(
              ctx,
              Typ.normalize(ctx, left),
              Typ.normalize(ctx, other),
            ),
          )
        )
      ),
    ])
  @ through_entries
  @ long_chains
  @ shorter_chains,
);
