open Language;
open Test_Statics_Prelude;

let parse_menhir_exp = Test_Statics_ParameterizedTypes.parse_menhir_exp;

/* Recursive types and the loops among them (Typ.non_contractive), over
   random chains of aliases

     type A0(t, u) = … in type A1(t, u) = … in …

   whose definitions may be a parameter, a type former, a projection, or an
   application of an earlier alias or of the alias itself. Many are loops, and
   none contains a hole. */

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
  let projected = rs => Printf.sprintf("(l=%s, m=%s).l", sub(rs), sub(rs));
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
  aliases: string,
  left: string,
  right: string,
};

let chain: QCheck.Gen.t(chain) = rs => {
  let count = QCheck.Gen.int_range(1, 4, rs);
  let aliases =
    List.init(count, ~f=i =>
      Printf.sprintf(
        "type %s(t, u) = %s in ",
        alias(i),
        typ(~vars=["t", "u"], ~count=i + 1, 2, rs),
      )
    )
    |> String.concat;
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
    aliases,
    [left, right, "Int", "Bool", "String"] |> String.concat(~sep=", "),
  );

let make = (name, prop) =>
  QuickAndSlow.law(
    ~quick=30,
    ~count=500,
    name,
    QCheck.make(chain, ~print=source),
    c => {
      let { ctx, ana, _ }: Info.exp =
        info_where(
          statics_unchecked(parse_menhir_exp(source(c))),
          fun
          | EmptyHole => true
          /* Only the hole is sought. */
          | _ => false,
        );
      switch (Typ.weak_head_normalize(ctx, ana).term) {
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

/* How a type is seen through recursion (Typ.unfold_recursive), over chains of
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
    | 4 => Printf.sprintf("(%s).%s", sub(), pick(["l", "m"]))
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

let annotation = (src: string): (Ctx.t, Typ.t) => {
  let { ctx, ana, _ }: Info.exp =
    info_where(
      statics(parse_menhir_exp(src)),
      fun
      | EmptyHole => true
      /* Only the hole is sought. */
      | _ => false,
    );
  (ctx, ana);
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
      switch (Typ.unfold_recursive(ctx, ty)) {
      | None => Option.is_some(Typ.non_contractive(ctx, ty))
      | Some(shape) =>
        Option.is_none(Typ.recursive_head(shape))
        && Typ.equal(shape, Typ.weak_head_normalize(ctx, shape))
        && Typ.fast_equal(shape, MatchedTyp.head(ctx, ty))
        && (
          switch (Typ.term_of(shape)) {
          | TypParamAp(_)
          | ProdProjection(_)
          | ProdExtension(_) => false
          /* Any form that does not reduce is a shape. */
          | _ => true
          }
        )
      };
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

/* A type function that gives itself, so that it takes arguments without end. */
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

let tests = (
  "Statics.TypeLoops",
  [
    Alcotest.test_case(
      "a type function that gives itself is compared in finite time",
      `Quick,
      () =>
      List.iter(
        endless,
        ~f=src => {
          let (ctx, ty) = annotation(src);
          Alcotest.check(
            Alcotest.bool,
            src,
            false,
            Typ.is_consistent(ctx, ty, Atom(Int) |> Typ.temp),
          );
        },
      )
    ),
    Alcotest.test_case(
      "A blocked path does not expand its own prefix", `Quick, () =>
      List.iter(
        ["A.x.y", "A.x.y(_)(Int)"],
        ~f=body => {
          let src = "type A = (x=(y=" ++ body ++ ")) in let a : A.x = ? in 0";
          let (ctx, typ) = annotation(src);
          let normal = Typ.normalize(ctx, typ);
          let products = ref(0);
          TypWalk.each(
            ty =>
              switch (ty.term) {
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
        ["(x=A.b,y=A.a).x", "((x=A.b) ... (y=A.a)).x"],
        ~f=body => {
          let src =
            "type A = (a=[" ++ body ++ "], b=A.b) in let x : A.a = ? in 0";
          let normal = src => {
            let (ctx, typ) = annotation(src);
            Typ.normalize(ctx, typ);
          };
          let expected =
            normal("type A = (a=[A.b], b=A.b) in let x : A.a = ? in 0");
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
        let src = "type A = (f=rec R -> Int(Int)(R), x=(rec S -> (y=A.f(A.x))).y) in let x : A.x = ? in 0";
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
        "a type without holes is consistent with at most one base type",
        (ctx, left, _, bases) =>
        List.count(bases, ~f=Typ.is_consistent(ctx, left)) <= 1
      ),
      exposed,
      make(
        "a loop has no unrolling, and any other type has one",
        (ctx, left, _, _) =>
        Bool.equal(
          Option.is_some(Typ.non_contractive(ctx, left)),
          Option.is_none(Typ.unfold_recursive(ctx, left)),
        )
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
      /* A type alias carries a NonContractive warning iff its recursive
         definition loops. */
      QuickAndSlow.law(
        ~quick=30,
        ~count=500,
        "a type alias warns NonContractive iff it loops",
        QCheck.make(chain, ~print=source),
        c => {
          let map = statics_unchecked(parse_menhir_exp(source(c)));
          let final_ctx =
            info_where(
              map,
              fun
              | EmptyHole => true
              /* Only the hole is sought. */
              | _ => false,
            ).
              ctx;
          let is_non_contractive_warning =
            fun
            | Warning.TPat(NonContractive(_)) => true
            | Warning.Pat(_)
            | Warning.Typ(_) => false;
          Id.Map.for_alli(map, ~f=(~key as id, ~data as info) =>
            switch (info) {
            | Info.InfoTPat({ user_term, warnings, _ })
                when Id.equal(id, Info.id_of(info)) =>
              switch (user_term.term) {
              | Param(head, _) =>
                switch (TPat.head_name_of(head)) {
                | None => true
                | Some(name) =>
                  switch (
                    Ctx.lookup_in_term(final_ctx, name)
                    |> Option.bind(~f=Ctx.lookup_tvar_entry(final_ctx))
                  ) {
                  | Some({ kind: Singleton(def), _ }) =>
                    /* Only a recursive alias whose own binder is non-contractive
                       gets the NonContractive warning; a plain alias referring to
                       an earlier looping alias does not re-warn. */
                    let rec is_own_rec = (t: Typ.t) =>
                      switch (t.term) {
                      | TypAbs(_, body) => is_own_rec(body)
                      | Rec(tp, _) =>
                        Option.equal(
                          String.equal,
                          Option.map(
                            TPat.tyvar_of_utpat(tp),
                            ~f=TyVar.written,
                          ),
                          Some(TyVar.written(name)),
                        )
                      | _ => false
                      };
                    let expected =
                      is_own_rec(def)
                      && Option.is_some(Typ.non_contractive(final_ctx, def));
                    let actual =
                      List.exists(warnings, ~f=is_non_contractive_warning);
                    Bool.equal(expected, actual);
                  | Some({ kind: Abstract | Called(_), _ })
                  | None => true
                  }
                }
              | Var(_)
              | Tuple(_)
              | Parens(_)
              | EmptyHole
              | Invalid(_)
              | MultiHole(_) => true
              }
            | InfoExp(_)
            | InfoPat(_)
            | InfoTyp(_)
            | InfoTPat(_)
            | InfoMod(_)
            | InfoSig(_)
            | InfoMPat(_)
            | InfoLabel(_)
            | InfoDrv(_)
            | Secondary(_) => true
            }
          );
        },
      ),
    ]),
);
