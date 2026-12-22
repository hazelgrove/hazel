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
  count: int,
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
    count,
    aliases,
    left: closed(rs),
    right: closed(rs),
  };
};

let source = ({ count, aliases, left, right }) =>
  Printf.sprintf(
    "%slet x : (%s) = ? in 0",
    aliases,
    [left, right, "Int", "Bool", "String"]
    /* each alias where neither, the first and the second argument differ */
    @ List.concat_map(List.init(count, ~f=alias), ~f=a =>
        [a ++ "(Int, Int)", a ++ "(Bool, Int)", a ++ "(Int, Bool)"]
      )
    |> String.concat(~sep=", "),
  );

/* Two applications of one recursive family are compared by their arguments
   (the family is taken to be injective; see [Typ.meet]), and other types by
   what they unroll to. The two agree on families that are injective: a
   difference in either argument shows in the unrolling. */
let injective = (ctx: Ctx.t, probes: list(Typ.t)): bool =>
  switch (probes) {
  | [same, ...others]
      when
        Option.is_some(
          Typ.recursive_head(Typ.weak_head_normalize(ctx, same)),
        ) =>
    List.for_all(others, ~f=other =>
      switch (
        Typ.unfold_recursive(ctx, same),
        Typ.unfold_recursive(ctx, other),
      ) {
      | (Some(ty1), Some(ty2)) => !Typ.is_consistent(ctx, ty1, ty2)
      | (Some(_) | None, _) => true
      }
    )
  /* Without probes, or if the alias is not a recursive family, no arguments
     are compared, so there is nothing to disagree on. */
  | _ => true
  };

let make = (~only_injective=false, name, prop) =>
  QCheck_alcotest.to_alcotest(
    ~speed_level=`Quick,
    QCheck.Test.make(
      ~name,
      ~count=500,
      ~max_gen=10_000,
      QCheck.make(chain, ~print=source),
      c => {
        let { ctx, ana, _ }: Info.exp =
          info_where(
            statics(parse_menhir_exp(source(c))),
            fun
            | EmptyHole => true
            /* Only the hole is sought. */
            | _ => false,
          );
        switch (Typ.weak_head_normalize(ctx, ana).term) {
        | Prod([left, right, int, bool, string, ...probes]) =>
          QCheck.assume(
            !only_injective
            || List.for_all(
                 List.chunks_of(probes, ~length=3),
                 ~f=injective(ctx),
               ),
          );
          prop(ctx, left, right, [int, bool, string]);
        /* The program annotates a tuple, so any other type is a failure. */
        | _ => QCheck.Test.fail_report("the annotation is a tuple")
        };
      },
    ),
  );

/* Families that each lead to the one before them, of which none is a loop. */
let family_chain =
  List.init(30, ~f=i =>
    Printf.sprintf("type F%d(a) = Fst(F%d(a), F%d(a)) in ", i + 1, i, i + 1)
  )
  |> String.concat
  |> Printf.sprintf(
       "type Fst(a, b) = a in type F0(a) = Fst(a, F0(a)) in %slet x : F30([Int]) = [] in x",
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
let module_chain =
  List.init(12, ~f=i =>
    Printf.sprintf("; type F%d(a) = Fst(F%d(a), F%d(a))", i + 1, i, i)
  )
  |> String.concat
  |> Printf.sprintf(
       "module M = { type Fst(a, b) = a; type F0(a) = [a]%s } in let x : M.F12(Int) = [1] in x",
     );

let tests = (
  "Statics.TypeLoops",
  [
    /* Deciding each family twice would double the work at every one. */
    Alcotest.test_case(
      "a chain of families is decided in one pass", `Quick, () =>
      List.iter([family_chain, curried_nest, module_chain], ~f=src =>
        Alcotest.check(
          Alcotest.int,
          src,
          0,
          List.length(errors(statics(parse_menhir_exp(src)))),
        )
      )
    ),
    /* So `x : T` cannot carry a value from one base type to another. */
    make(
      "a type without holes is consistent with at most one base type",
      (ctx, left, _, bases) =>
      List.count(bases, ~f=Typ.is_consistent(ctx, left)) <= 1
    ),
    make(
      "a loop has no unrolling, and any other type has one", (ctx, left, _, _) =>
      Bool.equal(
        Option.is_some(Typ.non_contractive(ctx, left)),
        Option.is_none(Typ.unfold_recursive(ctx, left)),
      )
    ),
    make(
      ~only_injective=true, "consistency is symmetric", (ctx, left, right, _) =>
      Bool.equal(
        Typ.is_consistent(ctx, left, right),
        Typ.is_consistent(ctx, right, left),
      )
    ),
    make(
      ~only_injective=true,
      "consistency agrees with normal forms",
      (ctx, left, right, bases) =>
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
  ],
);
