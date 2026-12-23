open Alcotest;
open Language;

let equal_match_result =
    (r1: PatternMatch.match_result, r2: PatternMatch.match_result): bool => {
  let by_name =
    List.sort(~compare=((x, _), (y, _)) => String.compare(x, y));
  switch (r1, r2) {
  | (DoesNotMatch, DoesNotMatch) => true
  | (IndetMatch, IndetMatch) => true
  | (Matches(env1), Matches(env2)) =>
    List.equal(
      Environment.equal_binding(Language.Exp.fast_equal),
      by_name(env1),
      by_name(env2),
    )
  | (DoesNotMatch, IndetMatch | Matches(_))
  | (IndetMatch, DoesNotMatch | Matches(_))
  | (Matches(_), DoesNotMatch | IndetMatch) => false
  };
};

let match_result = testable(PatternMatch.pp_match_result, equal_match_result);

let matches = (pat: Pat.t, exp: Exp.t): PatternMatch.match_result =>
  PatternMatch.matches(Util.Id.Map.empty, pat, exp).matches;

/* Laws of matching a value against a pattern with holes, on random values and
   patterns of one type. */
module Laws = {
  open IdTagged.FreshGrammar;

  type ty =
    | Int
    | Bool
    | Sum
    | List(ty)
    | Pair(ty, ty);

  type pat =
    | Leaf(Language.Pat.t)
    | Node(list(Language.Pat.t) => Language.Pat.t, list(pat))
    /* Some form of hole, and patterns of its type to fill it with */
    | Hole(Language.Pat.t, list(pat));

  let num_fillings = 4;

  let rec to_pat =
          (~hole: (Language.Pat.t, list(pat)) => Language.Pat.t, p: pat)
          : Language.Pat.t =>
    switch (p) {
    | Leaf(p) => p
    | Node(mk, ps) => mk(List.map(ps, ~f=to_pat(~hole)))
    | Hole(p, fillings) => hole(p, fillings)
    };
  let with_holes = to_pat(~hole=(p, _) => p);
  let with_wilds = to_pat(~hole=(_, _) => Pat.wild());
  let filled = (i: int) =>
    to_pat(~hole=(_, fillings) => with_holes(List.nth_exn(fillings, i)));

  let rec has_hole = (p: pat): bool =>
    switch (p) {
    | Leaf(_) => false
    | Node(_, ps) => List.exists(ps, ~f=has_hole)
    | Hole(_) => true
    };

  /* Payload types of the constructors of `Sum` */
  let ctrs = [
    ("A", None),
    ("B", Some(Int)),
    ("C", Some(Pair(Int, Bool))),
  ];

  let rec gen_value = (ty: ty, st): Language.Exp.t =>
    QCheck.Gen.(
      switch (ty) {
      | Int => map(n => Exp.int(n), int_range(0, 1))
      | Bool => map(b => Exp.bool(b), bool)
      | Sum =>
        oneof_list(ctrs)
        >>= (
          ((ctr, arg)) =>
            switch (arg) {
            | None => return(Exp.constructor(ctr, None))
            | Some(ty) =>
              map(
                Exp.ap(Forward, Exp.constructor(ctr, None)),
                gen_value(ty),
              )
            }
        )
      | List(ty) =>
        map2(
          (vs, tl) =>
            List.fold_right(vs, ~init=tl, ~f=(v, tl) => Exp.cons(v, tl)),
          list_size(int_range(0, 1), gen_value(ty)),
          map(
            vs => Exp.list_lit(vs),
            list_size(int_range(0, 2), gen_value(ty)),
          ),
        )
      | Pair(ty1, ty2) =>
        map2(
          (v1, v2) => Exp.tuple([v1, v2]),
          gen_value(ty1),
          gen_value(ty2),
        )
      }
    )(
      st,
    );

  /* Its variables start with `name` and are distinct. */
  let rec gen_pat = (~holes: bool, ~name: string, ty: ty, st): pat => {
    open QCheck.Gen;
    let sub = (i, ty) =>
      gen_pat(~holes, ~name=name ++ string_of_int(i), ty);
    let node = (mk, ps) => map(ps => Node(mk, ps), flatten_list(ps));
    let own =
      switch (ty) {
      | Int => map(n => Leaf(Pat.int(n)), int_range(0, 1))
      | Bool => map(b => Leaf(Pat.bool(b)), bool)
      | Sum =>
        oneof_list(ctrs)
        >>= (
          ((ctr, arg)) => {
            let ctr = Pat.constructor(ctr, None);
            switch (arg) {
            | None => return(Leaf(ctr))
            | Some(ty) =>
              node(ps => Pat.ap(ctr, List.hd_exn(ps)), [sub(0, ty)])
            };
          }
        )
      | List(elt) =>
        oneof([
          int_range(0, 2)
          >>= (
            n => node(ps => Pat.list_lit(ps), List.init(n, ~f=sub(_, elt)))
          ),
          node(
            ps => Pat.cons(List.nth_exn(ps, 0), List.nth_exn(ps, 1)),
            [sub(0, elt), sub(1, List(elt))],
          ),
        ])
      | Pair(ty1, ty2) =>
        node(ps => Pat.tuple(ps), [sub(0, ty1), sub(1, ty2)])
      };
    let hole =
      map2(
        (p, fillings) => Hole(p, fillings),
        oneof_list([
          Pat.empty_hole(),
          Pat.invalid("!"),
          Pat.multi_hole([Pat(Pat.wild())]),
        ]),
        list_size(
          return(num_fillings),
          gen_pat(~holes=false, ~name="filling" ++ name, ty),
        ),
      );
    oneof_weighted(
      [
        (6, own),
        (1, return(Leaf(Pat.wild()))),
        (2, return(Leaf(Pat.var(name)))),
      ]
      @ (holes ? [(2, hole)] : []),
      st,
    );
  };

  let types = [
    Int,
    Sum,
    List(Int),
    Pair(Int, Bool),
    Pair(Sum, List(Bool)),
    List(Pair(Int, Sum)),
    Pair(Pair(Int, Int), Int),
  ];

  let arb: QCheck.arbitrary((pat, Language.Exp.t)) =
    QCheck.make(
      ~print=
        ((p, v)) =>
          Language.Pat.show(with_holes(p))
          ++ "\nagainst\n"
          ++ Language.Exp.show(v),
      QCheck.Gen.(
        oneof_list(types)
        >>= (ty => pair(gen_pat(~holes=true, ~name="x", ty), gen_value(ty)))
      ),
    );

  let outside_holes =
      (result: PatternMatch.match_result): PatternMatch.match_result =>
    switch (result) {
    | Matches(env) =>
      Matches(
        List.filter(env, ~f=((x, _)) =>
          !String.is_prefix(x, ~prefix="filling")
        ),
      )
    | IndetMatch
    | DoesNotMatch => result
    };

  let law = (name, holds) =>
    QCheck_alcotest.to_alcotest(
      ~speed_level=`Quick,
      QCheck.Test.make(~name, ~count=5000, arb, holds),
    );

  let tests = [
    law("Filling holes never contradicts a decided match", ((p, v)) =>
      switch (matches(with_holes(p), v)) {
      | IndetMatch => true
      | (Matches(_) | DoesNotMatch) as decided =>
        List.for_all(List.range(0, num_fillings), ~f=i =>
          equal_match_result(
            decided,
            outside_holes(matches(filled(i, p), v)),
          )
        )
      }
    ),
    /* Fig. 9 on values: undecided if the rest of the pattern matches, and
       only then. */
    law("A match is undecided only if it depends on a hole", ((p, v)) =>
      equal_match_result(
        matches(with_holes(p), v),
        switch (matches(with_wilds(p), v)) {
        | Matches(_) when has_hole(p) => IndetMatch
        | (Matches(_) | DoesNotMatch | IndetMatch) as result => result
        },
      )
    ),
  ];
};

/* `?=p` against the value `a=1` */
let label_hole_tests = {
  open IdTagged.FreshGrammar;
  let value = Exp.tup_label(Exp.label("a"), Exp.int(1));
  [
    ("the entry matches", Pat.var("x"), Unboxing.IndetMatch),
    ("the entry does not match", Pat.int(5), DoesNotMatch),
  ]
  |> List.map(~f=((name, entry, expected)) =>
       test_case("Hole for a label: " ++ name, `Quick, () =>
         check(
           match_result,
           name,
           expected,
           matches(Pat.tup_label(Pat.empty_hole(), entry), value),
         )
       )
     );
};

let tests = (
  "PatternMatch",
  IdTagged.FreshGrammar.[
    test_case(
      "Labeled Tuple with casts",
      `Quick,
      () => {
        let pat =
          Pat.(
            tuple([
              tup_label(label("var"), var("a")),
              tup_label(label("val"), var("b")),
            ])
          );
        let expression =
          Exp.(
            asc(
              tuple([
                asc(
                  tup_label(
                    label("var"),
                    asc(string("get_acne"), Typ.unknown(Internal)),
                  ),
                  Typ.unknown(Internal),
                ),
                asc(
                  tup_label(
                    label("val"),
                    asc(bool(true), Typ.unknown(Internal)),
                  ),
                  Typ.unknown(Internal),
                ),
              ]),
              Typ.(
                prod([
                  tup_label(label("var"), unknown(SynSwitch)),
                  tup_label(label("val"), unknown(SynSwitch)),
                ])
              ),
            )
          );
        check(
          match_result,
          "Labeled Tuple with casts",
          Matches([
            ("b", Exp.(bool(true))),
            ("a", Exp.(string("get_acne"))),
          ]),
          matches(pat, expression),
        );
      },
    ),
  ]
  @ label_hole_tests
  @ Laws.tests,
);
