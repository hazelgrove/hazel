open Alcotest;
open Language;

let equal_match_result =
    (r1: PatternMatch.match_result, r2: PatternMatch.match_result): bool => {
  let by_name =
    List.sort(~compare=((x, _), (y, _)) => String.compare(x, y));
  switch (r1, r2) {
  | (DoesNotMatch, DoesNotMatch) => true
  | (IndetMatch, IndetMatch) => true
  | (Matches(f1), Matches(f2)) =>
    Bool.equal(f1.through_hole, f2.through_hole)
    && List.equal(
         Environment.equal_binding(Language.Exp.fast_equal),
         by_name(f1.bindings),
         by_name(f2.bindings),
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
    | Pair(ty, ty)
    /* A tuple whose entries have these labels */
    | Labeled(list((label, ty)))
  /* A name, `_`, `?` for a hole, or none written */
  and label = string;

  type pat =
    | Leaf(Language.Pat.t)
    | Node(list(Language.Pat.t) => Language.Pat.t, list(pat))
    /* Some form of hole, and patterns of its type to fill it with */
    | Hole(Language.Pat.t, list(pat))
    /* The labels of a tuple, and ways to fill those that are holes */
    | Entries(list(label), list(list(label)), list(pat));

  let num_fillings = 4;

  let to_label = (label: label): option(Language.Label.t) =>
    switch (label) {
    | "" => None
    | "?" => Some(Label.empty_hole())
    | "_" => Some(Label.explicit_non_label())
    | name => Some(Label.label(name))
    };

  let written = (labels, _) => labels;
  let rec to_pat =
          (
            ~hole: (Language.Pat.t, list(pat)) => Language.Pat.t,
            ~labels: (list(label), list(list(label))) => list(label),
            p: pat,
          )
          : Language.Pat.t =>
    switch (p) {
    | Leaf(p) => p
    | Node(mk, ps) => mk(List.map(ps, ~f=to_pat(~hole, ~labels)))
    | Hole(p, fillings) => hole(p, fillings)
    | Entries(ls, fillings, ps) =>
      Pat.tuple_entries(
        List.map2_exn(
          labels(ls, fillings),
          ps,
          ~f=(l, p) => {
            let p = to_pat(~hole, ~labels, p);
            switch (to_label(l)) {
            | Some(l) => Pat.labeled'(l, p)
            | None => Unlabeled(p)
            };
          },
        ),
      )
    };
  let with_holes = to_pat(~hole=(p, _) => p, ~labels=written);
  let with_wilds = to_pat(~hole=(_, _) => Pat.wild(), ~labels=written);
  let filled = (i: int) =>
    to_pat(
      ~hole=(_, fillings) => with_holes(List.nth_exn(fillings, i)),
      ~labels=(_, fillings) => List.nth_exn(fillings, i),
    );

  /* Every way to put one of [fills] for each hole among a tuple's labels. No
     tuple has a name twice. */
  let fill_labels = (~fills: list(label), labels: list(label)) =>
    List.Cartesian_product.all(
      List.map(labels, ~f=l => String.equal(l, "?") ? fills : [l]),
    )
    |> List.filter(~f=labels =>
         !
           List.contains_dup(
             List.filter(labels, ~f=l =>
               !List.mem(["", "_", "?"], l, ~equal=String.equal)
             ),
             ~compare=String.compare,
           )
       );
  let names = ["a", "b", "c", "_"];

  /* The pattern with its label holes filled in every way, and its other holes
     as they are */
  let rec label_fillings = (p: pat): list(pat) =>
    switch (p) {
    | Leaf(_)
    | Hole(_) => [p]
    | Node(mk, ps) =>
      List.Cartesian_product.all(List.map(ps, ~f=label_fillings))
      |> List.map(~f=ps => Node(mk, ps))
    | Entries(labels, _, ps) =>
      let pss = List.Cartesian_product.all(List.map(ps, ~f=label_fillings));
      List.concat_map(fill_labels(~fills=names, labels), ~f=labels =>
        List.map(pss, ~f=ps => Entries(labels, [], ps))
      );
    };

  let rec has_hole = (p: pat): bool =>
    switch (p) {
    | Leaf(_) => false
    | Node(_, ps)
    | Entries(_, _, ps) => List.exists(ps, ~f=has_hole)
    | Hole(_) => true
    };
  let rec has_label_hole = (p: pat): bool =>
    switch (p) {
    | Leaf(_)
    | Hole(_) => false
    | Node(_, ps) => List.exists(ps, ~f=has_label_hole)
    | Entries(labels, _, ps) =>
      List.mem(labels, "?", ~equal=String.equal)
      || List.exists(ps, ~f=has_label_hole)
    };

  /* Payload types of the constructors of `Sum` */
  let ctrs = [
    ("A", None),
    ("B", Some(Int)),
    ("C", Some(Pair(Int, Bool))),
  ];

  let rec gen_value = (~unfinished=false, ty: ty, st): Language.Exp.t =>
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
            List.fold_right(vs, ~init=tl, ~f=(v, tl) =>
              Exp.cons(~ty=Language.Typ.unsettled, v, tl)
            ),
          list_size(
            int_range(unfinished ? 1 : 0, unfinished ? 2 : 1),
            gen_value(ty),
          ),
          unfinished
            ? return(Exp.empty_hole())
            : map(
                vs => Exp.list_lit(~ty=Language.Typ.unsettled, vs),
                list_size(int_range(0, 2), gen_value(ty)),
              ),
        )
      | Pair(ty1, ty2) =>
        map2(
          (v1, v2) => Exp.tuple([v1, v2]),
          gen_value(ty1),
          gen_value(ty2),
        )
      | Labeled(entries) =>
        map(
          vs =>
            Exp.tuple_entries(
              List.map2_exn(entries, vs, ~f=((l, _), v) =>
                switch (to_label(l)) {
                | Some(l) => Exp.labeled'(l, v)
                | None => Unlabeled(v)
                }
              ),
            ),
          flatten_list(List.map(entries, ~f=((_, ty)) => gen_value(ty))),
        )
      }
    )(
      st,
    );

  let list_elements = sub => {
    open QCheck.Gen;
    let* n = int_range(0, 2);
    flatten_list(List.init(n, ~f=sub));
  };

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
          map(ps => Node(Pat.list_lit, ps), list_elements(sub(_, elt))),
          node(
            ps => Pat.cons(List.nth_exn(ps, 0), List.nth_exn(ps, 1)),
            [sub(0, elt), sub(1, List(elt))],
          ),
        ])
      | Pair(ty1, ty2) =>
        node(ps => Pat.tuple(ps), [sub(0, ty1), sub(1, ty2)])
      | Labeled(entries) =>
        /* mostly the value's labels, in its order */
        let* entries =
          oneof_weighted([
            (3, return(entries)),
            (1, return(List.rev(entries))),
          ]);
        let label = l =>
          oneof_weighted(
            (
              holes || !String.equal(l, "?")
                ? [(4, return(l))] : [(4, return("b"))]
            )
            @ [(1, return("_")), (1, return("c"))]
            @ (List.length(entries) > 1 ? [(1, return(""))] : [])
            @ (holes ? [(5, return("?"))] : []),
          );
        let* labels =
          flatten_list(List.map(entries, ~f=((l, _)) => label(l)));
        /* no tuple has a name twice */
        let labels =
          List.folding_map(labels, ~init=[], ~f=(seen, l) =>
            String.equal(l, "c") && List.mem(seen, l, ~equal=String.equal)
              ? (seen, "_") : ([l, ...seen], l)
          );
        /* a hole may also stay one */
        let fillings = fill_labels(~fills=["?", ...names], labels);
        let* fillings =
          list_size(return(num_fillings), oneof_list(fillings));
        map(
          ps => Entries(labels, fillings, ps),
          flatten_list(List.mapi(entries, ~f=(i, (_, ty)) => sub(i, ty))),
        );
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
    Labeled([("a", Int)]),
    Labeled([("_", Int)]),
    Labeled([("a", Int), ("b", Int)]),
    Labeled([("", Int), ("b", Int)]),
    Labeled([("a", Int), ("b", Sum)]),
    Labeled([("a", Labeled([("a", Int), ("b", Int)])), ("b", Int)]),
    List(Labeled([("a", Int), ("b", Bool)])),
    Labeled([("a", Int), ("b", Int), ("c", Int)]),
    Labeled([("a", Int), ("", Int), ("b", Int)]),
    Labeled([("a", Int), ("?", Int)]),
  ];

  let arb = (types: list(ty)): QCheck.arbitrary((pat, Language.Exp.t)) =>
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

  /* What a match binds outside of the fillings of holes */
  let outside_fillings = (bindings: list(Environment.binding(_))) =>
    List.filter(bindings, ~f=((x, _)) =>
      !String.is_prefix(x, ~prefix="filling")
    )
    |> List.sort(~compare=((x, _), (y, _)) => String.compare(x, y));
  let same_bindings = (env1, env2) =>
    List.equal(
      Environment.equal_binding(Language.Exp.fast_equal),
      outside_fillings(env1),
      outside_fillings(env2),
    );

  let law = (name, holds) =>
    QuickAndSlow.law(~quick=250, ~count=5000, name, arb(types), holds);

  let arb_branches: QCheck.arbitrary((list(pat), Language.Exp.t)) =
    QCheck.make(
      ~print=
        ((ps, v)) =>
          String.concat(
            ~sep="\nor\n",
            List.map(ps, ~f=p => Language.Pat.show(with_holes(p))),
          )
          ++ "\nagainst\n"
          ++ Language.Exp.show(v),
      ~shrink=QCheck.Shrink.(pair(list, nil)),
      QCheck.Gen.(
        oneof_list(types)
        >>= (
          ty =>
            pair(
              list_size(
                int_range(1, 4),
                gen_pat(~holes=true, ~name="x", ty),
              ),
              gen_value(ty),
            )
        )
      ),
    );
  let branches_law = (name, holds) =>
    QuickAndSlow.law(~quick=250, ~count=5000, name, arb_branches, holds);

  /* The number of the branch taken, and what it binds */
  let take = (v: Language.Exp.t, ps: list(Language.Pat.t)) => {
    let branches = List.mapi(ps, ~f=(i, p) => (p, Exp.int(i)));
    PatternMatch.take_branch(Util.Id.Map.empty, v, branches)
    |> Option.map(~f=(taken: PatternMatch.taken) => {
         switch (taken.body.term) {
         | Atom(Int(n)) => (Bigint.to_int_exn(n), taken.bindings)
         | _ => fail("Every branch body is its integer index")
         }
       });
  };

  /* Only a match through a hole may be lost when holes are filled. */
  let fillings_preserve_definite_matches = ((p, v)) => {
    let result = matches(with_holes(p), v);
    List.for_all(List.range(0, num_fillings), ~f=i =>
      switch (result, matches(filled(i, p), v)) {
      | (IndetMatch, _) => true
      | (DoesNotMatch, DoesNotMatch) => true
      | (DoesNotMatch, Matches(_) | IndetMatch) => false
      | (Matches(f1), Matches(f2)) => same_bindings(f1.bindings, f2.bindings)
      | (Matches({ through_hole, _ }), DoesNotMatch | IndetMatch) => through_hole
      }
    );
  };

  /* Substitute wildcards and enumerate label fillings on tuples of all generated sizes. */
  let wildcards_predict_matches = ((p, v)) => {
    let results =
      List.map(label_fillings(p), ~f=p => matches(with_wilds(p), v));
    let refuted =
      List.for_all(
        results,
        ~f=
          fun
          | DoesNotMatch => true
          | Matches(_)
          | IndetMatch => false,
      );
    let result = matches(with_holes(p), v);
    if (refuted) {
      equal_match_result(result, DoesNotMatch);
    } else if (has_label_hole(p)) {
      equal_match_result(result, IndetMatch);
    } else {
      let marked: PatternMatch.match_result => PatternMatch.match_result =
        fun
        | Matches(found) =>
          Matches({
            ...found,
            through_hole: has_hole(p),
          })
        | (DoesNotMatch | IndetMatch) as other => other;
      List.for_all(results, ~f=r => equal_match_result(result, marked(r)));
    };
  };

  /* A filling may prevent a choice, but cannot change the chosen arm or its other bindings. */
  let fillings_preserve_branch = ((ps, v)) =>
    switch (take(v, List.map(ps, ~f=with_holes))) {
    | None => true
    | Some((i, bindings)) =>
      let same = filled =>
        switch (take(v, filled)) {
        | None => true
        | Some((j, bindings')) =>
          i == j && same_bindings(bindings, bindings')
        };
      let wilds = List.map(ps, ~f=with_wilds);
      Option.is_some(take(v, wilds))
      && same(wilds)
      && List.for_all(List.range(0, num_fillings), ~f=n =>
           same(List.map(ps, ~f=filled(n)))
         );
    };

  /* Replacing pattern holes by wildcards changes the choice precisely when
     the winning arm uses a hole and another arm could take the same value. */
  let wildcards_decide_uncontested_branches = ((ps, v)) => {
    let wilds = List.map(ps, ~f=with_wilds);
    let choice = pats => Option.map(take(v, pats), ~f=fst);
    let possible = p => !equal_match_result(matches(p, v), DoesNotMatch);
    let expected =
      Option.filter(choice(wilds), ~f=i =>
        !has_hole(List.nth_exn(ps, i))
        || List.for_alli(wilds, ~f=(j, p) => i == j || !possible(p))
      );
    Option.equal(Int.equal, expected, choice(List.map(ps, ~f=with_holes)));
  };

  let unfinished_lists = {
    open QCheck.Gen;
    let elements =
      list_elements(i =>
        gen_pat(~holes=true, ~name="x" ++ string_of_int(i), Int)
      );
    QCheck.make(
      ~print=
        ((ps, v)) =>
          Language.Pat.show(Pat.list_lit(ps))
          ++ "\nagainst\n"
          ++ Language.Exp.show(v),
      pair(
        map(List.map(~f=with_holes), elements),
        gen_value(~unfinished=true, List(Int)),
      ),
    );
  };

  /* A list literal and its cons spelling rule out the same unfinished lists. */
  let list_spellings_agree = ((ps, v)) => {
    let cons = List.fold_right(ps, ~init=Pat.list_lit([]), ~f=Pat.cons);
    equal_match_result(matches(Pat.list_lit(ps), v), matches(cons, v));
  };

  let tests =
    List.concat([
      QuickAndSlow.law(
        ~quick=60,
        ~count=500,
        "list_spellings_agree",
        unfinished_lists,
        list_spellings_agree,
      ),
      law(
        "fillings_preserve_definite_matches",
        fillings_preserve_definite_matches,
      ),
      law("wildcards_predict_matches", wildcards_predict_matches),
      branches_law("fillings_preserve_branch", fillings_preserve_branch),
      branches_law(
        "wildcards_decide_uncontested_branches",
        wildcards_decide_uncontested_branches,
      ),
    ]);
};

let tests = (
  "PatternMatch",
  IdTagged.FreshGrammar.[
    test_case("Unknown tuple labels leave matching indeterminate", `Quick, () => {
      List.iter(
        [
          Label.empty_hole(),
          Label.invalid("bad"),
          Label.multi_hole([Exp(Exp.int(1))]),
        ],
        ~f=l => {
          let named_pat =
            Pat.tuple_entries([Pat.labeled("a", Pat.var("x"))]);
          let unknown_pat =
            Pat.tuple_entries([Pat.labeled'(l, Pat.var("x"))]);
          let named_value =
            Exp.tuple_entries([Exp.labeled("a", Exp.int(1))]);
          let unknown_value =
            Exp.tuple_entries([Exp.labeled'(l, Exp.int(1))]);
          List.iter(
            [
              (named_pat, unknown_value),
              (unknown_pat, named_value),
              (unknown_pat, unknown_value),
            ],
            ~f=((pat, value)) => {
              let result =
                PatternMatch.matches(Util.Id.Map.empty, pat, value).matches;
              check(
                Alcotest.bool,
                "no match committed while label is unknown",
                true,
                switch (result) {
                | IndetMatch => true
                | Matches(_)
                | DoesNotMatch => false
                },
              );
            },
          );
        },
      )
    }),
    /* Rows: what the pattern's entry writes; columns: the value's. The
       same rule as for casts (TupleEntry.line_up). A single value without a
       label may be the entry's value, so a label waits for its type; one of
       several has no label (2782/F108). */
    test_case(
      "A match follows the labels of both entries",
      `Quick,
      () => {
        let entry = (labeled', unlabeled, label) =>
          switch (label) {
          | "" => unlabeled
          | "_" => labeled'(Label.explicit_non_label())
          | "?" => labeled'(Label.empty_hole())
          | name => labeled'(Label.label(name))
          };
        let result = (p, v) =>
          switch (
            PatternMatch.matches(
              Util.Id.Map.empty,
              Pat.tuple_entries([
                entry(
                  l => Pat.labeled'(l, Pat.var("x")),
                  Unlabeled(Pat.var("x")),
                  p,
                ),
              ]),
              Exp.tuple_entries([
                entry(
                  l => Exp.labeled'(l, Exp.int(1)),
                  Unlabeled(Exp.int(1)),
                  v,
                ),
              ]),
            ).
              matches
          ) {
          | Matches(_) => "yes"
          | DoesNotMatch => "no"
          | IndetMatch => "unknown"
          };
        List.iter(
          [
            ("", ["yes", "yes", "yes", "yes", "yes"]),
            ("a", ["unknown", "yes", "no", "unknown", "unknown"]),
            ("b", ["unknown", "no", "yes", "unknown", "unknown"]),
            ("_", ["yes", "no", "no", "yes", "unknown"]),
            ("?", ["unknown", "unknown", "unknown", "unknown", "unknown"]),
          ],
          ~f=((p, expected)) =>
          check(
            list(string),
            Printf.sprintf("(%s=x) against 1, a=1, b=1, _=1, ?=1", p),
            expected,
            List.map(["", "a", "b", "_", "?"], ~f=result(p)),
          )
        );
      },
    ),
    /* Statics arranges a pattern's entries as those of the value's type, so
       where it does not know the type, names alone give the order, and a
       match that needs more than names for it waits (2782/F87) */
    test_case(
      "A match in another order goes by the names, or waits",
      `Quick,
      () => {
        let result = (ps, vs) => {
          let entries = (labeled, unlabeled, labels) =>
            List.mapi(labels, ~f=(i, label) =>
              switch (label) {
              | "" => unlabeled(i)
              | "?" => labeled(Label.empty_hole(), i)
              | name => labeled(Label.label(name), i)
              }
            );
          let var = i => Pat.var("x" ++ Int.to_string(i));
          switch (
            PatternMatch.matches(
              Util.Id.Map.empty,
              Pat.tuple_entries(
                entries(
                  (l, i) => Pat.labeled'(l, var(i)),
                  i => Unlabeled(var(i)),
                  ps,
                ),
              ),
              Exp.tuple_entries(
                entries(
                  (l, i) => Exp.labeled'(l, Exp.int(i)),
                  i => Unlabeled(Exp.int(i)),
                  vs,
                ),
              ),
            ).
              matches
          ) {
          | Matches(_) => "yes"
          | DoesNotMatch => "no"
          | IndetMatch => "unknown"
          };
        };
        List.iter(
          [
            (["a", ""], ["", "a"], "unknown"),
            (["", "a"], ["a", ""], "unknown"),
            (["a", "b"], ["b", "a"], "yes"),
            (["a", "b", ""], ["b", "a", ""], "unknown"),
            (["a", "a"], ["a", "b"], "no"),
            (["a", ""], ["b", ""], "no"),
            (["a", "b"], ["", ""], "no"),
            (["a", "b"], ["a", ""], "no"),
            (["", ""], ["", ""], "yes"),
            (["a", "b"], ["", "c"], "no"),
            (["a", "b"], ["c", "d"], "no"),
            (["a", "b"], ["a", "c"], "no"),
            (["a", ""], ["a", "b"], "yes"),
            (["", ""], ["b", "a"], "yes"),
          ],
          ~f=((ps, vs, expected)) => {
            let shown = labels => String.concat(~sep=", ", labels);
            check(
              string,
              Printf.sprintf("(%s) against (%s)", shown(ps), shown(vs)),
              expected,
              result(ps, vs),
            );
          },
        );
      },
    ),
    test_case(
      "Labeled Tuple with casts",
      `Quick,
      () => {
        let pat =
          Pat.(
            tuple_entries([
              labeled("var", var("a")),
              labeled("val", var("b")),
            ])
          );
        let expression =
          Exp.(
            asc(
              tuple_entries([
                labeled(
                  "var",
                  asc(string("get_acne"), Typ.unknown(Internal)),
                ),
                labeled("val", asc(bool(true), Typ.unknown(Internal))),
              ]),
              Typ.(
                prod_entries([
                  labeled("var", unknown(SynSwitch)),
                  labeled("val", unknown(SynSwitch)),
                ])
              ),
            )
          );
        check(
          match_result,
          "Labeled Tuple with casts",
          Matches({
            bindings: [
              ("b", Exp.(bool(true))),
              ("a", Exp.(string("get_acne"))),
            ],
            through_hole: false,
          }),
          matches(pat, expression),
        );
      },
    ),
    test_case(
      "A label hole cannot pair with a name its own tuple already has",
      `Quick,
      () => {
        let value =
          Exp.tuple_entries([
            Exp.labeled("a", Exp.int(1)),
            Exp.labeled'(Label.empty_hole(), Exp.int(0)),
          ]);
        let pat_with_hole =
          Pat.tuple_entries([
            Pat.labeled("a", Pat.int(0)),
            Pat.labeled'(Label.empty_hole(), Pat.int(1)),
          ]);
        let pat_unlabeled_first =
          Pat.tuple_entries([
            Unlabeled(Pat.int(1)),
            Pat.labeled("a", Pat.int(0)),
          ]);
        check(
          match_result,
          "(a=0, ?=1) against (a=1, ?=0)",
          DoesNotMatch,
          matches(pat_with_hole, value),
        );
        check(
          match_result,
          "(1, a=0) against (a=1, ?=0)",
          DoesNotMatch,
          matches(pat_unlabeled_first, value),
        );
      },
    ),
    /* Each level of the pattern asked twice about the next. */
    test_case(
      "Nested tuples with label holes do not take exponential time",
      `Quick,
      () => {
        let nested = (entry, inner) =>
          Fn.apply_n_times(~n=60, inner => entry(inner), inner);
        let hole = (mk, labeled', inner) =>
          mk([labeled'(Label.empty_hole(), inner)]);
        let result = inner =>
          matches(
            nested(hole(Pat.tuple_entries, Pat.labeled'), inner),
            nested(
              v => Exp.tuple_entries([Exp.labeled("a", v)]),
              Exp.int(1),
            ),
          );
        check(match_result, "may match", IndetMatch, result(Pat.int(1)));
        check(match_result, "cannot", DoesNotMatch, result(Pat.int(2)));
      },
    ),
  ]
  @ Laws.tests,
);
