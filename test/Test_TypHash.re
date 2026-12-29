/* TypHash: a number for each type, the same for each copy of it and for no other
   type. That lets the evaluator answer is_consistent once per pair of types
   instead of once per copy (Ascriptions.consistent_by_hash). */
open Alcotest;
open Language;

let t = (term: Typ.term): Typ.t => Typ.fresh(term);
let ty_int = () => t(Atom(Int));
let ty_bool = () => t(Atom(Bool));
let arrow = (a, b) => t(Arrow(a, b));
let labeled = (l, ty) => Typ.labeled_entry(l, ty);
let prod = entries => t(Prod(entries));
let unlabeled = (tys: list(Typ.t)): Typ.t =>
  prod(List.map(tys, ~f=ty => Grammar.Unlabeled(ty)));
let sum = (cs: list((string, option(Typ.t)))): Typ.t =>
  t(
    Sum(
      List.map(cs, ~f=((c, ty)) =>
        ConstructorMap.Variant(c, ConstructorMap.empty_variant_ann, ty)
      ),
    ),
  );

let hash = (ty: Typ.t): TypHash.t =>
  switch (TypHash.hash(ty)) {
  | Some(h) => h
  | None => fail("no hash")
  };
let same_hash: (TypHash.t, TypHash.t) => bool = Poly.equal;

let same = (name, a, b) =>
  test_case(
    name,
    `Quick,
    () => {
      check(bool, "separate objects", false, phys_equal(a, b));
      check(bool, "hash alike", true, same_hash(hash(a), hash(b)));
    },
  );

let differ = (name, a, b) =>
  test_case(name, `Quick, () =>
    check(bool, "hash apart", false, same_hash(hash(a), hash(b)))
  );

/* (^report(21), ^ticket(411)) Over the corpus and at random: the hash is a
   cache key for Ascriptions.consistent_by_hash, so equal hashes must mean
   types the consistency check cannot tell apart. */
let rec hz_files = dir =>
  Stdlib.Sys.readdir(dir)
  |> Array.to_list
  |> List.sort(~compare=String.compare)
  |> List.concat_map(~f=f => {
       let path = Filename.concat(dir, f);
       Stdlib.Sys.is_directory(path)
         ? hz_files(path) : Filename.check_suffix(f, ".hz") ? [path] : [];
     });
/* every type in every program's info map: what each expression and
   pattern has and is expected to have, and each type annotation */
let corpus_types =
  lazy(
    switch (
      List.find(
        ~f=Stdlib.Sys.file_exists,
        ["hazel-programs", "../../../hazel-programs"],
      )
    ) {
    | None => []
    | Some(root) =>
      hz_files(root)
      |> List.concat_map(~f=file => {
           let ic = Stdlib.open_in_bin(file);
           let text =
             Stdlib.really_input_string(ic, Stdlib.in_channel_length(ic));
           Stdlib.close_in(ic);
           switch (
             Haz3lcore.PersistentZipper.parse_text(
               ~source="t",
               ~root=Exp,
               text,
             )
           ) {
           | None => []
           | Some(z) =>
             let Haz3lcore.MakeTerm.{ term, _ } =
               Haz3lcore.MakeTerm.from_zip_for_sem(z, ~root=Exp);
             let (info_map, _) =
               Statics.mk(
                 CoreSettings.on,
                 Builtins.ctx_init(Some(Int)),
                 term,
               );
             Id.Map.fold(
               info_map, ~init=[], ~f=(~key as _, ~data as info: Info.t, acc) =>
               switch (info) {
               | InfoExp(e) => [e.syn_ty, e.ana, e.elab_syn_ty, ...acc]
               | InfoPat(p) => [p.ty, p.ana, p.syn_ty, ...acc]
               | InfoTyp(t) => [t.user_term, ...acc]
               | _ => acc
               }
             );
           };
         })
    }
  );

/* A copy with every unknown's provenance changed: new objects, the same
   hash, so a remembered answer is what it gets. */
let twin = (ty: Typ.t): Typ.t =>
  Typ.map_term(
    ~f_typ=
      (continue, t: Typ.t) =>
        switch (t.term) {
        | Unknown(_) => {
            ...t,
            term: Unknown(Internal),
          }
        | _ => continue(t)
        },
    ty,
  );
/* What TypHash says that a hash tells of a type: all of it as written, but for
   the ids and how a `?` came about. */
let same_type = (a: Typ.t, b: Typ.t): bool =>
  Equality.syntactic.typ(twin(a), twin(b));

/* Same hash, the same type. */
let census = () => {
  let groups = Hashtbl.Poly.create(~size=4096, ());
  let collisions = ref([]);
  let tys = Lazy.force(corpus_types);
  tys
  |> List.iter(~f=ty =>
       switch (TypHash.hash(ty)) {
       | None => ()
       | Some(h) =>
         switch (Hashtbl.find(groups, h)) {
         | None => Hashtbl.set(groups, ~key=h, ~data=ty)
         | Some(first) =>
           if (!same_type(first, ty)) {
             collisions := [Typ.show(ty), ...collisions^];
           }
         }
       }
     );
  check(
    bool,
    Printf.sprintf(
      "the corpus's types hashed: %d, %d distinct",
      List.length(tys),
      Hashtbl.length(groups),
    ),
    true,
    List.length(tys) > 1000,
  );
  check(
    list(string),
    "types of one hash that are not the same type",
    [],
    collisions^,
  );
};

/* consistent_by_hash's question, asked with no memo */
let consistent_directly = (x, y) =>
  switch (Ascriptions.unroll(y)) {
  | Some(y) => Ascriptions.unrolled_consistent(x, y)
  | None => false
  };

let remembered_is_direct =
  QCheck_alcotest.to_alcotest(
    ~speed_level=`Quick,
    QCheck.Test.make(
      ~name="the remembered consistency answer is the direct one, both ways",
      ~count=500,
      QCheck.pair(
        QCheck_Util.arb_typ(~minimal_idents=true, 5),
        QCheck_Util.arb_typ(~minimal_idents=true, 5),
      ),
      ((a, b)) => {
        let memo = Ascriptions.consistent_by_hash;
        List.for_all(
          ~f=
            ((x, y)) => Bool.equal(memo(x, y), consistent_directly(x, y)),
          [(a, b), (twin(a), twin(b)), (b, a), (twin(b), twin(a))],
        );
      },
    ),
  );

let binder = name => TPat.fresh(Var(TyVar.of_written(name)));
let variable = name => t(Var(TyVar.of_written(name)));
let abs = p => t(TypAbs(p, variable("a")));
let applied = arg => t(TypParamAp(variable("R"), arg));
let family = arg => {
  let body =
    sum([
      ("Nil", None),
      (
        "Cons",
        Some(
          t(
            Prod([
              Unlabeled(variable("a")),
              Unlabeled(applied(variable("a"))),
            ]),
          ),
        ),
      ),
    ]);
  let head = t(Rec(binder("R"), t(TypAbs(binder("a"), body))));
  t(TypParamAp(head, arg));
};

/* Every type that differs from [ty] in one place: another leaf, one child fewer
   or twice, two children swapped, a form taken off or another one with the same
   children. */
let in_one = (change: 'a => list('a), xs: list('a)): list(list('a)) =>
  List.concat_mapi(xs, ~f=(i, x) =>
    List.map(change(x), ~f=x' =>
      List.mapi(xs, ~f=(j, x) => Int.equal(i, j) ? x' : x)
    )
  );
let rearranged = (xs: list('a)): list(list('a)) =>
  [List.rev(xs), List.concat_map(xs, ~f=x => [x, x])]
  @ List.mapi(xs, ~f=(i, _) => List.filteri(xs, ~f=(j, _) => i != j));
let other_names = (x: TyVar.t): list(TyVar.t) => [
  TyVar.of_written(TyVar.written(x) ++ "'"),
  TyVar.fresh(~taken=TyVar.equal(x), x),
  TyVar.at(TyVar.written(x), Builtin),
];
let rec binder_changes = (p: TPat.t): list(TPat.t) => {
  let terms: list(TPat.term) =
    switch (p.term) {
    | Var(x) => [
        EmptyHole,
        Invalid(TyVar.written(x)),
        Parens(p),
        ...List.map(other_names(x), ~f=(x): TPat.term => Var(x)),
      ]
    | EmptyHole => [Invalid(""), Parens(p)]
    | Invalid(s) => [EmptyHole, Invalid(s ++ "'")]
    | Param(head, ps) =>
      [(Tuple([head, ...ps]): TPat.term), head.term]
      @ List.map(binder_changes(head), ~f=(head): TPat.term =>
          Param(head, ps)
        )
      @ List.map(
          rearranged(ps) @ in_one(binder_changes, ps), ~f=(ps): TPat.term =>
          Param(head, ps)
        )
    | Tuple(ps) =>
      List.map(
        rearranged(ps) @ in_one(binder_changes, ps), ~f=(ps): TPat.term =>
        Tuple(ps)
      )
    | Parens(p) => [
        p.term,
        ...List.map(binder_changes(p), ~f=(p): TPat.term => Parens(p)),
      ]
    /* A type with one in it has no hash. */
    | MultiHole(_) => []
    };
  List.map(terms, ~f=TPat.fresh);
};
let labels: list(Label.t) =
  List.map(
    ~f=IdTagged.fresh,
    [
      (Label("a"): Label.term),
      Label("b"),
      ExplicitNonlabel,
      EmptyHole,
      Invalid("a"),
      Invalid("b"),
    ],
  );
let rec changes = (ty: Typ.t): list(Typ.t) => {
  let one = (wrap: Typ.t => Typ.term, a) => List.map(changes(a), ~f=wrap);
  let two = (wrap: (Typ.t, Typ.t) => Typ.term, a, b) =>
    [wrap(b, a), wrap(a, a), a.term, b.term]
    @ one(a => wrap(a, b), a)
    @ one(b => wrap(a, b), b);
  let under = (wrap: (TPat.t, Typ.t) => Typ.term, p, a) =>
    [(Rec(p, a): Typ.term), Poly(p, a), TypAbs(p, a), a.term]
    @ List.map(binder_changes(p), ~f=p => wrap(p, a))
    @ one(a => wrap(p, a), a);
  let entry = (e: TupleEntry.t(Typ.t)): list(TupleEntry.t(Typ.t)) => {
    let labeled = (l, a): TupleEntry.t(Typ.t) =>
      Labeled(IdTagged.IdTag.fresh(), l, a);
    switch (e) {
    | Unlabeled(a) =>
      List.map(labels, ~f=l => labeled(l, a))
      @ List.map(changes(a), ~f=(a): TupleEntry.t(Typ.t) => Unlabeled(a))
    | Labeled(_, l, a) =>
      [(Unlabeled(a): TupleEntry.t(Typ.t))]
      @ List.map(labels, ~f=l => labeled(l, a))
      @ List.map(changes(a), ~f=a => labeled(l, a))
    };
  };
  let variant = (v: ConstructorMap.variant(Typ.t)) => {
    let of_name = (c, a): ConstructorMap.variant(Typ.t) =>
      Variant(c, ConstructorMap.empty_variant_ann, a);
    switch (v) {
    | Variant(c, _, None) => [
        of_name(c ++ "'", None),
        of_name(c, Some(ty_int())),
        BadEntry(ty_int()),
      ]
    | Variant(c, _, Some(a)) =>
      [of_name(c ++ "'", Some(a)), of_name(c, None), BadEntry(a)]
      @ List.map(changes(a), ~f=a => of_name(c, Some(a)))
    | BadEntry(a) =>
      [of_name("A", Some(a)), of_name("A", None)]
      @ List.map(changes(a), ~f=(a): ConstructorMap.variant(Typ.t) =>
          BadEntry(a)
        )
    };
  };
  let terms: list(Typ.term) =
    switch (ty.term) {
    | Unknown(_)
    | Deferral
    | Atom(_)
    | DrvQuoteTy(_) =>
      [(Unknown(SynSwitch): Typ.term), Deferral, Prod([]), TypTuple([])]
      @ List.map(Atom.all_of_cls, ~f=(c): Typ.term => Atom(c))
      @ List.map(DrvSort.all, ~f=(s): Typ.term => DrvQuoteTy(s))
    | Var(x) => [
        Label(TyVar.written(x)),
        ...List.map(other_names(x), ~f=(x): Typ.term => Var(x)),
      ]
    | Label(l) => [Label(l ++ "'"), Var(TyVar.of_written(l))]
    | List(a) => [a.term, Parens(a), ...one(a => List(a), a)]
    | Parens(a) => [a.term, List(a), ...one(a => Parens(a), a)]
    | Arrow(a, b) => [
        TypParamAp(a, b),
        ...two((a, b) => Arrow(a, b), a, b),
      ]
    | TypParamAp(a, b) => [
        ProdExtension(a, b),
        ...two((a, b) => TypParamAp(a, b), a, b),
      ]
    | ProdExtension(a, b) => [
        TypTuple([a, b]),
        ...two((a, b) => ProdExtension(a, b), a, b),
      ]
    | TypTuple(tys) =>
      [Prod(List.map(tys, ~f=(a): TupleEntry.t(Typ.t) => Unlabeled(a)))]
      @ List.map(rearranged(tys) @ in_one(changes, tys), ~f=(tys): Typ.term =>
          TypTuple(tys)
        )
    | Prod(entries) =>
      [TypTuple(List.map(entries, ~f=TupleEntry.value))]
      @ List.map(
          rearranged(entries) @ in_one(entry, entries),
          ~f=(entries): Typ.term =>
          Prod(entries)
        )
    | Sum(variants) =>
      List.map(
        rearranged(variants) @ in_one(variant, variants), ~f=(vs): Typ.term =>
        Sum(vs)
      )
    | Rec(p, a) => under((p, a) => Rec(p, a), p, a)
    | Poly(p, a) => under((p, a) => Poly(p, a), p, a)
    | TypAbs(p, a) => under((p, a) => TypAbs(p, a), p, a)
    | ProdProjection(a, l) =>
      [a.term]
      @ List.map(labels, ~f=(l): Typ.term => ProdProjection(a, l))
      @ one(a => ProdProjection(a, l), a)
    /* These have no hash, and nor has a type that they are in. */
    | Projector(_)
    | ProofOf(_)
    | Sig(_) => []
    };
  List.map(terms, ~f=Typ.fresh);
};

/* A copy of new objects, with ids of its own. */
let copy = (ty: Typ.t): Typ.t => Typ.replace_temp(Typ.all_ids_temp(ty));

let law = (name, holds: Typ.t => bool) =>
  QCheck_alcotest.to_alcotest(
    ~speed_level=`Quick,
    QCheck.Test.make(
      ~name,
      ~count=100,
      QCheck_Util.arb_typ(~minimal_idents=true, 5),
      holds,
    ),
  );

/* Of [ty] and of all that differ from it in one place, by hash: those of one
   hash are the same type. */
let one_type_each = (hashed: list((TypHash.t, Typ.t))): bool => {
  let first = Hashtbl.Poly.create();
  List.for_all(hashed, ~f=((hash, ty)) =>
    same_type(Hashtbl.find_or_add(first, hash, ~default=() => ty), ty)
  );
};
let hashed = (tys: list(Typ.t)): list((TypHash.t, Typ.t)) =>
  List.filter_map(tys, ~f=ty =>
    Option.map(TypHash.hash(ty), ~f=hash => (hash, ty))
  );

let exact =
  law("two types hash alike exactly when they are the same type", ty => {
    let others = changes(ty);
    let hash = TypHash.hash;
    let alike = (a, b) =>
      switch (hash(a), hash(b)) {
      | (Some(a), Some(b)) => same_hash(a, b)
      /* One has an expression, a signature or projector data in it. */
      | (None, _)
      | (_, None) => same_type(a, b)
      };
    Bool.equal(
      Option.is_some(hash(ty)),
      Option.is_some(hash(twin(copy(ty)))),
    )
    && alike(ty, copy(ty))
    && alike(ty, twin(copy(ty)))
    && List.for_all(others, ~f=other =>
         Bool.equal(alike(ty, other), same_type(ty, other))
       )
    && one_type_each(hashed([ty, ...others]));
  });

/* In another order the second time, so that a number that is given again goes to
   another type. */
let exact_after_starting_over =
  law("a hash from before starting over is no other type's after it", ty => {
    let types = [ty, ...changes(ty)];
    TypHash.start_over(~kept=0, ());
    let before = hashed(types);
    TypHash.start_over(~kept=0, ());
    let after = hashed(List.rev(types));
    let copies = hashed(List.rev_map(types, ~f=copy));
    one_type_each(before @ after)
    && List.for_all2_exn(after, copies, ~f=((a, _), (b, _)) =>
         same_hash(a, b)
       );
  });

/* As a run of statics or an evaluation may leave it. */
let starts_over = (what, run: unit => unit) =>
  test_case(
    what ++ " forgets the numbers of a long session",
    `Slow,
    () => {
      let ty = arrow(ty_int(), t(Var(TyVar.of_written("a"))));
      TypHash.start_over(~kept=0, ());
      let before = hash(ty);
      run();
      check(bool, "few are kept", true, same_hash(before, hash(ty)));
      let one = TypHash.of_int(1);
      ignore(
        TypHash.combine(8, List.init(TypHash.most, ~f=_ => one)): TypHash.t,
      );
      check(bool, "full", true, Option.is_none(TypHash.hash(ty)));
      check(
        bool,
        "and still answered",
        true,
        Ascriptions.consistent_by_hash(ty, copy(ty)),
      );
      run();
      let after = hash(ty);
      check(bool, "a new number", false, same_hash(before, after));
      check(bool, "its copy's", true, same_hash(after, hash(copy(ty))));
    },
  );
let one = () => Exp.fresh(Atom(Int(Bigint.one)));

let tests = (
  "TypHash",
  [
    same("type abstraction", abs(binder("a")), abs(binder("a"))),
    differ("application argument", applied(ty_int()), applied(ty_bool())),
    differ(
      "type argument order",
      applied(t(TypTuple([ty_bool(), ty_int()]))),
      applied(t(TypTuple([ty_int(), ty_bool()]))),
    ),
    differ(
      "parameterized binder",
      abs(TPat.fresh(Param(binder("R"), [binder("a")]))),
      abs(TPat.fresh(Param(binder("R"), [binder("b")]))),
    ),
    differ(
      "binder tuple",
      abs(TPat.fresh(Tuple([binder("a"), binder("b")]))),
      abs(TPat.fresh(Tuple([binder("b"), binder("a")]))),
    ),
    differ(
      "parenthesized binder",
      abs(TPat.fresh(Parens(binder("a")))),
      abs(binder("a")),
    ),
    test_case(
      "recursive family cache preserves argument distinctions", `Quick, () => {
      for (_i in 1 to 2) {
        check(
          bool,
          "same",
          true,
          Ascriptions.consistent_by_hash(
            family(ty_int()),
            family(ty_int()),
          ),
        );
        check(
          bool,
          "different",
          false,
          Ascriptions.consistent_by_hash(
            family(ty_int()),
            family(ty_bool()),
          ),
        );
      }
    }),
    test_case("the corpus: one hash, one type", `Slow, census),
    /* 2254/F273 */
    test_case(
      "a recursion without a name that is an unbound variable",
      `Quick,
      () => {
        let unnamed = t(Rec(TPat.fresh(EmptyHole), variable("x")));
        List.iter([ty_int(), variable("x"), variable("y")], ~f=ty =>
          List.iter([(unnamed, ty), (ty, unnamed)], ~f=((a, b)) =>
            check(
              bool,
              Typ.pretty_print(a) ++ " and " ++ Typ.pretty_print(b),
              consistent_directly(a, b),
              Ascriptions.consistent_by_hash(a, b),
            )
          )
        );
      },
    ),
    test_case(
      "a label hole differs from a named label in consistent_by_hash and its direct oracle",
      `Quick,
      () => {
        let named = prod([labeled("a", ty_int())]);
        let hole =
          prod([
            Grammar.Labeled(
              IdTagged.IdTag.fresh(),
              Label.temp(EmptyHole),
              ty_int(),
            ),
          ]);
        List.iter(
          [(named, hole), (hole, named), (hole, hole)], ~f=((a, b)) =>
          check(
            bool,
            Typ.pretty_print(a) ++ " and " ++ Typ.pretty_print(b),
            consistent_directly(a, b),
            Ascriptions.consistent_by_hash(a, b),
          )
        );
      },
    ),
    /* (Cyrus's review of #2661) names interned: one name, one number; two
       names, two */
    test_case(
      "a name hashes the same each time, two names differently",
      `Quick,
      () => {
        check(
          bool,
          "the same name",
          true,
          same_hash(TypHash.of_string("Sun"), TypHash.of_string("Sun")),
        );
        check(
          bool,
          "two names",
          false,
          same_hash(TypHash.of_string("Sun"), TypHash.of_string("Moon")),
        );
        check(
          bool,
          "names that differ in one letter",
          false,
          same_hash(TypHash.of_string("ab"), TypHash.of_string("ac")),
        );
      },
    ),
    /* (Cyrus's review of #2661) two names found to collide under
       Hashtbl.hash and both seeded hashes, before names were interned */
    test_case(
      "two names that collided under Hashtbl.hash hash apart", `Quick, () =>
      check(
        bool,
        "hash apart",
        false,
        same_hash(
          TypHash.of_string("NPdr亿佴Ɩ"),
          TypHash.of_string("NPdr8jॽ4Pp"),
        ),
      )
    ),
    differ(
      "sums whose constructor names collided under Hashtbl.hash",
      sum([("NPdr亿佴Ɩ", Some(ty_int())), ("D", Some(ty_int()))]),
      sum([("NPdr8jॽ4Pp", Some(ty_int())), ("D", Some(ty_int()))]),
    ),
    differ(
      "sums that differ in one constructor's name",
      sum([("A", Some(ty_int())), ("B", None)]),
      sum([("A", Some(ty_int())), ("C", None)]),
    ),
    differ(
      "sums that differ in one constructor's payload",
      sum([("A", Some(ty_int())), ("B", None)]),
      sum([("A", Some(ty_bool())), ("B", None)]),
    ),
    differ(
      "a constructor with and without a payload",
      sum([("A", Some(ty_int())), ("B", None)]),
      sum([("A", None), ("B", None)]),
    ),
    remembered_is_direct,
    exact,
    exact_after_starting_over,
    starts_over("a check", () =>
      ignore(
        Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), one()),
      )
    ),
    starts_over("an evaluation", () =>
      ignore(Evaluator.evaluate(~env=Builtins.env_init, one()))
    ),
    same(
      "two copies of a type",
      arrow(ty_int(), ty_bool()),
      arrow(ty_int(), ty_bool()),
    ),
    same(
      "a copy with every id replaced",
      prod([labeled("x", ty_int()), labeled("y", ty_bool())]),
      prod([labeled("x", ty_int()), labeled("y", ty_bool())]),
    ),
    same(
      "an unknown's provenance does not count",
      t(Unknown(Internal)),
      t(Unknown(SynSwitch)),
    ),
    differ("Int and Bool", ty_int(), ty_bool()),
    differ(
      "arguments swapped",
      arrow(ty_int(), ty_bool()),
      arrow(ty_bool(), ty_int()),
    ),
    differ(
      "different labels",
      prod([labeled("x", ty_int())]),
      prod([labeled("y", ty_int())]),
    ),
    differ(
      "a labeled field and an unlabeled one",
      prod([labeled("x", ty_int())]),
      prod([Unlabeled(ty_int())]),
    ),
    differ("a list and its element", t(List(ty_int())), ty_int()),
    differ(
      "one more field",
      prod([Unlabeled(ty_int()), Unlabeled(ty_bool())]),
      prod([
        Unlabeled(ty_int()),
        Unlabeled(ty_bool()),
        Unlabeled(ty_int()),
      ]),
    ),
    {
      let a = TyVar.of_written("a");
      let a' = TyVar.fresh(~taken=TyVar.equal(a), a);
      differ("a type variable and its renaming", t(Var(a)), t(Var(a')));
    },
    test_case(
      "the same object, asked twice",
      `Quick,
      () => {
        let ty = arrow(ty_int(), t(List(ty_bool())));
        check(bool, "remembered", true, same_hash(hash(ty), hash(ty)));
      },
    ),
    test_case(
      "a sum with a projector in it gets no hash, and is still answered",
      `Quick,
      () => {
        let folded =
          t(
            Projector(
              {
                kind: Fold,
                model: "",
              },
              ty_int(),
            ),
          );
        let a = sum([("A", Some(folded)), ("B", None)]);
        let b = sum([("A", Some(ty_int())), ("B", None)]);
        check(bool, "None", true, Option.is_none(TypHash.hash(a)));
        check(
          bool,
          "consistent, computed",
          true,
          Ascriptions.consistent_by_hash(a, b),
        );
        check(
          bool,
          "inconsistent, computed",
          false,
          Ascriptions.consistent_by_hash(a, sum([("A", None)])),
        );
      },
    ),
    test_case("a type holding an expression gets no hash", `Quick, () =>
      check(
        bool,
        "None, so callers compute",
        true,
        Option.is_none(
          TypHash.hash(t(ProofOf(Exp.fresh(Atom(Bool(true)))))),
        ),
      )
    ),
  ],
);
