/* TypHash: a Merkle hash of a type, ignoring ids, remembered per type
   object. Separate copies of one type hash alike, which is what lets the
   evaluator answer is_consistent once per pair of types instead of once
   per copy (Ascriptions.consistent_by_hash). */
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

/* [n] fields, then [last], then a tuple of [n] such fields again */
let ends_in_own_start = (n, field: unit => Typ.t, last: Typ.t): Typ.t => {
  let fields = () => List.init(n, ~f=_ => field());
  unlabeled(fields() @ [last, unlabeled(fields())]);
};

let same = (name, a, b) =>
  test_case(
    name,
    `Quick,
    () => {
      check(bool, "separate objects", false, phys_equal(a, b));
      check(triple(int, int, int), "hash alike", hash(a), hash(b));
    },
  );

let differ = (name, a, b) =>
  test_case(name, `Quick, () =>
    check(bool, "hash apart", false, Poly.equal(hash(a), hash(b)))
  );

let variable = name => t(Var(TyVar.of_written(name)));

let applied = arg => t(TypParamAp(variable("R"), arg));

/* Only the scope's own T survives normalization. A new application key
   must not persist in either scope, even after a release. */
let application_counts = named => {
  let count = ctx => {
    ignore(Typ.normalize(ctx, applied(ty_int())));
    ignore(Typ.normalize(ctx, variable("T")));
    Typ.forms_held(ctx);
  };
  (count(Ctx.empty), count(named));
};

/* A variable crossing the combined name limit must get a fresh number
   on the next run. Live types and copies must still agree. */
let start_over = (what, run: unit => unit) =>
  test_case(
    what ++ " forgets the names of a long session",
    `Quick,
    () => {
      TypHash.start_over();
      let named =
        Ctx.extend_alias(
          Ctx.empty,
          TyVar.of_written("T"),
          Id.mk(),
          ty_int(),
        );
      let counts = application_counts(named);
      check(pair(int, int), "only T in the new scope", (0, 1), counts);
      check(pair(int, int), "same run", counts, application_counts(named));
      let site = Sig.fresh(EmptyHole);
      let signature = () => t(Sig(Closed(ClosedSig.of_items([site]))));
      let original = signature();
      let cast = ty => Option.value_exn(Typ.hash_for_cast(ty));
      let old_cast = cast(original);
      for (i in TypHash.names_known() to TypHash.names_kept - 1) {
        ignore(TypHash.of_string(what ++ Int.to_string(i)));
      };
      TypHash.start_over();
      check(
        int,
        "keep exactly the limit",
        TypHash.names_kept,
        TypHash.names_known(),
      );
      let name = what ++ "Overflow";
      let before = variable(name);
      let old_hash = hash(before);
      check(
        int,
        "count the variable",
        TypHash.names_kept + 1,
        TypHash.names_known(),
      );
      run();
      check(bool, "few", true, TypHash.names_known() < TypHash.names_kept);
      check(int, "released the named scope", 0, Typ.forms_held(named));
      check(
        pair(int, int),
        "after release",
        (0, 1),
        application_counts(named),
      );
      let after = hash(before);
      check(
        triple(int, int, int),
        "same site",
        cast(original),
        cast(signature()),
      );
      check(
        bool,
        "fresh site number",
        false,
        Poly.equal(old_cast, cast(original)),
      );
      check(
        triple(int, int, int),
        "hash alike",
        after,
        hash(variable(name)),
      );
      check(
        bool,
        "fresh numbers after reset",
        false,
        Poly.equal(old_hash, after),
      );
    },
  );

let one = () => Exp.fresh(Atom(Int(Bigint.one)));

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

/* Same hash, the same type up to ids and provenance (Typ.fast_equal). */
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
           if (!Typ.fast_equal(first, ty)) {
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

/* A copy with every unknown's provenance changed: new objects, the same
   hash, so a remembered answer is what it gets. */
let twin = (ty: Typ.t): Typ.t =>
  Typ.map_term(
    ~f_typ=
      (continue, t: Typ.t) =>
        switch (Typ.written_term(t)) {
        | Unknown(_) => Typ.with_term(t, Unknown(Internal))
        | _ => continue(t)
        },
    ty,
  );

/* The type with one of its atoms or labels changed, the [n]th if one counts
   around. Two types drawn apart hardly ever share a key by mistake; a type and
   its near miss do as soon as the key leaves out that part. None if it has
   neither. */
let near_miss = (n: int, ty: Typ.t): option(Typ.t) => {
  let change = place => {
    let seen = ref(0);
    let is_here = () => {
      incr(seen);
      seen^ == place;
    };
    let changed =
      Typ.map_term(
        ~f_typ=
          (go, t: Typ.t) =>
            switch (Typ.written_term(t)) {
            | Atom(c) when is_here() =>
              Typ.with_term(t, Atom(Atom.equal_cls(c, Int) ? String : Int))
            /* A hole's contents are provenance, which a key leaves out. */
            | Unknown(_) => t
            /* Look for a place in every part. */
            | _ => go(t)
            },
        ~f_label=
          (go, l: Label.t) =>
            switch (l.term) {
            | Label(name) when is_here() => {
                ...l,
                term: Label(name ++ "_"),
              }
            /* Any other label has no name to change. */
            | _ => go(l)
            },
        ty,
      );
    (changed, seen^);
  };
  let (_, places) = change(0);
  places == 0 ? None : Some(fst(change(1 + n % places)));
};

let consistent_directly = Ascriptions.consistent_directly;

/* An open signature, a projector, an expression literal or unparsed
   binder or label anywhere in the type rules out a structural key.
   An unknown's contents are provenance and play no part. */
let needs_direct_check = ty => {
  let found = ref(false);
  let note = part => {
    found := true;
    part;
  };
  ignore(
    Typ.map_term(
      ~f_typ=
        (go, t: Typ.t) =>
          switch (Typ.written_term(t)) {
          | Projector(_)
          | Path(Literal(_))
          | Sig(Open(_)) => note(t)
          | Unknown(_) => t
          /* Look for the same syntax in every part. */
          | _ => go(t)
          },
      ~f_label=
        (go, l: Label.t) =>
          switch (l.term) {
          | MultiHole(_) => note(l)
          /* Other labels have no unparsed contents. */
          | _ => go(l)
          },
      ~f_tpat=
        (go, p: TPat.t) =>
          switch (p.term) {
          | MultiHole(_) => note(p)
          /* A parameter group or tuple can contain another binder. */
          | _ => go(p)
          },
      ty,
    ),
  );
  found^;
};

/* The remembered answer agrees with the direct one in either order,
   including after a change to the provenance of unknowns. */
let remembered_is_direct = (a, b) =>
  List.for_all(
    [(a, b), (twin(a), twin(b)), (b, a), (twin(b), twin(a))],
    ~f=((x, y)) =>
    Bool.equal(
      Ascriptions.consistent_by_hash(x, y),
      consistent_directly(x, y),
    )
  );

let consistency_law = {
  let direct = QuickAndSlow.aim(~minimum=1, "unhashable syntax");
  let deferred = QuickAndSlow.aim("deferred types");
  let compared = QuickAndSlow.aim(~minimum=100, "runtime comparisons");
  let near = QuickAndSlow.aim(~minimum=100, "types beside their near miss");
  let gen =
    QCheck.Gen.oneof_weighted([
      (2, QCheck_Util.arb_typ(~minimal_idents=true, 5).gen),
      (1, QCheck_Util.arb_typ_full(~size=2, ~fuel=2, ()).gen),
    ]);
  let arb = QCheck.make(~print=Typ.show, gen);
  let check_key = ty =>
    if (needs_direct_check(ty)) {
      QuickAndSlow.reach(direct);
      Option.is_none(TypHash.hash(ty))
      || QCheck.Test.fail_report("unhashable syntax got a key");
    } else {
      true;
    };
  let ctx = Builtins.ctx_init(None);
  let close = ty => TypeDecl.close(ctx, Typ.resolve_vars(ctx, ty));
  let is_function = Typ.somewhere(TypDeferral.is_deferral);
  QuickAndSlow.law(
    ~quick=30,
    ~count=1500,
    ~aims=[direct, deferred, compared, near],
    ~slow_cases={
      let types = QCheck.oneof([arb, QCheck_Util.arb_typ_full()]);
      QCheck.triple(types, types, QCheck.nat_small);
    },
    "the remembered consistency answer is the direct one, both ways",
    QCheck.triple(arb, arb, QCheck.nat_small),
    ((x, y, n)) => {
      let safe = check_key(x) && check_key(y);
      /* Signatures have been closed by the time they reach a cast. */
      let (a, b) = (close(x), close(y));
      if (is_function(a) || is_function(b)) {
        /* A deferred application is a type function, outside the runtime count. */
        QuickAndSlow.reach(deferred);
        safe && remembered_is_direct(a, b);
      } else {
        QuickAndSlow.reach(compared);
        safe
        && remembered_is_direct(a, b)
        && Option.for_all(
             near_miss(n, a),
             ~f=missed => {
               QuickAndSlow.reach(near);
               /* The type itself first, so that its answer is there to be
                  taken for the other's. */
               remembered_is_direct(a, a) && remembered_is_direct(a, missed);
             },
           );
      };
    },
  );
};

let binder = name => TPat.fresh(Var(TyVar.of_written(name)));
let abs = p => t(TypAbs(p, variable("a")));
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

/* A surviving type and a fresh copy must still share a key after the
   name tables turn over, including at cast sites. */
let same_after_release = steps => {
  let site = Sig.fresh(EmptyHole);
  let drawn = QCheck_Util.shared_typ(steps);
  let with_site = ty =>
    arrow(ty, t(Sig(Closed(ClosedSig.of_items([site])))));
  let live = with_site(drawn);
  /* A second draw would mint independent holes in tuple labels.
     Copy the type at the same written sites, as for the signature. */
  let copy = () => with_site(twin(drawn));
  let keys = ty => (hash(ty), Option.value_exn(Typ.hash_for_cast(ty)));
  ignore(keys(live));
  () => Poly.equal(keys(live), keys(copy()));
};

/* Share one release across a batch of types. */
let release_law = {
  let batch =
    QCheck.list_size(
      QCheck.Gen.pure(50),
      QCheck_Util.arb_shared_typ(~steps=8),
    );
  QuickAndSlow.law(
    ~quick=1,
    ~count=20,
    ~parts=1,
    "live types and fresh copies agree after name release",
    batch,
    cases => {
      let checks = List.map(cases, ~f=same_after_release);
      for (i in 0 to TypHash.names_kept) {
        ignore(TypHash.of_string("fill" ++ Int.to_string(i)));
      };
      TypHash.start_over();
      TypHash.names_known() == 0 && List.for_all(checks, ~f=check => check());
    },
  );
};

let tests = (
  "TypHash",
  [
    differ(
      "a type and a module with the same label select different slots",
      Typ.project(variable("M"), ["T"]),
      Typ.project(~last=ModuleStep, variable("M"), ["T"]),
    ),
    differ(
      "a projection from a type and a projection from a module",
      t(ProdProjection(variable("M"), Label.temp(Label("T")))),
      Typ.project(variable("M"), ["T"]),
    ),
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
      "signature holes defer to the payload's cast in both checks",
      `Quick,
      () => {
        let signature = items => t(Sig(Closed(ClosedSig.of_items(items))));
        let empty = signature([]);
        let hole = signature([Sig.fresh(EmptyHole)]);
        let required = signature([Sig.val_item(~id=Id.mk(), "x", ty_int())]);
        let con = ty => sum([("A", Some(ty)), ("B", None)]);
        let check_both = (a, b, expected) =>
          List.iter(
            [(a, b), (b, a)],
            ~f=((x, y)) => {
              check(bool, "direct", expected, consistent_directly(x, y));
              check(
                bool,
                "remembered",
                expected,
                Ascriptions.consistent_by_hash(x, y),
              );
            },
          );
        check_both(empty, hole, true);
        check_both(con(empty), con(hole), true);
        check_both(con(required), con(hole), true);
        check_both(con(required), con(empty), false);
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
        /* Even if a pending extension has an unknown head, filling its
           label hole can still change the fields. */
        let pending = t(ProdExtension(named, hole));
        List.iter(
          [
            (named, hole),
            (hole, named),
            (hole, hole),
            (pending, named),
            (named, pending),
          ],
          ~f=((a, b)) =>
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
          triple(int, int, int),
          "the same name",
          TypHash.of_string("Sun"),
          TypHash.of_string("Sun"),
        );
        check(
          bool,
          "two names",
          false,
          Poly.equal(TypHash.of_string("Sun"), TypHash.of_string("Moon")),
        );
        check(
          bool,
          "names that differ in one letter",
          false,
          Poly.equal(TypHash.of_string("ab"), TypHash.of_string("ac")),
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
        Poly.equal(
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
    /* strudelize's sound.hz: a pair's running hash met its own last
       part, the same pair, and cancelled to zero */
    differ(
      "two tuples that end in a copy of their own first two parts",
      unlabeled([ty_int(), ty_bool(), unlabeled([ty_int(), ty_bool()])]),
      unlabeled([ty_bool(), ty_int(), unlabeled([ty_bool(), ty_int()])]),
    ),
    /* other shapes that cancelled to zero */
    differ(
      "an empty tuple in a tuple, and a field with a tuple of it",
      unlabeled([unlabeled([])]),
      unlabeled([ty_int(), unlabeled([ty_int()])]),
    ),
    differ(
      "a tuple's own start before its last field",
      unlabeled([
        ty_int(),
        ty_bool(),
        unlabeled([ty_int(), ty_bool()]),
        ty_int(),
      ]),
      unlabeled([
        ty_bool(),
        ty_int(),
        unlabeled([ty_bool(), ty_int()]),
        ty_int(),
      ]),
    ),
    /* a type with no parts is hashed from its tag alone, an int: 1026 for
       Unknown. A tuple of that many fields
       must not be confused with that part following them. */
    differ(
      "Unknown after 1026 fields, then a copy of them",
      ends_in_own_start(1026, ty_int, t(Unknown(Internal))),
      ends_in_own_start(1026, ty_bool, t(Unknown(Internal))),
    ),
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
        check(triple(int, int, int), "remembered", hash(ty), hash(ty));
      },
    ),
    test_case(
      "parts that differ only in the same bit do not cancel", `Quick, ()
      /* With a multiply and no finalizer, a difference in a part only
         moved toward the high bits, so two of three parts flipped in
         bit 28 or 29 hashed alike. Every bit, and every two of three
         parts. */
      =>
        for (k in 0 to 29) {
          let f = 1 lxor 1 lsl k;
          let h = parts =>
            TypHash.combine(8, List.map(parts, ~f=TypHash.of_int));
          let name = what => Printf.sprintf("bit %d, parts %s", k, what);
          check(
            bool,
            name("1, 2"),
            false,
            Poly.equal(h([1, 1, 1]), h([f, f, 1])),
          );
          check(
            bool,
            name("1, 3"),
            false,
            Poly.equal(h([1, 1, 1]), h([f, 1, f])),
          );
          check(
            bool,
            name("2, 3"),
            false,
            Poly.equal(h([1, 1, 1]), h([1, f, f])),
          );
        }
      ),
    test_case(
      "a number of parts is not confused with another form's tag",
      `Quick,
      () => {
        /* The tags 7 and 8 are the ints 7080 and 8089. If a number of parts
           were hashed as its own int, form 7 with 8089 parts and form 8 with
           7080 would start alike, and the second, placed in the first after
           the parts they share, would cancel them. */
        let parts = (n, x) => List.init(n, ~f=_ => TypHash.of_int(x));
        let h = x => {
          let shared = parts(7080, x);
          TypHash.combine(
            7,
            shared @ [TypHash.combine(8, shared)] @ parts(1008, 3),
          );
        };
        check(bool, "hash apart", false, Poly.equal(h(1), h(2)));
      },
    ),
    start_over("a check", () =>
      ignore(
        Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), one()),
      )
    ),
    start_over("an evaluation", () =>
      ignore(Evaluator.evaluate(~env=Builtins.env_init, one()))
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
    ...release_law @ consistency_law,
  ],
);
