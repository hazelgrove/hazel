/* The ids statics gives the nodes of an elaboration: distinct within a run,
   and the same on every run, which the incremental evaluator relies on to
   find its cached results. */

open Language;
open Test_Statics_Prelude;

let parse = parse_exp;

/* Property: ids are persistent. Running statics twice on the same term
   records an entry at the same ids, each with an `elab_term` rooted at the
   same id, and that root has an entry of its own.

   What this catches: an elaboration step minting an id the incremental
   evaluator cannot cache at. The evaluator keys its cache by these ids and
   reads what it knows about each one from the info map, so a root needs
   both an id that is the same on every run (not `Exp.fresh`) and an entry
   in the map (not an id built after statics ran). */
type elab_id_drift =
  | Drifted({
      info_id: Id.t,
      first: option(Id.t),
      second: option(Id.t),
    })
  | NoEntry({
      info_id: Id.t,
      root: Id.t,
    });

let show_elab_id_drift =
  fun
  | Drifted({info_id, first, second}) => {
      let show = Option.value_map(~default="no entry", ~f=Id.to_string);
      Printf.sprintf(
        "info %s: elab_term rooted at %s, then at %s",
        Id.to_string(info_id),
        show(first),
        show(second),
      );
    }
  | NoEntry({info_id, root}) =>
    Printf.sprintf(
      "info %s: elab_term rooted at %s, which has no entry",
      Id.to_string(info_id),
      Id.to_string(root),
    );

let elab_roots = (info_map: Statics.Map.t): Id.Map.t(Id.t) =>
  Id.Map.fold(info_map, ~init=Id.Map.empty, ~f=(~key as info_id, ~data, acc) =>
    switch (data) {
    | Info.InfoExp({elab_term, _}) =>
      Id.Map.set(acc, ~key=info_id, ~data=Exp.rep_id(elab_term))
    | _ => acc
    }
  );

/* `Statics.mk` is memoized, so a second call would just return the first
   run's map: run the uncached analysis twice instead. */
let uncached_info_map = (exp: Language.Exp.t): Statics.Map.t => {
  let (_, _, m) =
    Statics.uexp_to_info_map(
      ~ctx=Builtins.ctx_init(Some(Int)),
      ~ancestors=[],
      exp,
      Id.Map.empty,
    );
  m;
};

let elab_ids_drifting =
    (_: Statics.Map.t, exp: Language.Exp.t): list(elab_id_drift) => {
  let first_map = uncached_info_map(exp);
  let first = elab_roots(first_map);
  let drifted =
    Id.Map.merge(
      first,
      elab_roots(uncached_info_map(exp)),
      ~f=(~key as info_id, both) => {
        let (first, second) =
          switch (both) {
          | `Both(a, b) => (Some(a), Some(b))
          | `Left(a) => (Some(a), None)
          | `Right(b) => (None, Some(b))
          };
        Option.equal(Id.equal, first, second)
          ? None
          : Some(
              Drifted({
                info_id,
                first,
                second,
              }),
            );
      },
    )
    |> Id.Map.data;
  let no_entry =
    Id.Map.to_alist(first)
    |> List.filter_map(~f=((info_id, root)) =>
         Id.Map.mem(first_map, root)
           ? None
           : Some(
               NoEntry({
                 info_id,
                 root,
               }),
             )
       );
  drifted @ no_entry;
};

/* Every id anywhere in a term, not just its root. A synthesized wrapper deep
   inside an elaboration (`Exp.fresh` on a label or on a `TupLabel`) drifts
   between runs even when the entry's root is a source id. `map_term` walks
   every constructor, so this needs no hand-written traversal to keep in
   step with the grammar. */
let ids_in_term = (e: Language.Exp.t): list(Id.t) => {
  let acc = ref([]);
  let collect = (cont, term) => {
    acc := IdTagged.ids(term) @ acc^;
    cont(term);
  };
  let _ = Exp.map_term(~f_exp=collect, ~f_pat=collect, ~f_typ=collect, e);
  acc^;
};

let ids_in_pat = (p: Language.Pat.t): list(Id.t) => {
  let acc = ref([]);
  let collect = (cont, term) => {
    acc := IdTagged.ids(term) @ acc^;
    cont(term);
  };
  let _ = Pat.map_term(~f_exp=collect, ~f_pat=collect, ~f_typ=collect, p);
  acc^;
};

let ids_in_typ = (t: Language.Typ.t): list(Id.t) => {
  let acc = ref([]);
  let collect = (cont, term) => {
    acc := IdTagged.ids(term) @ acc^;
    cont(term);
  };
  let _ = Typ.map_term(~f_exp=collect, ~f_pat=collect, ~f_typ=collect, t);
  acc^;
};

/* Property: every id in every entry's elaborated term is present on both
   runs. Stricter than `elab_ids_drifting`, which only looks at each root.
   Patterns and types are checked too: label filling happens on the pattern
   side as well, and a fresh id there drifts just as surely. */
let elab_nested_ids_drifting =
    (_: Statics.Map.t, exp: Language.Exp.t): list(string) => {
  let all_ids = (m: Statics.Map.t): list(Id.t) =>
    Id.Map.fold(m, ~init=[], ~f=(~key as _, ~data as info, acc) =>
      List.dedup_and_sort(
        ~compare=Id.compare,
        (
          switch (info) {
          | Info.InfoExp({elab_term, _}) => ids_in_term(elab_term)
          | Info.InfoPat({elab_term, _}) => ids_in_pat(elab_term)
          | Info.InfoTyp({user_term, _}) => ids_in_typ(user_term)
          | _ => []
          }
        )
        @ acc,
      )
    );
  let first = all_ids(uncached_info_map(exp));
  let second = all_ids(uncached_info_map(exp));
  let missing =
    List.filter(~f=id => !List.mem(second, id, ~equal=Id.equal), first);
  let extra =
    List.filter(~f=id => !List.mem(first, id, ~equal=Id.equal), second);
  List.map(~f=id => "only in first run: " ++ Id.to_string(id), missing)
  @ List.map(~f=id => "only in second run: " ++ Id.to_string(id), extra);
};

let qcheck_elab_ids_persist =
  QCheck.Test.make(
    ~name="Elaboration ids are the same on every run",
    ~count=1000,
    QCheck_Util.arb_exp_full(),
    exp => {
      check_no_violations(
        ~violations=elab_ids_drifting,
        ~show=show_elab_id_drift,
        ~msg="every entry's elab_term is rooted at the same id on both runs",
        exp,
      );
      true;
    },
  );

let qcheck_elab_nested_ids_persist =
  QCheck.Test.make(
    ~name="Every id in an elaboration is the same on every run",
    ~count=2000,
    QCheck_Util.arb_exp_full(),
    exp => {
    switch (safe_statics(exp)) {
    | `Skip => QCheck.assume_fail()
    | `Ok(_) =>
      switch (elab_nested_ids_drifting(Statics.Map.empty, exp)) {
      | [] => true
      | violations =>
        Alcotest.fail(
          "Elaboration ids drift between runs:\n"
          ++ String.concat(~sep="\n", violations),
        )
      }
    }
  });

/* The ids more than one expression or pattern of a program's elaboration
   has. Types are left out: one that statics makes up takes no id. */
let elab_repeated_ids = (src: string): list(string) => {
  let exp = parse(src);
  switch (Statics.Map.lookup_exp(Exp.rep_id(exp), uncached_info_map(exp))) {
  | None => ["no entry for " ++ src]
  | Some({elab_term, _}) =>
    let acc = ref([]);
    let collect = (cont, term) => {
      acc := IdTagged.ids(term) @ acc^;
      cont(term);
    };
    let _ = Exp.map_term(~f_exp=collect, ~f_pat=collect, elab_term);
    acc^
    |> List.filter(~f=id => !Id.equal(id, Id.invalid))
    |> List.find_all_dups(~compare=Id.compare)
    |> List.map(~f=Id.show);
  };
};

let no_nested_id_drift = (src: string) =>
  switch (elab_nested_ids_drifting(Statics.Map.empty, parse(src))) {
  | [] => ()
  | violations =>
    Alcotest.fail(
      src
      ++ ": elaboration ids drift:\n"
      ++ String.concat(~sep="\n", violations),
    )
  };

let tests = (
  "Statics.ElabIds",
  [
    QCheck_alcotest.to_alcotest(qcheck_elab_ids_persist),
    QCheck_alcotest.to_alcotest(qcheck_elab_nested_ids_persist),
    /* A list pattern whose elements have no common type is typed `[?]`; the
       fixpoint's body cast carries that type into the elaboration. */
    Alcotest.test_case(
      "Every id in an elaboration persists: fix [_:(()), `a`] -> undefined",
      `Quick,
      () =>
      Alcotest.(check(list(string)))(
        "drifting ids",
        [],
        elab_nested_ids_drifting(
          Statics.Map.empty,
          parse("fix [_:(()), `a`] -> undefined"),
        ),
      )
    ),
    Alcotest.test_case(
      "Elaboration ids persist: (1, 2) : (a=Int, b=Int)", `Quick, () =>
      check_no_violations_never_skipped(
        ~violations=elab_ids_drifting,
        ~show=show_elab_id_drift,
        ~msg="every entry's elab_term is rooted at the same id on both runs",
        parse("(1, 2) : (a=Int, b=Int)"),
      )
    ),
    Alcotest.test_case(
      "Nested elaboration ids persist: (1, 2) : (a=Int, b=Int)", `Quick, () =>
      check_no_violations_never_skipped(
        ~violations=elab_nested_ids_drifting,
        ~show=msg => msg,
        ~msg="every id in every elab_term is the same on both runs",
        parse("(1, 2) : (a=Int, b=Int)"),
      )
    ),
    Alcotest.test_case(
      "Elaboration ids persist: (1, 2) : (b=Int, a=Int)", `Quick, () =>
      check_no_violations_never_skipped(
        ~violations=elab_ids_drifting,
        ~show=show_elab_id_drift,
        ~msg="every entry's elab_term is rooted at the same id on both runs",
        parse("(1, 2) : (b=Int, a=Int)"),
      )
    ),
    Alcotest.test_case(
      "Elaboration ids persist: partially labelled tuple", `Quick, () =>
      check_no_violations_never_skipped(
        ~violations=elab_ids_drifting,
        ~show=show_elab_id_drift,
        ~msg="every entry's elab_term is rooted at the same id on both runs",
        parse("(a=1, 2) : (a=Int, b=Int)"),
      )
    ),
    Alcotest.test_case("Elaboration ids persist: singleton lift", `Quick, () =>
      check_no_violations_never_skipped(
        ~violations=elab_ids_drifting,
        ~show=show_elab_id_drift,
        ~msg="every entry's elab_term is rooted at the same id on both runs",
        parse("(1, 2) : (a=(Int, Int))"),
      )
    ),
    /* Elaborating the *pattern* side of a labeled-tuple ascription fills in
       labels the same way the expression side does. */
    Alcotest.test_case(
      "Elaboration ids persist: labeled tuple pattern", `Quick, () =>
      List.iter(
        [
          "let f : (a=Int, b=Int) -> Int = fun (a, b) -> 0 in f",
          "let (a, b) : (a=Int, b=Int) = (1, 2) in a",
          "case (1, 2) | (a, b) => 0 end : (a=Int, b=Int) -> Int",
        ],
        ~f=src =>
        check_no_violations_never_skipped(
          ~violations=elab_nested_ids_drifting,
          ~show=msg => msg,
          ~msg="every id in every elab_term is the same on both runs",
          parse(src),
        )
      )
    ),
    Alcotest.test_case(
      "Elaboration ids persist: singleton-lifted pattern", `Quick, () =>
      List.iter(
        [
          "let f : (a=(Int, Int)) -> Int = fun (x, y) -> 0 in f",
          "let x : (a=(Int, Int)) = (1, 2) in x",
          "case (1, 2) | x => 0 end : (a=(Int, Int)) -> Int",
        ],
        ~f=src =>
        check_no_violations_never_skipped(
          ~violations=elab_nested_ids_drifting,
          ~show=msg => msg,
          ~msg="every id in every elab_term is the same on both runs",
          parse(src),
        )
      )
    ),
    /* A cons whose tail is not a list gets a cast at elaboration, a node
       statics makes up. */
    Alcotest.test_case("Elaboration ids persist: ?:: ?", `Quick, () =>
      no_nested_id_drift("?:: ?")
    ),
    Alcotest.test_case("Elaboration ids persist: 1:: 2", `Quick, () =>
      no_nested_id_drift("1:: 2")
    ),
    Alcotest.test_case("Elaboration ids persist: ():: []", `Quick, () =>
      no_nested_id_drift("():: []")
    ),
    /* A type statics makes up (the `Bool` of a comparison, the list type a
       cons pattern's tail is checked at) reaches the elaboration as a list's
       element type or a cast, so it must not take a fresh id. */
    Alcotest.test_case("Elaboration ids persist: [1 == 2]", `Quick, () =>
      no_nested_id_drift("[1 == 2]")
    ),
    Alcotest.test_case("Elaboration ids persist: [1 == 2, ?]", `Quick, () =>
      no_nested_id_drift("[1 == 2, ?]")
    ),
    Alcotest.test_case(
      "Elaboration ids persist: a cons pattern's tail in a list", `Quick, () =>
      no_nested_id_drift("case ? | _ :: tl => [tl] | _ => ? end")
    ),
    Alcotest.test_case("Elaboration ids persist: [[(a=1)].a]", `Quick, () =>
      no_nested_id_drift("[[(a=1)].a]")
    ),
    Alcotest.test_case(
      "Elaboration ids persist: a shorthand function member with a signature",
      `Quick,
      () =>
      List.iter(
        [
          "let m : { let f : Int -> Int } = { let f(x) = x } in m",
          "let m : { let f : Int -> Int } = { let f(x) = f(x) } in m",
        ],
        ~f=no_nested_id_drift,
      )
    ),
    /* Each level of a nested one-field type a value or a pattern is lifted
       into makes up nodes of its own, with ids of their own. */
    Alcotest.test_case(
      "Elaboration ids are distinct: nested singleton lifts", `Quick, () =>
      List.iter(
        [
          "let p : (a=(b=Int)) = 5 in p",
          "let p : (a=(b=(c=Int))) = 5 in p",
          "let f : (a=(b=Int)) -> Int = fun x -> x in f",
          "case 5 | (x : (a=(b=(c=Int)))) => x end",
        ],
        ~f=src => {
          no_nested_id_drift(src);
          Alcotest.(check(list(string), src, [], elab_repeated_ids(src)));
        },
      )
    ),
  ],
);
