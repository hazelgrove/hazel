open Alcotest;
open Language;
module F = IdTagged.FreshGrammar;

/* Only occurrence ids are fresh. A copied binder also remembers
   where it was written, as a reference to another occurrence. */
let ids_of_exp = (e: Exp.t): list(Id.t) => {
  let found = ref([]);
  let _ =
    Grammar.map_exp_annotation(
      (a: IdTagged.IdTag.t) => {
        found := IdTagged.own_ids(a.ids) @ found^;
        a;
      },
      e,
    );
  found^;
};

let ids_of_typ = (t: Typ.t): list(Id.t) => {
  let found = ref([]);
  let _ =
    Grammar.map_typ_annotation(
      (a: IdTagged.IdTag.t) => {
        found := IdTagged.own_ids(a.ids) @ found^;
        a;
      },
      t,
    );
  found^;
};

let check_disjoint = (msg, original, copy) => {
  check(
    int,
    "same number of owned ids",
    List.length(original),
    List.length(copy),
  );
  check(
    list(string),
    msg,
    [],
    List.filter_map(copy, ~f=id =>
      List.mem(original, id, ~equal=Id.equal) ? Some(Id.show(id)) : None
    ),
  );
};

let labeled_prod = () =>
  F.Typ.prod_entries([
    F.Typ.labeled("a", F.Typ.int()),
    F.Typ.labeled("b", F.Typ.int()),
  ]);

let tests = (
  "Exp",
  [
    test_case(
      "A partial application's statics ids include its arguments' = tiles",
      `Quick,
      () => {
        /* f(a=1, _) */
        let eq = IdTagged.IdTag.fresh();
        let e: Exp.t =
          IdTagged.fresh(
            Grammar.DeferredAp(
              F.Exp.var("f"),
              [
                F.Exp.labeled(~ann=eq, "a", F.Exp.int(1)),
                Unlabeled(F.Exp.deferral(InAp)),
              ],
            ),
          );
        check(
          list(string),
          "the application's id, then the = tile's",
          List.map(~f=Id.to_string, IdTagged.ids(e) @ eq.ids),
          List.map(~f=Id.to_string, Exp.info_ids(e)),
        );
      },
    ),
    test_case(
      "Two copies of a module own fresh type binders, even in a signature hole",
      `Quick,
      () => {
        let check_copies = (ids, copy, original) => {
          let source = ids(original);
          let first = ids(copy(original));
          let second = ids(copy(original));
          check_disjoint("first copy and original", source, first);
          check_disjoint("second copy and original", source, second);
          check_disjoint("the two copies", first, second);
        };
        let e =
          F.Exp.module_([F.Mod.mod_type(F.TPat.var("T"), F.Typ.int())]);
        check_copies(ids_of_exp, Exp.replace_all_ids, e);
        let t = Typ.fresh(Sig(Open([F.Sig.multi_hole([Exp(e)])])));
        check_copies(ids_of_typ, Exp.replace_all_ids_typ, t);
      },
    ),
    test_case(
      "A copied theorem has a fresh fact name, even in a signature hole",
      `Quick,
      () => {
        let e =
          F.Exp.theorem(F.Hyp.var("t"), F.Exp.var("x"), F.Exp.int(1));
        check_disjoint(
          "the theorem",
          ids_of_exp(e),
          ids_of_exp(Exp.replace_all_ids(e)),
        );
        let t = Typ.fresh(Sig(Open([F.Sig.multi_hole([Exp(e)])])));
        check_disjoint(
          "the signature hole",
          ids_of_typ(t),
          ids_of_typ(Exp.replace_all_ids_typ(t)),
        );
      },
    ),
    test_case(
      "replace_all_ids refreshes labels and their = annotations",
      `Quick,
      () => {
        /* (fun (a=x) -> ((a=1, b=2) : (a=Int, b=Int)).a)((a=3)) */
        let e =
          F.Exp.ap(
            Forward,
            F.Exp.fn(
              F.Pat.tuple_entries([F.Pat.labeled("a", F.Pat.var("x"))]),
              F.Exp.dot(
                F.Exp.asc(
                  F.Exp.tuple_entries([
                    F.Exp.labeled("a", F.Exp.int(1)),
                    F.Exp.labeled("b", F.Exp.int(2)),
                  ]),
                  labeled_prod(),
                ),
                F.Label.label("a"),
              ),
              None,
              None,
            ),
            F.Exp.tuple_entries([F.Exp.labeled("a", F.Exp.int(3))]),
          );
        check_disjoint(
          "no occurrence ids shared with the original",
          ids_of_exp(e),
          ids_of_exp(Exp.replace_all_ids(e)),
        );
      },
    ),
    test_case(
      "replace_all_ids_typ refreshes labels and their = annotations",
      `Quick,
      () => {
        let t = labeled_prod();
        check_disjoint(
          "no occurrence ids shared with the original",
          ids_of_typ(t),
          ids_of_typ(Exp.replace_all_ids_typ(t)),
        );
      },
    ),
    test_case(
      "replace_all_ids refreshes labels and their = annotations in a filter",
      `Quick,
      () => {
        /* eval (a=1, b=2) in 0 */
        let e =
          F.Exp.filter(
            Filter({
              act: (Eval, All),
              pat:
                F.Exp.tuple_entries([
                  F.Exp.labeled("a", F.Exp.int(1)),
                  F.Exp.labeled("b", F.Exp.int(2)),
                ]),
            }),
            F.Exp.int(0),
          );
        check_disjoint(
          "no occurrence ids shared with the original",
          ids_of_exp(e),
          ids_of_exp(Exp.replace_all_ids(e)),
        );
      },
    ),
    test_case(
      "Written and inferred labels bind the same function",
      `Quick,
      () => {
        let source = "let (f,x) : (a=Int -> Int,b=Int) = (b=9,a=fun n -> f(n)) in f";
        switch (AtOnce.exp(source).term) {
        | Let(p, d, _) =>
          let g = RecursiveBinding.group(p, d);
          check(
            list(string),
            "recursive names",
            ["f"],
            List.map(g.functions, ~f=fst),
          );
        | _ => fail("expected a let")
        };
      },
    ),
    test_case(
      "definition_head selects the projected entry",
      `Quick,
      () => {
        let e = AtOnce.exp("(a=(1, 2), b=3, c=4).a");
        switch (RecursiveBinding.definition_head(e).term) {
        | Tuple([_, _]) => ()
        | _ => fail("expected the pair in a")
        };
      },
    ),
  ],
);
