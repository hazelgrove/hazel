open Alcotest;
open Language;
module F = IdTagged.FreshGrammar;

let ids_of_exp = (e: Exp.t): list(Id.t) => {
  let found = ref([]);
  let _ =
    Grammar.map_exp_annotation(
      (a: IdTagged.IdTag.t) => {
        found := a.ids @ found^;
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
        found := a.ids @ found^;
        a;
      },
      t,
    );
  found^;
};

let check_disjoint = (msg, original, copy) =>
  check(
    list(string),
    msg,
    [],
    List.filter_map(copy, ~f=id =>
      List.mem(original, id, ~equal=Id.equal) ? Some(Id.show(id)) : None
    ),
  );

let labeled_prod = () =>
  F.Typ.prod_entries([
    F.Typ.labeled("a", F.Typ.int()),
    F.Typ.labeled("b", F.Typ.int()),
  ]);

/* Exp.iter_ids goes in a loop where map_term recurses, and visits the same. */
let iter_ids_laws =
  QuickAndSlow.law(
    ~quick=25,
    ~count=1000,
    "iter_ids visits what map_term does, in its order",
    QCheck_Util.arb_exp_full(~size=12, ~fuel=3, ~loose_rules=true, ()),
    e => {
      /* No generated pattern has an expression in it, as a malformed one can. */
      let e = F.Exp.(let_(F.Pat.multi_hole([Exp(e)]), e, int(1)));
      let visited = iter => {
        let found = ref([]);
        iter(ids => found := [ids, ...found^]);
        found^;
      };
      let by_map_term = (~patterns, note) => {
        let visit = (continue, t) => {
          note(IdTagged.ids(t));
          continue(t);
        };
        let _: Exp.t =
          patterns
            ? Exp.map_term(
                ~f_exp=visit,
                ~f_mod=visit,
                ~f_pat=visit,
                ~f_mpat=visit,
                e,
              )
            : Exp.map_term(~f_exp=visit, ~f_mod=visit, e);
        ();
      };
      let equal = List.equal(List.equal(Id.equal));
      /* A pattern is visited with what it is written in, before the
         expressions there, so with patterns the order differs. */
      let sorted = List.sort(~compare=List.compare(Id.compare));
      equal(
        visited(note => Exp.iter_ids(~f=note, e)),
        visited(by_map_term(~patterns=false)),
      )
      && equal(
           sorted(visited(note => Exp.iter_ids(~patterns=true, ~f=note, e))),
           sorted(visited(by_map_term(~patterns=true))),
         );
    },
  );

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
          "no ids shared with the original",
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
          "no ids shared with the original",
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
          "no ids shared with the original",
          ids_of_exp(e),
          ids_of_exp(Exp.replace_all_ids(e)),
        );
      },
    ),
    /* (a=(fun x -> x, fun y -> y), b=1).a holds the two functions of a,
       not none for the tuple holding b=1 */
    test_case(
      "A projection counts the functions of the entry it projects",
      `Quick,
      () => {
        let e =
          switch (
            Haz3lcore.Parser.to_term(
              "(a=(fun x -> x, fun y -> y), b=1).a",
              ~root=Exp,
            )
          ) {
          | Some(e) => e
          | None => fail("parse failure")
          };
        check(
          option(int),
          "functions",
          Some(2),
          Exp.get_num_of_functions(e),
        );
      },
    ),
  ]
  @ iter_ids_laws,
);
