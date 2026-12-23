/* TyVar: its equality, order and hash agree, so it can be a key of a
   Hashtbl or a sorted collection. */
open Alcotest;
open Language;

/* Variables of every form, from few names, numbers and sites, so that two
   of them are often equal. */
let arb_tyvar: QCheck.arbitrary(TyVar.t) = {
  let ids = [Id.mk(), Id.mk()];
  let gen =
    QCheck.Gen.(
      let name = oneof_list(["a", "b"]);
      let number = int_bound(2);
      let site =
        oneof([
          return(TyVar.Builtin),
          map(id => TyVar.Binder(id), oneof_list(ids)),
          map(n => TyVar.Opened(n), number),
        ]);
      oneof([
        map(TyVar.of_written, name),
        map2((x, n) => TyVar_Util.renamed(x, n + 1), name, number),
        map2(TyVar.at, name, site),
        map2(TyVar.bound, name, number),
      ])
    );
  QCheck.make(~print=TyVar.show, gen);
};

let law = (name, arb, holds) =>
  QCheck_alcotest.to_alcotest(
    ~speed_level=`Quick,
    QCheck.Test.make(~name, ~count=2000, arb, holds),
  );

let tests = (
  "TyVar",
  [
    test_case(
      "A reference to a binder is one key, however it is written",
      `Quick,
      () => {
        let table = Hashtbl.create(~size=16, (module TyVar));
        Hashtbl.set(table, ~key=TyVar.bound("a", 0), ~data=42);
        check(
          option(int),
          "found as b",
          Some(42),
          Hashtbl.find(table, TyVar.bound("b", 0)),
        );
      },
    ),
    law(
      "equal variables hash alike",
      QCheck.pair(arb_tyvar, arb_tyvar),
      ((x, y)) =>
      !TyVar.equal(x, y) || Int.equal(TyVar.hash(x), TyVar.hash(y))
    ),
    law(
      "compare is 0 just for equal variables, and its sign turns with them",
      QCheck.pair(arb_tyvar, arb_tyvar),
      ((x, y)) => {
        let c = TyVar.compare(x, y);
        Bool.equal(c == 0, TyVar.equal(x, y))
        && Sign.equal(
             Int.sign(c),
             Sign.flip(Int.sign(TyVar.compare(y, x))),
           );
      },
    ),
    law(
      "compare is transitive",
      QCheck.triple(arb_tyvar, arb_tyvar, arb_tyvar),
      ((x, y, z)) =>
      TyVar.compare(x, y) > 0
      || TyVar.compare(y, z) > 0
      || TyVar.compare(x, z) <= 0
    ),
  ],
);
