/* TyVar: its equality, order and hash agree, so it can be a key of a
   Hashtbl or a sorted collection. */
open Language;

/* Variables of every form, from few names, renamings and sites, so that two
   of them are often equal. */
let arb_tyvar: QCheck.arbitrary(TyVar.t) = {
  let ids = [Id.mk(), Id.mk()];
  let gen =
    QCheck.Gen.
      /* "a1" is what numbering "a" apart would first give. */
      (
        let name = oneof_list(["a", "b", "a1"]);
        let number = int_bound(2);
        let site =
          oneof([
            return(TyVar.Builtin),
            map(id => TyVar.Binder(id), oneof_list(ids)),
          ]);
        oneof([
          map(TyVar.of_written, name),
          map2((x, n) => TyVar_Util.renamed(x, n + 1), name, number),
          map2(TyVar.at, name, site),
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
      "written_apart gives distinct variables distinct names, and a variable that shares its name with none that name",
      QCheck.list_size(QCheck.Gen.int_bound(6), arb_tyvar),
      xs => {
        let apart = TyVar.written_apart(xs);
        let distinct = List.dedup_and_sort(xs, ~compare=TyVar.compare);
        let shares_name = x =>
          List.count(distinct, ~f=y =>
            String.equal(TyVar.written(x), TyVar.written(y))
          )
          > 1;
        !
          List.contains_dup(
            List.map(distinct, ~f=apart),
            ~compare=String.compare,
          )
        && List.for_all(distinct, ~f=x =>
             shares_name(x) || String.equal(apart(x), TyVar.written(x))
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
