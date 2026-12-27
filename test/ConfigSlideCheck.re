open Haz3lcore;
open Language;

/* Shared harness for the generated config slides (Colors, Shortcuts).

   Both are built as terms. Check that each slide satisfies its expected
   type and that analysis is engaged. Test_ColorConfiguration also checks
   evaluation through the color configuration applier. */

let zipper_of = (source: PersistentZipper.t): Zipper.t =>
  PersistentZipper.unpersist(source, ~root=Exp);

let statics = (~ana: Typ.t, source: PersistentZipper.t) => {
  let term = MakeTerm.from_zip_for_sem(zipper_of(source), ~root=Exp).term;
  Statics.mk(~ana, CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
};

let error_count = (~ana: Typ.t, source: PersistentZipper.t): int =>
  statics(~ana, source) |> fst |> Statics.Map.error_ids |> List.length;
