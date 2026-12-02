open Haz3lcore;
open Language;
open QCheck;
open MenhirParser;

/**
 * Render a core expression as editable syntax, for QCheck counterexamples and
 * Alcotest failure output. Not `of_core(_, CoreSettings.off)`: that hides
 * ascriptions and folds function bodies, so expressions `Equality.semantic`
 * counts as different can print identically.
 */
let show_core_exp = exp =>
  exp
  |> ExpToSegment.Syntax.exp_to_segment(
       ~settings=ExpToSegment.Settings.editable(~inline=true),
       _,
     )
  |> Printer.of_segment(~holes="?", _);

/* The same, for an elaborated or evaluated expression */
let show_internal_exp = exp =>
  exp
  |> ExpToSegment.exp_to_segment(
       ~settings=ExpToSegment.Settings.editable(~inline=true),
       _,
     )
  |> Printer.of_segment(~holes="?", _);

/**
 * An arbitrary generator for written expressions.
 * This uses the generator from the menhirParser AST to produce random instances of `Exp.t`
 * for property-based testing.
 */
let arb_exp = (~minimal_idents: bool, size: int) => {
  let arb_exp =
    map(
      ~rev=
        (core_exp: SyntaxTerm.Exp.t) => {
          core_exp
          |> Grammar.Syntax.map_exp_t(_ => false)
          |> Conversion.Exp.of_core
        },
      (menhir_exp: AST.exp) =>
        Conversion.Exp.of_menhir_ast(menhir_exp)
        |> Grammar.Syntax.map_exp_t(_ => IdTagged.IdTag.fresh()),
      AST.arb_exp(~minimal_idents, size),
    );
  set_print(show_core_exp, arb_exp);
};

/**
 * Render a type as editable syntax, for QCheck counterexamples and Alcotest
 * failure output. The `Typ.show` deriver prints the whole IdTagged record,
 * which buries the type in annotation noise.
 */
let show_ty = ty =>
  ty
  |> TypToSegment.typ_to_segment(
       ~settings=
         ExpToSegment.Settings.of_core(~inline=true, CoreSettings.off),
       _,
     )
  |> Printer.of_segment(~holes="?", _);
let show_core_typ = typ =>
  Typ(typ)
  |> ExpToSegment.Syntax.any_to_segment(
       ~settings=ExpToSegment.Settings.editable(~inline=true),
     )
  |> Printer.of_segment(~holes="?", _);

let arb_typ = (~minimal_idents: bool, size: int) => {
  let arb_typ =
    map(
      ~rev=
        (core_exp: SyntaxTerm.Typ.t) => {
          core_exp
          |> Grammar.Syntax.map_typ_t(_ => false)
          |> Conversion.Typ.of_core
        },
      (menhir_typ: AST.typ) =>
        Conversion.Typ.of_menhir_ast(menhir_typ)
        |> Grammar.Syntax.map_typ_t(_ => IdTagged.IdTag.fresh()),
      AST.arb_typ(~minimal_idents, size),
    );
  set_print(show_core_typ, arb_typ);
};

/* An elaborated type, as written */
let show_internal_typ = (typ: Typ.t) =>
  Typ(typ)
  |> ExpToSegment.any_to_segment(
       ~settings=ExpToSegment.Settings.editable(~inline=true),
     )
  |> Printer.of_segment(~holes="?", _);

/* An arbitrary written type's elaboration: what statics computes types
   from. Shrinks through the written type it reads back as. */
let arb_elab_typ = (~minimal_idents: bool, size: int) =>
  map(
    ~rev=(t: Typ.t) => Readback.typ(t) |> Option.value_exn,
    Statics.elaborate_typ(Ctx.empty),
    arb_typ(~minimal_idents, size),
  )
  |> set_print(show_internal_typ);
