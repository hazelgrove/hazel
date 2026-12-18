open Test_Statics_Prelude;
open FTemp;
open Typ;
open Util;

let tests = (
  "Statics.Sums",
  [
    Alcotest.test_case(
      "bare constructors in nested patterns; nullary not marked",
      `Quick,
      () => {
        let missing = code =>
          code
          |> parse_exp
          |> statics
          |> errors
          |> List.concat_map(~f=snd)
          |> List.dedup_and_sort(~compare=Poly.compare)
          |> List.filter(
               ~f=
                 fun
                 | Language.Mark.ConstructorMissingArg(_) => true
                 | _ => false,
             );
        let x = [Language.Mark.ConstructorMissingArg("X")];
        let marks =
          Alcotest.(
            list(testable(Fmt.of_to_string(Language.Mark.show), equal_mark))
          );
        let check = (name, code, expected) =>
          Alcotest.check(marks, name, expected, missing(code));
        check(
          "paren",
          "type T = +X(Int)+Y in case (Y : T) | (X) => 1 | Y => 2 end",
          x,
        );
        check(
          "tuple",
          "type T = +X(Int)+Y in case ((Y, 1) : (T, Int)) | (X, _) => 1 | _ => 2 end",
          x,
        );
        check("fun", "type T = +X(Int)+Y in fun X -> 1", x);
        check("nullary fun", "type T = +X(Int)+Y in fun Y -> 1", []);
        check("nullary let", "type T = +X(Int)+Y in let Y = Y in ?", []);
      },
    ),
    Alcotest.test_case(
      "constructor missing its argument in a let pattern",
      `Quick,
      () => {
        let marks =
          {|
type T = +X(Int) in
let X = fun x -> X(x) in
?
|}
          |> parse_exp
          |> statics
          |> errors
          |> List.concat_map(~f=snd);
        Alcotest.(check(bool))(
          "X is marked as missing its argument",
          true,
          List.mem(
            marks,
            Language.Mark.ConstructorMissingArg("X"),
            ~equal=Poly.equal,
          ),
        );
      },
    ),
    Alcotest.test_case(
      "constructor missing its argument in a case pattern",
      `Quick,
      () => {
        let marks =
          {|
type T = +X(Int)+Y in
case (Y : T)
| X => 1
| Y => 2
end
|}
          |> parse_exp
          |> statics
          |> errors
          |> List.concat_map(~f=snd);
        Alcotest.(check(bool))(
          "X is marked as missing its argument",
          true,
          List.mem(
            marks,
            Language.Mark.ConstructorMissingArg("X"),
            ~equal=Poly.equal,
          ),
        );
      },
    ),
    fully_consistent_typecheck(
      "constructor applied to its argument in a pattern",
      {|
type T = +X(Int)+Y in
case (Y : T)
| (X)(n) => n
| Y => 2
end
|},
      Some(int()),
    ),
    fully_consistent_typecheck(
      "nested_sum_constructors",
      {|
case (? : (rec t -> +Z+S(t)))
  | S(S(x)) => 1
  | _ => 2
end
        |},
      Some(int()),
    ),
    fully_consistent_typecheck(
      "type hole",
      {|
    type ? = ? in ?
    |},
      Some(unknown(Internal)),
    ),
    fully_consistent_typecheck(
      "single null sum type",
      {|
    type SingleNull = +One in ?
    |},
      Some(unknown(Internal)),
    ),
    fully_consistent_typecheck(
      "single sum type",
      {|
    type Single = +F(Int) in ?
    |},
      Some(unknown(Internal)),
    ),
    fully_consistent_typecheck(
      "partial sum type",
      {|
    type Partial = Ok(?) + ? in ?
    |},
      Some(unknown(Internal)),
    ),
    fully_consistent_typecheck(
      "double alias",
      {|
    type GoodSum = A + B + C(Int) in
    type DoubleAlias = GoodSum in ?
    |},
      Some(unknown(Internal)),
    ),
    fully_consistent_typecheck(
      "vertical leading",
      {|
    type GoodSum = A + B + C(Int) in
    type VerticalLeading =
      + A
      + B(GoodSum)
      + C(Bool->Bool)
    in ?
    |},
      Some(unknown(Internal)),
    ),
    inconsistent_typecheck(
      "tuple as type name",
      // #err: invalid type name#
      {|
    type (?, ?) = ? in ?
    |} |> parse_exp,
    ),
    inconsistent_typecheck(
      "not a sum",
      // #err: invalid type name#
      {|
    type NotASum = NotInSum(Bool) in ?
    |} |> parse_exp,
    ),
    inconsistent_typecheck(
      "shadows base type",
      // #err: shadows base type#
      {|
    type Bool = ? in ?
    |} |> parse_exp,
    ),
    inconsistent_typecheck(
      "unbound type var",
      // #err: unbound type var#
      {|
    type BadCons =
      + Um(Unbound)
    in ?
    |} |> parse_exp,
    ),
    inconsistent_typecheck(
      "base type instead of constructor",
      // #err: expected cons found type#
      {|
    type BadCons =
      + Bool
    in ?
    |} |> parse_exp,
    ),
    inconsistent_typecheck(
      "base type instead of constructor in ap",
      // #err: expected cons found type#
      {|
    type BadCons =
      + Int(Int)
    in ?
    |} |> parse_exp,
    ),
    inconsistent_typecheck(
      "parenthesis instead of constructor",
      // #err: expected cons found type#
      {|
    type BadCons =
      + (?)(Int)
    in ?
    |} |> parse_exp,
    ),
    inconsistent_typecheck(
      "ap instead of constructor",
      // #err: expected cons found app#
      {|
    type BadCons =
      + A(Bool)(Int)
    in ?
    |} |> parse_exp,
    ),
    inconsistent_typecheck(
      "unbound type var in compound alias",
      // #err: unbound type var#
      {|
    type CompoundAlias = (Int, Anonymous + Sum) in
    let _ = (1, Sum) in ?
    |}
      |> parse_exp,
    ),
    fully_consistent_typecheck(
      "analytic sum types",
      {|
    type CompoundAlias = (Int, Anonymous + Sum) in
    let _: CompoundAlias = (1, Sum) in ?
    |},
      Some(unknown(Internal)),
    ),
    inconsistent_typecheck(
      "unbound type var in function",
      // #err: not defined#
      {|
    type Yorp = Int -> (Inside + Ouside) in
    let _ = fun _ -> Inside in ?
    |}
      |> parse_exp,
    ),
    fully_consistent_typecheck(
      "analytic sum types in function",
      {|
    type Yorp = Int -> (Inside + Ouside) in
    let _: Yorp = fun _ -> Inside in ?
    |},
      Some(unknown(Internal)),
    ),
    inconsistent_typecheck(
      "unbound type var in sum",
      // #err: not defined#
      {|
    type Gargs = [BigGuy + Small] in
    let _ = BigGuy in ?
    |}
      |> parse_exp,
    ),
    fully_consistent_typecheck(
      "analytic sum types in sum",
      {|
    type Gargs = [BigGuy + Small] in
    let _: Gargs = [BigGuy] in ?
    |},
      Some(unknown(Internal)),
    ),
    fully_consistent_typecheck(
      "analytic sum types in sum with cons",
      {|
    type Gargs = [BigGuy + Small] in
    let _: Gargs = BigGuy :: [BigGuy] in ?
    |},
      Some(unknown(Internal)),
    ),
    inconsistent_typecheck(
      "unbound type var in sum with cons",
      // #err: not bound#
      {|
    let a:Bad = 0 in a == 0
    |} |> parse_exp,
    ),
    fully_consistent_typecheck(
      "analytic shadowing",
      {|
    type Tork1 = +Blob in
    type Tork2 = +Blob in
    let x:Tork1 = Blob in ?
    |},
      Some(unknown(Internal)),
    ),
    fully_consistent_typecheck(
      "exp tests: happy",
      {|
    type GoodSum = A + B + C(Int) in
    type DoubleAlias = GoodSum in
    type YoDawg =  Yo(Int) + Bo(Int)+ Dawg(Bool) in
    let _ = Yo(1) in
    let _ : YoDawg = Yo(2) in
    let _ : +Yo(Bool) = Yo(true) in
    let _ : (Yo + Dawg, Int) = (Dawg,5) in
    let _ : DoubleAlias = C(4) in ?
    |},
      Some(unknown(Internal)),
    ),
    inconsistent_typecheck(
      "inconsistent type with arrow",
      // #err: incons with arrow#
      {|
    let _ = 2(1) in ?
    |} |> parse_exp,
    ),
    inconsistent_typecheck(
      "undefined constructor",
      // #err: cons undefined#
      {|
    let _ = Undefined(1) in ?
    |} |> parse_exp,
    ),
    inconsistent_typecheck(
      "type incons with string",
      // #err: type incons#
      {|
    type GoodSum = A + B + C(Int) in
    type VerticalLeading =
      + A
      + B(GoodSum)
      + C(Bool->Bool)
    in
    let _ = B("lol") in ?
    |}
      |> parse_exp,
    ),
    inconsistent_typecheck(
      "constructor missing argument",
      // #err: type incons#
      {|
    let _ : +Yo(Bool) = Yo in ?
    |} |> parse_exp,
    ),
    fully_consistent_typecheck(
      "pattern constructor tests: happy",
      {|
    type YoDawg =  Yo(Int) + Bo(Int)+ Dawg(Bool) in
    case Dawg(true) | Yo(1) => ? | _ => ? end;
    case Yo(1) | Yo(1) : YoDawg => ? | _ => ? end;
    case Yo(1):(+Yo(Int)) | Yo(1) => ? | _ => ? end;
    case Yo :(+Yo) | Yo : +Yo => ? end;
    |},
      Some(unknown(Internal)),
    ),
    fully_consistent_typecheck(
      "folded pattern constructor",
      {|
    type YoDawg = Yo(Int) + Dawg(Bool) in
    case Yo(1) | ^^fold(Yo)(x) => x | _ => 0 end
    |},
      Some(int()),
    ),
    inconsistent_typecheck(
      "pattern constructor tests: errors",
      // #err: incons with arrow#
      {|
    let 2(1) = 3 in ?
    |} |> parse_exp,
    ),
    inconsistent_typecheck(
      "pattern constructor tests: undefined",
      // #err: cons undefined#
      {|
    let NotDefined(1) = 3 in ?
    |} |> parse_exp,
    ),
    inconsistent_typecheck(
      "pattern constructor tests: type incons",
      // #err: type incons#
      {|
    type YoDawg =  Yo(Int) + Bo(Int)+ Dawg(Bool) in
    let Yo = Dawg in ?
    |}
      |> parse_exp,
    ),
    inconsistent_typecheck(
      "pattern constructor tests: type incons",
      // #err: type incons#
      {|
    type YoDawg =  Yo(Int) + Bo(Int)+ Dawg(Bool) in
    let Yo(true) = Dawg(true) in ?
    |}
      |> parse_exp,
    ),
    inconsistent_typecheck(
      "pattern constructor tests: type incons",
      // #err: type incons#
      {|
    type YoDawg =  Yo(Int) + Bo(Int)+ Dawg(Bool) in
    let Yo: YoDawg = Yo(1) in ?
    |}
      |> parse_exp,
    ),
    inconsistent_typecheck(
      "pattern constructor tests: type incons",
      // #err: type incons#
      {|
    type YoDawg =  Yo(Int) + Bo(Int)+ Dawg(Bool) in
    let Yo(1): +Yo = Yo in ?
    |}
      |> parse_exp,
    ),
    inconsistent_typecheck(
      "pattern constructor tests: type incons",
      // #err: type incons#
      {|
    type YoDawg =  Yo(Int) + Bo(Int)+ Dawg(Bool) in
    let Yo(1): +Yo(Bool) = Yo(true) in ?
    |}
      |> parse_exp,
    ),
    inconsistent_typecheck(
      "constructor with unneeded argument",
      // #err: type incons#
      {|
    let _ : +Yo = Yo("lol") in ?
    |} |> parse_exp,
    ),
    inconsistent_typecheck(
      "duplicate variables in patterns",
      // #err: type incons#
      {|
    case (1,2,3) | (x, y, x) => 0 end
    |} |> parse_exp,
    ),
    inconsistent_typecheck(
      "duplicate variables in patterns with nested tuples",
      // #err: type incons#
      {|
    case (1,(2,3),4) | (x, (x,y), z) => 0 end
    |} |> parse_exp,
    ),
    inconsistent_typecheck(
      "duplicate variables in patterns with labels",
      // #err: type incons#
      {|
    case (1,(2,3),4) | (x=1, (x,y), z) => 0 end
    |} |> parse_exp,
    ),
    inconsistent_typecheck(
      "duplicate variables in patterns with let expressions",
      // #err: type incons#
      {|
    let (x,x) = 1,2 in ?
    |} |> parse_exp,
    ),
    inconsistent_typecheck(
      "duplicate variables in patterns in functions",
      // #err: type incons#
      {|
    fun x,x -> = 1 in ?
    |} |> parse_exp,
    ),
    inconsistent_typecheck(
      "duplicate variables in patterns in labeled tuples",
      // #err: type incons#
      {|
    let (x=a, x=(b, c)) = ? in
    |} |> parse_exp,
    ),
    inconsistent_typecheck(
      "duplicate variables in patterns in labeled tuples #2",
      // #err: type incons#
      {|
    let (x, x=(x, y)) = ? in
    |} |> parse_exp,
    ),
    fully_consistent_typecheck(
      "duplicate variable tests: happy",
      {|
      let (x=(x, y)) = ? in
      let (x, x=?) = ? in
      let (x, x=(z, y=(x=a))) = ? in
    |},
      Some(unknown(Internal)),
    ),
    Alcotest.test_case(
      "Sum type duplicate constructor",
      `Quick,
      () => {
        let id1 = Id.mk();
        let id2 = Id.mk();
        open Language;
        let exp =
          IdTagged.FreshGrammar.(
            Exp.(
              ty_alias(
                TPat.var("A2"),
                Typ.(
                  sum([
                    Variant(
                      "A",
                      ConstructorMap.mk_variant_ann(~ids=[id1], ()),
                      None,
                    ),
                    Variant(
                      "A",
                      ConstructorMap.mk_variant_ann(~ids=[id2], ()),
                      None,
                    ),
                  ])
                ),
                Exp.empty_hole(),
              )
            )
          );

        let error =
          errors(statics(exp))
          |> (l => List.Assoc.find_exn(l, id2, ~equal=Poly.equal))
          |> (ms => Marks(ms));
        Alcotest.(
          check(
            testable_issue,
            "duplicate constructor present",
            Marks([Mark.TypDuplicateConstructor("A")]),
            error,
          )
        );
      },
    ),
    /* Elaboration keeps Parens and Projector nodes, so a constructor
       head wrapped in either must still be recognized as a constructor. */
    fully_consistent_typecheck(
      "parenthesized constructor head in analytic position",
      {|let x : +Yo(Int) = (Yo)(1) in 0|},
      Some(int()),
    ),
    fully_consistent_typecheck(
      "folded constructor head in analytic position",
      {|let x : +Yo(Int) = ^^fold(Yo)(1) in 0|},
      Some(int()),
    ),
    fully_consistent_typecheck(
      "parenthesized constructor head in deferred application",
      {|let f : Int -> +Yo(Int, Int) = (Yo)(_, 2) in 0|},
      Some(int()),
    ),
    fully_consistent_typecheck(
      "constructor analyzed against an arrow alias",
      {|type F = Int -> +Yo(Int) in let f : F = Yo in 0|},
      Some(int()),
    ),
    fully_consistent_typecheck(
      "signature nested in a sum type annotation",
      {|let s : +A({let x : Int}) = A({let x = 42}) in 0|},
      Some(int()),
    ),
    // ======================== KNOWN BUGS ==============================
    skip_known_bug(
      // inconsistent_typecheck(
      "bad type name",
      // #err: invalid type name#
      {|
    type badTypeName = ? in ?
    |},
      // |> parse_exp,
    ),
    // Issue #1609
    skip_known_bug(
      // inconsistent_typecheck(
      "invalid constructor",
      // #err: invalid#
      {|
    type BadCons =
      + notvalid
    in ?
    |},
      // |> parse_exp,
    ),
  ],
);
