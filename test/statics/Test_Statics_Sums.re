open Test_Statics_Prelude;
open FTemp;
open Typ;
open Util;

/* Issue 1547: checks that the program reports exactly one
   CtrPatMissingArg("B") and exactly `extra` other marks, across all sorts. */
let ctr_pat_missing_arg = (~extra=0, name, code) =>
  Alcotest.test_case(
    name,
    `Quick,
    () => {
      let marks =
        errors(statics(parse_exp(code))) |> List.concat_map(~f=snd);
      let (missing, others) =
        List.partition_tf(
          marks,
          ~f=equal_mark(Language.Mark.CtrPatMissingArg("B")),
        );
      Alcotest.(
        check(int, "CtrPatMissingArg(B) reports", 1, List.length(missing))
      );
      Alcotest.(check(int, "other marks", extra, List.length(others)));
    },
  );

let lowercase_constructor_error = (name, source) =>
  Alcotest.test_case(
    name,
    `Quick,
    () => {
      let exp = parse_exp(source);
      switch (exp.term) {
      | TyAlias(
          _,
          { term: Sum([Variant("notvalid", { ids, _ }, _)]), _ },
          _,
        ) =>
        let constructor_id = List.hd_exn(ids);
        let has_definition_error =
          List.exists(errors(statics(exp)), ~f=((id, marks)) =>
            Id.equal(constructor_id, id)
            && List.exists(
                 ~f=
                   fun
                   | Language.Mark.TypWantConstructorFoundType(_) => true
                   | _ => false,
                 marks,
               )
          );
        Alcotest.check(
          Alcotest.bool,
          "expected a constructor diagnostic on the lowercase name",
          true,
          has_definition_error,
        );
      | _ => Alcotest.fail("expected a sum with one lowercase constructor")
      };
    },
  );

let tests = (
  "Statics.Sums",
  [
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
    |},
    ),
    inconsistent_typecheck(
      "not a sum",
      // #err: invalid type name#
      {|
    type NotASum = NotInSum(Bool) in ?
    |},
    ),
    inconsistent_typecheck(
      "shadows base type",
      // #err: shadows base type#
      {|
    type Bool = ? in ?
    |},
    ),
    inconsistent_typecheck(
      "unbound type var",
      // #err: unbound type var#
      {|
    type BadCons =
      + Um(Unbound)
    in ?
    |},
    ),
    fully_consistent_typecheck(
      "base type name as constructor",
      {|
    type Ctrs =
      + Bool
    in ?
    |},
      Some(unknown(Internal)),
    ),
    fully_consistent_typecheck(
      "base type name as constructor in ap",
      {|
    type Ctrs =
      + Int(Int)
    in ?
    |},
      Some(unknown(Internal)),
    ),
    inconsistent_typecheck(
      "parenthesis instead of constructor",
      // #err: expected cons found type#
      {|
    type BadCons =
      + (?)(Int)
    in ?
    |},
    ),
    inconsistent_typecheck(
      "ap instead of constructor",
      // #err: expected cons found app#
      {|
    type BadCons =
      + A(Bool)(Int)
    in ?
    |},
    ),
    inconsistent_typecheck(
      "unbound type var in compound alias",
      // #err: unbound type var#
      {|
    type CompoundAlias = (Int, Anonymous + Sum) in
    let _ = (1, Sum) in ?
    |},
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
    |},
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
    |},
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
    |},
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
    |},
    ),
    inconsistent_typecheck(
      "undefined constructor",
      // #err: cons undefined#
      {|
    let _ = Undefined(1) in ?
    |},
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
    |},
    ),
    inconsistent_typecheck(
      "constructor missing argument",
      // #err: type incons#
      {|
    let _ : +Yo(Bool) = Yo in ?
    |},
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
    /* Issue 1547: a constructor that takes an argument cannot be used
       as a pattern without one, whatever the scrutinee's type. */
    ctr_pat_missing_arg(
      ~extra=1, // the pattern's type T is not the scrutinee's Int -> T
      "constructor pattern missing argument: arrow scrutinee",
      {|
    type T = +A + B(Int) in
    let x : Int -> T = ? in
    case x | B => 1 | A => 2 end
    |},
    ),
    ctr_pat_missing_arg(
      "constructor pattern missing argument: unknown scrutinee",
      {|
    type T = +A + B(Int) in
    case ? | B => 1 | A => 2 end
    |},
    ),
    ctr_pat_missing_arg(
      "constructor pattern missing argument: sum scrutinee",
      {|
    type T = +A + B(Int) in
    case (A : T) | B => 1 | A => 2 end
    |},
    ),
    /* An ascription is not an application head, so `(B : Int -> T)` as a
       bare pattern is still missing its argument. */
    ctr_pat_missing_arg(
      ~extra=1, // the head's Int -> T is not the scrutinee's T
      "constructor pattern missing argument: ascribed head",
      {|
    type T = +A + B(Int) in
    case (A : T) | (B : Int -> T) => 1 | A => 2 end
    |},
    ),
    /* A parameterized type's constructor has a `poly` schema, instantiated
       before the missing-argument check. */
    ctr_pat_missing_arg(
      "constructor pattern missing argument: parameterized sum scrutinee",
      {|
    type T(a) = +A + B(a) in
    let x : T(Int) = A in
    case x | B => 1 | _ => 2 end
    |},
    ),
    ctr_pat_missing_arg(
      "constructor pattern missing argument: parameterized, unknown scrutinee",
      {|
    type T(a) = +A + B(a) in
    case ? | B => 1 | _ => 2 end
    |},
    ),
    fully_consistent_typecheck(
      "applied and nullary constructor patterns on sum and arrow scrutinees",
      {|
    type T = +A + B(Int) in
    let f : Int -> T = ? in
    case f | g => 0 end +
    case (A : T) | A => 1 | (B)(n) => n end +
    case (A : T) | ^^fold(B)(n) => n | _ => 0 end
    |},
      Some(int()),
    ),
    inconsistent_typecheck(
      "pattern constructor tests: errors",
      // #err: incons with arrow#
      {|
    let 2(1) = 3 in ?
    |},
    ),
    inconsistent_typecheck(
      "pattern constructor tests: undefined",
      // #err: cons undefined#
      {|
    let NotDefined(1) = 3 in ?
    |},
    ),
    inconsistent_typecheck(
      "pattern constructor tests: type incons",
      // #err: type incons#
      {|
    type YoDawg =  Yo(Int) + Bo(Int)+ Dawg(Bool) in
    let Yo = Dawg in ?
    |},
    ),
    inconsistent_typecheck(
      "pattern constructor tests: type incons",
      // #err: type incons#
      {|
    type YoDawg =  Yo(Int) + Bo(Int)+ Dawg(Bool) in
    let Yo(true) = Dawg(true) in ?
    |},
    ),
    inconsistent_typecheck(
      "pattern constructor tests: type incons",
      // #err: type incons#
      {|
    type YoDawg =  Yo(Int) + Bo(Int)+ Dawg(Bool) in
    let Yo: YoDawg = Yo(1) in ?
    |},
    ),
    inconsistent_typecheck(
      "pattern constructor tests: type incons",
      // #err: type incons#
      {|
    type YoDawg =  Yo(Int) + Bo(Int)+ Dawg(Bool) in
    let Yo(1): +Yo = Yo in ?
    |},
    ),
    inconsistent_typecheck(
      "pattern constructor tests: type incons",
      // #err: type incons#
      {|
    type YoDawg =  Yo(Int) + Bo(Int)+ Dawg(Bool) in
    let Yo(1): +Yo(Bool) = Yo(true) in ?
    |},
    ),
    inconsistent_typecheck(
      "constructor with unneeded argument",
      // #err: type incons#
      {|
    let _ : +Yo = Yo("lol") in ?
    |},
    ),
    inconsistent_typecheck(
      "duplicate variables in patterns",
      // #err: type incons#
      {|
    case (1,2,3) | (x, y, x) => 0 end
    |},
    ),
    inconsistent_typecheck(
      "duplicate variables in patterns with nested tuples",
      // #err: type incons#
      {|
    case (1,(2,3),4) | (x, (x,y), z) => 0 end
    |},
    ),
    inconsistent_typecheck(
      "duplicate variables in patterns with labels",
      // #err: type incons#
      {|
    case (1,(2,3),4) | (x=1, (x,y), z) => 0 end
    |},
    ),
    inconsistent_typecheck(
      "duplicate variables in patterns with let expressions",
      // #err: type incons#
      {|
    let (x,x) = 1,2 in ?
    |},
    ),
    inconsistent_typecheck(
      "duplicate variables in patterns in functions",
      // #err: type incons#
      {|
    fun x,x -> = 1 in ?
    |},
    ),
    inconsistent_typecheck(
      "duplicate variables in patterns in labeled tuples",
      // #err: type incons#
      {|
    let (x=a, x=(b, c)) = ? in
    |},
    ),
    inconsistent_typecheck(
      "duplicate variables in patterns in labeled tuples #2",
      // #err: type incons#
      {|
    let (x, x=(x, y)) = ? in
    |},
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
    /* Issue #1612: a free constructor is an error, so like any other error
       it synthesizes the unknown type. It used to synthesize a sum
       containing itself, which then defined it for whatever was checked
       against that type, here the other occurrence. */
    reports_errors(
      2,
      "free constructor bound to itself",
      {|let Undefined = Undefined in 1|},
    ),
    reports_errors(
      2,
      "free constructor matched against itself",
      {|case Undefined | Undefined => 1 end|},
    ),
    reports_errors(
      1,
      "free constructor in a branch does not clash with the other branch",
      {|if true then false else Undefined|},
    ),
    /* A constructor that only the type inside a singleton label declares is
       free when synthesized, and is still lifted under the label. A law in
       Test_LabelSoundness says so of applications, branches and patterns. */
    fully_consistent_typecheck(
      "constructor lifted into a singleton labeled tuple",
      {|let x : (a=(+A+B)) = A in 1|},
      Some(int()),
    ),
    /* A module's name is written as a constructor is, and a module is an entry
       like any other value */
    fully_consistent_typecheck(
      "module that is the entry of a singleton labeled tuple is lifted",
      {|module M = { let a = 1 } in let y : (m={ let a : Int }) = M in y.m.a|},
      Some(int()),
    ),
    /* Lifting nested constructor applications or patterns under singleton
       labels does not run the synthesis pre-pass, so work is linear in depth
       rather than exponential and errors inside arguments are not duplicated
       from a discarded pre-pass. */
    Alcotest.test_case(
      "nested constructor applications under singleton labels are linear",
      `Quick,
      () => {
        let work = depth => {
          let body =
            List.fold(List.range(0, depth), ~init="Z", ~f=(s, _) =>
              "A(" ++ s ++ ")"
            );
          let exp =
            parse_exp(
              "type t = +A((a=t)) + Z in let x : (a=t) = " ++ body ++ " in 1",
            );
          let before = Language.IdTagged.built^;
          let _ = statics(exp);
          Float.of_int(Language.IdTagged.built^ - before);
        };
        Alcotest.check(
          Alcotest.bool,
          "work at depth 12 is under 3 times that at 6",
          true,
          Float.(work(12) < 3. * work(6)),
        );
      },
    ),
    Alcotest.test_case(
      "nested constructor patterns under singleton labels are linear",
      `Quick,
      () => {
        let work = depth => {
          let pat =
            List.fold(List.range(0, depth), ~init="Z", ~f=(s, _) =>
              "A(" ++ s ++ ")"
            );
          let exp =
            parse_exp(
              "type t = +A((a=t)) + Z in let f : (a=t) -> Int = fun "
              ++ pat
              ++ " -> 1 in 1",
            );
          let before = Language.IdTagged.built^;
          let _ = statics(exp);
          Float.of_int(Language.IdTagged.built^ - before);
        };
        Alcotest.check(
          Alcotest.bool,
          "work at depth 12 is under 3 times that at 6",
          true,
          Float.(work(12) < 3. * work(6)),
        );
      },
    ),
    Alcotest.test_case(
      "lifted constructor application does not leak errors from a discarded synthesis pass",
      `Quick,
      () => {
        let lifted =
          errors(
            statics(
              parse_exp(
                {|let x : (a=(+A(Int))) = A(let y : (b=Int) = "hi" in 1) in 1|},
              ),
            ),
          );
        let plain =
          errors(
            statics(
              parse_exp(
                {|let x : +A(Int) = A(let y : (b=Int) = "hi" in 1) in 1|},
              ),
            ),
          );
        Alcotest.check(
          Alcotest.int,
          "same error count with and without outer singleton label",
          List.length(plain),
          List.length(lifted),
        );
      },
    ),
    lowercase_constructor_error(
      "lowercase constructor reports an error at its definition",
      "type BadCons = + notvalid in ?",
    ),
    lowercase_constructor_error(
      "lowercase constructor with a payload reports an error on its name",
      "type BadCons = + notvalid(Int) in ?",
    ),
    Alcotest.test_case(
      "lowercase constructor is excluded from scope and match coverage",
      `Quick,
      () => {
        open Language;
        let exp =
          parse_exp(
            "type BadCons = + Valid + notvalid in fun (x: BadCons) -> case x | Valid => 1 end",
          );
        let map = statics(exp);
        switch (exp.term) {
        | TyAlias(_, _, body) =>
          let info =
            Option.value_exn(Statics.Map.lookup(Exp.rep_id(body), map));
          let ctx = Info.ctx_of(info);
          Alcotest.(
            check(
              bool,
              "valid constructor in scope",
              true,
              Option.is_some(Ctx.lookup_ctr(ctx, "Valid")),
            )
          );
          Alcotest.(
            check(
              bool,
              "lowercase constructor in scope",
              false,
              Option.is_some(Ctx.lookup_ctr(ctx, "notvalid")),
            )
          );
        | _ => Alcotest.fail("expected a type alias")
        };
        let is_inexhaustive = (mark: Mark.t) =>
          switch (mark) {
          | InexhaustiveMatch(_) => true
          | _ => false
          };
        let has_inexhaustive_match =
          List.exists(errors(map), ~f=((_, marks)) =>
            List.exists(marks, ~f=is_inexhaustive)
          );
        Alcotest.(
          check(
            bool,
            "match covering Valid is inexhaustive",
            false,
            has_inexhaustive_match,
          )
        );
      },
    ),
    Alcotest.test_case(
      "lowercase constructor is excluded from a parameterized sum",
      `Quick,
      () => {
        open Language;
        let exp =
          parse_exp(
            "type BadCons(a) = + Valid(a) + notvalid(a) in fun (x: BadCons(Int)) -> case x | Valid(y) => y end",
          );
        let map = statics(exp);
        let marks = errors(map) |> List.concat_map(~f=snd);
        let is_lowercase_diagnostic = (mark: Mark.t) =>
          switch (mark) {
          | TypWantConstructorFoundType({ term: Var(name), _ }) =>
            String.equal(TyVar.written(name), "notvalid")
          | _ => false
          };
        Alcotest.check(
          Alcotest.bool,
          "lowercase constructor diagnostic is present",
          true,
          List.exists(marks, ~f=is_lowercase_diagnostic),
        );
        Alcotest.check(
          Alcotest.bool,
          "no other diagnostic, including a spurious coverage error",
          true,
          List.for_all(marks, ~f=is_lowercase_diagnostic),
        );
        switch (exp.term) {
        | TyAlias(_, _, body) =>
          let info =
            Option.value_exn(Statics.Map.lookup(Exp.rep_id(body), map));
          let ctx = Info.ctx_of(info);
          Alcotest.check(
            Alcotest.bool,
            "valid parameterized constructor in scope",
            true,
            Option.is_some(Ctx.lookup_ctr(ctx, "Valid")),
          );
          Alcotest.check(
            Alcotest.bool,
            "invalid parameterized constructor in scope",
            false,
            Option.is_some(Ctx.lookup_ctr(ctx, "notvalid")),
          );
        | _ => Alcotest.fail("expected a parameterized type alias")
        };
      },
    ),
    fully_consistent_typecheck(
      "variable pattern over the builtin meta type is reachable",
      {|let f = fun (m: $Meta) -> case m | y => 0 end in 0|},
      Some(int()),
    ),
    Alcotest.test_case(
      "builtin meta constructors are in scope",
      `Quick,
      () => {
        open Language;
        let ctx = Builtins.ctx_init(Some(Int));
        List.iter(["$e", "$v"], ~f=name =>
          Alcotest.check(
            Alcotest.bool,
            name ++ " is in scope",
            true,
            Option.is_some(Ctx.lookup_ctr(ctx, name)),
          )
        );
      },
    ),
    // ======================== KNOWN BUGS ==============================
    skip_known_bug(
      // inconsistent_typecheck(
      "bad type name",
      // #err: invalid type name#
      {|
    type badTypeName = ? in ?
    |},
    ),
  ],
);
