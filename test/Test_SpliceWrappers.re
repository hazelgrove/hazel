/* Splice terms are transparent wrappers, like Parens and Projector. These
 * tests check that helpers which look through Projector also look through
 * Splice. */
open Alcotest;
open Language;
open Haz3lcore;

module F = IdTagged.FreshGrammar;

let exp_splice = (e: Exp.t): Exp.t => (Splice(e): Exp.term) |> Exp.temp;
let pat_splice = (p: Pat.t): Pat.t => (Splice(p): Pat.term) |> Pat.fresh;
let typ_splice = (t: Typ.t): Typ.t => (Splice(t): Typ.term) |> Typ.temp;

/* Parse [code], wrap the tile spelled [tok] in a splice (empty if
 * [~empty]), and run MakeTerm. Returns the splice's id and the term. */
let parse_with_splice = (~empty, ~tok, code: string): (Id.t, Exp.t) => {
  let seg =
    switch (Parser.to_segment(code, ~root=Sort.Exp)) {
    | Some(seg) => seg
    | None => fail("Failed to parse: " ++ code)
    };
  let id = Id.mk();
  let rec go_seg = (seg: Segment.t): Segment.t => List.map(go_piece, seg)
  and go_piece = (p: Piece.t): Piece.t =>
    switch (p) {
    | Tile({label: [t], _}) when t == tok =>
      Piece.mk_splice(~id, empty ? [] : [p])
    | Tile(t) =>
      Tile({
        ...t,
        children: List.map(go_seg, t.children),
      })
    | Splice(sp) => Piece.mk_splice(~id=sp.id, go_seg(sp.content))
    | Projector(_)
    | Grout(_)
    | Secondary(_) => p
    };
  (id, MakeTerm.go(go_seg(seg)).term);
};

let let_pat = (e: Exp.t): Pat.t =>
  switch (Exp.term_of(e)) {
  | Let(p, _, _) => p
  | _ => fail("expected a let")
  };

let let_def = (e: Exp.t): Exp.t =>
  switch (Exp.term_of(e)) {
  | Let(_, def, _) => def
  | _ => fail("expected a let")
  };

let asc_typ = (p: Pat.t): Typ.t =>
  switch (Pat.term_of(p)) {
  | Asc(_, t) => t
  | _ => fail("expected an ascribed pattern")
  };

let pat_splice_of = (id: Id.t, p: Pat.t): option(Pat.term) =>
  switch (Pat.term_of(p)) {
  | Splice(inner) when Pat.rep_id(p) == id => Some(Pat.term_of(inner))
  | _ => None
  };

let typ_splice_of = (id: Id.t, t: Typ.t): option(Typ.term) =>
  switch (Typ.term_of(t)) {
  | Splice(inner) when Typ.rep_id(t) == id => Some(Typ.term_of(inner))
  | _ => None
  };

let exp_splice_of = (id: Id.t, e: Exp.t): option(Exp.term) =>
  switch (Exp.term_of(e)) {
  | Splice(inner) when Exp.rep_id(e) == id => Some(Exp.term_of(inner))
  | _ => None
  };

let tests = (
  "SpliceWrappers",
  [
    test_case(
      "Exp.strip_projectors removes a splice",
      `Quick,
      () => {
        let stripped = Exp.strip_projectors(exp_splice(F.Exp.int(3)));
        check(
          bool,
          "no splice left",
          true,
          switch (Exp.term_of(stripped)) {
          | Atom(Int(_)) => true
          | _ => false
          },
        );
      },
    ),
    test_case("HazelJson.exp_to_yojson looks through a splice", `Quick, () =>
      switch (HazelJson.JsonADT.yojson_to_exp(`Int(3))) {
      | Ok(exp) =>
        check(
          result(testable(Yojson.Safe.pp, Yojson.Safe.equal), string),
          "spliced JSON value",
          Ok(`Int(3)),
          HazelJson.JsonADT.exp_to_yojson(exp_splice(exp)),
        )
      | Error(msg) => fail("yojson_to_exp failed: " ++ msg)
      }
    ),
    test_case("Typ.is_arrow_like looks through a splice", `Quick, () =>
      check(
        bool,
        "spliced arrow",
        true,
        Typ.is_arrow_like(
          typ_splice(F.Typ.arrow(F.Typ.int(), F.Typ.int())),
        ),
      )
    ),
    test_case("Typ.weak_head_normalize removes a splice", `Quick, () =>
      check(
        string,
        "normalized cls",
        Typ.show_cls(Typ.cls_of_term(F.Typ.int().term)),
        Typ.show_cls(
          Typ.cls_of_term(
            Typ.weak_head_normalize(
              Builtins.ctx_init(None),
              typ_splice(F.Typ.int()),
            ).
              term,
          ),
        ),
      )
    ),
    test_case(
      "Pat and Typ cls_of_term look through a splice, like Exp",
      `Quick,
      () => {
        check(
          string,
          "pat",
          Pat.show_cls(Pat.cls_of_term(F.Pat.var("x").term)),
          Pat.show_cls(Pat.cls_of_term(pat_splice(F.Pat.var("x")).term)),
        );
        check(
          string,
          "typ",
          Typ.show_cls(Typ.cls_of_term(F.Typ.int().term)),
          Typ.show_cls(Typ.cls_of_term(typ_splice(F.Typ.int()).term)),
        );
      },
    ),
    test_case(
      "ModuleHelpers.pat_for_bound_name looks through a splice",
      `Quick,
      () => {
        let found =
          ModuleHelpers.pat_for_bound_name(
            "x",
            F.Pat.tuple([pat_splice(F.Pat.var("x")), F.Pat.var("y")]),
          );
        check(
          bool,
          "finds the var under the splice",
          true,
          switch (found.term) {
          | Var("x") => true
          | _ => false
          },
        );
      },
    ),
    /* MakeTerm parses splice content at the sort of the slot the splice
     * fills, so an empty splice (a lone grout) is a hole of that sort. */
    test_case(
      "MakeTerm: empty splice in a Pat slot",
      `Quick,
      () => {
        let (id, e) =
          parse_with_splice(~empty=true, ~tok="x", "let x = 1 in 2");
        check(
          bool,
          "Splice(EmptyHole)",
          true,
          switch (pat_splice_of(id, let_pat(e))) {
          | Some(EmptyHole) => true
          | _ => false
          },
        );
      },
    ),
    test_case(
      "MakeTerm: empty splice in a Typ slot",
      `Quick,
      () => {
        let (id, e) =
          parse_with_splice(~empty=true, ~tok="Int", "let x : Int = 1 in 2");
        check(
          bool,
          "Splice(Unknown(Hole(EmptyHole)))",
          true,
          switch (typ_splice_of(id, asc_typ(let_pat(e)))) {
          | Some(Unknown(Hole(EmptyHole))) => true
          | _ => false
          },
        );
      },
    ),
    test_case(
      "MakeTerm: empty splice in an Exp slot",
      `Quick,
      () => {
        let (id, e) =
          parse_with_splice(~empty=true, ~tok="1", "let x = 1 in 2");
        check(
          bool,
          "Splice(EmptyHole)",
          true,
          switch (exp_splice_of(id, let_def(e))) {
          | Some(EmptyHole) => true
          | _ => false
          },
        );
      },
    ),
    test_case(
      "MakeTerm: non-empty Pat and Typ splices",
      `Quick,
      () => {
        let (id, e) =
          parse_with_splice(~empty=false, ~tok="x", "let x : Int = 1 in 2");
        check(
          bool,
          "Splice(Var(x))",
          true,
          switch (Pat.term_of(let_pat(e))) {
          | Asc(p, _) =>
            switch (pat_splice_of(id, p)) {
            | Some(Var("x")) => true
            | _ => false
            }
          | _ => false
          },
        );
        let (id, e) =
          parse_with_splice(~empty=false, ~tok="Int", "let x : Int = 1 in 2");
        check(
          bool,
          "Splice(Int)",
          true,
          switch (typ_splice_of(id, asc_typ(let_pat(e)))) {
          | Some(Atom(Int)) => true
          | _ => false
          },
        );
      },
    ),
  ],
);
