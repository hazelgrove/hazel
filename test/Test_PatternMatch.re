open Alcotest;
open Language;
open Poly;

/* ---- Property laws for PatternMatch ----
   1. match_binds_what_it_should: a match takes the first matching arm and binds
      every variable to the sub-value at its place, in `case`, `let`, and `fun`
      (covering Bool, Int, Float incl. -0.0, String, finite sums with plain,
      parenthesized and projected constructor heads, lists as both literals and
      cons, positional and labeled/reordered tuples, parens and ascriptions).
   2. mismatch_beats_indet: a definite mismatch in any component of a tuple,
      list literal, or cons pattern overrides an indeterminate component in
      either order, atomic matching respects signed zeros and constructor heads,
      and definite matches and mismatches survive every concrete filling of holes.
   3. list_lit_matches_like_cons: `[p1, ..., pn]` and `p1 :: ... :: pn :: []`
      return the same match result and bindings on every list literal and
      indeterminate cons scrutinee. */

module BindingLaw = {
  type ty =
    | TBool
    | TInt
    | TFloat
    | TString
    | TSum
    | TList(ty)
    | TPair(ty, ty)
    | TLabeledPair(ty, ty);

  type mval =
    | VBool(bool)
    | VInt(int)
    | VFloat(float)
    | VString(string)
    | VA
    | VB(bool)
    | VList(list(mval))
    | VPair(mval, mval)
    | VLabeledPair(mval, mval);

  type ctr_head =
    | PlainHead
    | ParenHead
    | FoldHead;

  type mpat =
    | PWild
    | PVar(string)
    | PBool(bool)
    | PInt(int)
    | PFloat(float)
    | PString(string)
    | PA
    | PB(ctr_head, mpat)
    | PListLit(list(mpat))
    | PCons(mpat, mpat)
    | PPair(mpat, mpat)
    | PLabeledPair(bool, mpat, mpat) /* true => reordered (b=p2, a=p1) */
    | PParens(mpat)
    | PAsc(mpat, ty);

  let sum_prefix = "type S = + A + B(Bool) in ";

  let rec uses_sum =
    fun
    | TSum => true
    | TBool
    | TInt
    | TFloat
    | TString => false
    | TList(t) => uses_sum(t)
    | TPair(a, b)
    | TLabeledPair(a, b) => uses_sum(a) || uses_sum(b);

  let rec val_to_exp = (mv: mval): Exp.t => {
    module F = IdTagged.FreshGrammar;
    switch (mv) {
    | VBool(b) => F.Exp.bool(b)
    | VInt(n) => F.Exp.int(n)
    | VFloat(x) => F.Exp.float(x)
    | VString(s) => F.Exp.string(s)
    | VA => F.Exp.constructor("A", None)
    | VB(b) =>
      F.Exp.ap(Forward, F.Exp.constructor("B", None), F.Exp.bool(b))
    | VList(vs) =>
      F.Exp.list_lit(
        ~ty=F.Typ.unknown(Internal),
        List.map(vs, ~f=val_to_exp),
      )
    | VPair(v1, v2) => F.Exp.tuple([val_to_exp(v1), val_to_exp(v2)])
    | VLabeledPair(v1, v2) =>
      F.Exp.tuple_entries([
        F.Exp.labeled("a", val_to_exp(v1)),
        F.Exp.labeled("b", val_to_exp(v2)),
      ])
    };
  };

  let exp_tuple_of = (es: list(Exp.t)): Exp.t => {
    module F = IdTagged.FreshGrammar;
    switch (es) {
    | [] => F.Exp.tuple([])
    | [e] => e
    | es => F.Exp.tuple(es)
    };
  };

  let rec ty_src =
    fun
    | TBool => "Bool"
    | TInt => "Int"
    | TFloat => "Float"
    | TString => "String"
    | TSum => "S"
    | TList(t) => "[" ++ ty_src(t) ++ "]"
    | TPair(a, b) => "(" ++ ty_src(a) ++ ", " ++ ty_src(b) ++ ")"
    | TLabeledPair(a, b) =>
      "(a=" ++ ty_src(a) ++ ", b=" ++ ty_src(b) ++ ")";

  let rec val_src =
    fun
    | VBool(b) => string_of_bool(b)
    | VInt(n) => string_of_int(n)
    | VFloat(x) => Atom.to_literal(Float(x))
    | VString(s) => Atom.to_literal(String(s))
    | VA => "A"
    | VB(b) => "B(" ++ string_of_bool(b) ++ ")"
    | VList(vs) =>
      "[" ++ String.concat(~sep=", ", List.map(vs, ~f=val_src)) ++ "]"
    | VPair(v1, v2) => "(" ++ val_src(v1) ++ ", " ++ val_src(v2) ++ ")"
    | VLabeledPair(v1, v2) =>
      "(a=" ++ val_src(v1) ++ ", b=" ++ val_src(v2) ++ ")";

  let rec pat_src =
    fun
    | PWild => "_"
    | PVar(x) => x
    | PBool(b) => string_of_bool(b)
    | PInt(n) => string_of_int(n)
    | PFloat(x) => Atom.to_literal(Float(x))
    | PString(s) => Atom.to_literal(String(s))
    | PA => "A"
    | PB(PlainHead, p) => "B(" ++ pat_src(p) ++ ")"
    | PB(ParenHead, p) => "(B)(" ++ pat_src(p) ++ ")"
    | PB(FoldHead, p) => "^^fold(B)(" ++ pat_src(p) ++ ")"
    | PListLit(ps) =>
      "[" ++ String.concat(~sep=", ", List.map(ps, ~f=pat_src)) ++ "]"
    | PCons(h, t) => "(" ++ pat_src(h) ++ " :: " ++ pat_src(t) ++ ")"
    | PPair(p1, p2) => "(" ++ pat_src(p1) ++ ", " ++ pat_src(p2) ++ ")"
    | PLabeledPair(false, p1, p2) =>
      "(a=" ++ pat_src(p1) ++ ", b=" ++ pat_src(p2) ++ ")"
    | PLabeledPair(true, p1, p2) =>
      "(b=" ++ pat_src(p2) ++ ", a=" ++ pat_src(p1) ++ ")"
    | PParens(p) => "(" ++ pat_src(p) ++ ")"
    | PAsc(p, t) => "(" ++ pat_src(p) ++ " : " ++ ty_src(t) ++ ")";

  /* Independent reference matcher: returns the exact variable bindings on match. */
  let rec ref_match = (p: mpat, v: mval): option(list((string, mval))) =>
    switch (p, v) {
    | (PWild, _) => Some([])
    | (PVar(x), v) => Some([(x, v)])
    | (PParens(p) | PAsc(p, _), v) => ref_match(p, v)
    | (PBool(a), VBool(b)) => Bool.equal(a, b) ? Some([]) : None
    | (PInt(a), VInt(b)) => Int.equal(a, b) ? Some([]) : None
    | (PFloat(a), VFloat(b)) => Util.FloatUtil.same(a, b) ? Some([]) : None
    | (PString(a), VString(b)) => String.equal(a, b) ? Some([]) : None
    | (PA, VA) => Some([])
    | (PB(_, p), VB(b)) => ref_match(p, VBool(b))
    | (PListLit(ps), VList(vs)) when List.length(ps) == List.length(vs) =>
      List.map2_exn(ps, vs, ~f=ref_match)
      |> Option.all
      |> Option.map(~f=List.concat)
    | (PCons(hp, tp), VList([hv, ...tv])) =>
      Option.both(ref_match(hp, hv), ref_match(tp, VList(tv)))
      |> Option.map(~f=((b1, b2)) => b1 @ b2)
    | (PPair(p1, p2), VPair(v1, v2))
    | (PPair(p1, p2) | PLabeledPair(_, p1, p2), VLabeledPair(v1, v2)) =>
      Option.both(ref_match(p1, v1), ref_match(p2, v2))
      |> Option.map(~f=((b1, b2)) => b1 @ b2)
    | _ => None
    };

  let gen_leaf_ty =
    QCheck.Gen.oneof_list([TBool, TInt, TFloat, TString, TSum]);

  let gen_ty =
    QCheck.Gen.(
      oneof_weighted([
        (3, gen_leaf_ty),
        (2, map(t => TList(t), gen_leaf_ty)),
        (2, map2((a, b) => TPair(a, b), gen_leaf_ty, gen_leaf_ty)),
        (2, map2((a, b) => TLabeledPair(a, b), gen_leaf_ty, gen_leaf_ty)),
      ])
    );

  let rec gen_val = (ty: ty): QCheck.Gen.t(mval) =>
    QCheck.Gen.(
      switch (ty) {
      | TBool => map(b => VBool(b), bool)
      | TInt => map(n => VInt(n), int_range(-1, 2))
      | TFloat => map(x => VFloat(x), oneof_list([(-1.5), (-0.), 0., 1.]))
      | TString => map(s => VString(s), oneof_list(["", "a", "b"]))
      | TSum =>
        oneof_weighted([(1, return(VA)), (2, map(b => VB(b), bool))])
      | TList(t) =>
        map(vs => VList(vs), list_size(int_range(0, 3), gen_val(t)))
      | TPair(a, b) =>
        map2((x, y) => VPair(x, y), gen_val(a), gen_val(b))
      | TLabeledPair(a, b) =>
        map2((x, y) => VLabeledPair(x, y), gen_val(a), gen_val(b))
      }
    );

  let gen_pat = (ty: ty, rs): mpat => {
    open QCheck.Gen;
    let next = ref(0);
    let fresh_var = () => {
      let i = next^;
      incr(next);
      PVar("v" ++ Int.to_string(i));
    };
    let rec go = (ty: ty): mpat => {
      let p =
        switch (int_bound(7, rs)) {
        | 0 => PWild
        | 1
        | 2 => fresh_var()
        | _ =>
          switch (ty) {
          | TBool => PBool(bool(rs))
          | TInt => PInt(int_range(-1, 2, rs))
          | TFloat => PFloat(oneof_list([(-1.5), (-0.), 0., 1.], rs))
          | TString => PString(oneof_list(["", "a", "b"], rs))
          | TSum =>
            switch (int_bound(3, rs)) {
            | 0 => PA
            | _ =>
              let head = oneof_list([PlainHead, ParenHead, FoldHead], rs);
              PB(head, go(TBool));
            }
          | TList(t) =>
            switch (int_bound(3, rs)) {
            | 0 => PListLit([])
            | 1 => PListLit(List.init(1 + int_bound(2, rs), ~f=_ => go(t)))
            | _ =>
              let tail =
                switch (int_bound(3, rs)) {
                | 0 => PListLit([])
                | 1 => fresh_var()
                | _ => PCons(go(t), fresh_var())
                };
              PCons(go(t), tail);
            }
          | TPair(a, b) => PPair(go(a), go(b))
          | TLabeledPair(a, b) =>
            switch (int_bound(3, rs)) {
            | 0 => PPair(go(a), go(b))
            | 1 => PLabeledPair(false, go(a), go(b))
            | _ => PLabeledPair(true, go(a), go(b))
            }
          }
        };
      switch (int_bound(8, rs)) {
      | 0 => PParens(p)
      | 1 => PAsc(p, ty)
      | _ => p
      };
    };
    go(ty);
  };

  let tuple_of = (parts: list(string)): string =>
    switch (parts) {
    | [] => "()"
    | [x] => x
    | xs => "(" ++ String.concat(~sep=", ", xs) ++ ")"
    };

  let eval_src = (~with_sum: bool, src: string): Exp.t => {
    let full_src = with_sum ? sum_prefix ++ src : src;
    let (map, elab) =
      StandaloneProgram.statics_and_elab(AtOnce.exp(full_src));
    if (Test_Statics_Prelude.collect_errors(map)
        |> Id.Map.exists(~f=marks =>
             !
               List.for_all(
                 marks,
                 ~f=
                   fun
                   | Mark.Redundant
                   | Mark.InexhaustiveMatch(_) => true
                   | _ => false,
               )
           )) {
      failwith("unexpected static error in: " ++ full_src);
    };
    Test_Evaluator_Prelude.evaluate(elab);
  };

  let same_result = (actual: Exp.t, expected: Exp.t): bool =>
    Equality.(
      equality({
        ...syntactic_settings,
        ignore_parens: true,
        ignore_constructor_types: true,
        ignore_list_types: true,
        ignore_unknown_provenance: true,
        ignore_explicit_unlabelling: true,
      })
    ).
      exp(
      actual,
      expected,
    );

  let arb_case = {
    let gen = rs => {
      let ty = gen_ty(rs);
      let v = gen_val(ty, rs);
      let n = 1 + QCheck.Gen.int_bound(3, rs);
      let arms = List.init(n, ~f=_ => gen_pat(ty, rs)) @ [PVar("v_fb")];
      (ty, arms, v);
    };
    QCheck.make(
      ~print=
        ((ty, arms, v)) =>
          Printf.sprintf(
            "ty=%s, val=%s, arms=[%s]",
            ty_src(ty),
            val_src(v),
            String.concat(~sep=" | ", List.map(arms, ~f=pat_src)),
          ),
      gen,
    );
  };

  /* A match takes the first matching arm and binds every variable to the
     sub-value at its place, in `case`, `let`, and `fun`. */
  let match_binds_what_it_should = ((ty, arms, v)): bool => {
    module F = IdTagged.FreshGrammar;
    let with_sum = uses_sum(ty);
    let (win_idx, win_pat, bindings) =
      List.find_mapi_exn(arms, ~f=(i, p) =>
        Option.map(ref_match(p, v), ~f=bs => (i, p, bs))
      );
    let var_names = List.map(bindings, ~f=fst);
    let expected_vals =
      tuple_of(List.map(bindings, ~f=((_, mv)) => val_src(mv)));
    let expected_vals_exp =
      exp_tuple_of(List.map(bindings, ~f=((_, mv)) => val_to_exp(mv)));
    let expected_pair_exp =
      F.Exp.tuple([F.Exp.int(win_idx), expected_vals_exp]);
    let scrut = Printf.sprintf("(%s : %s)", val_src(v), ty_src(ty));
    let rules_src =
      List.mapi(
        arms,
        ~f=(i, p) => {
          let body =
            i == win_idx
              ? Printf.sprintf("(%d, %s)", i, tuple_of(var_names))
              : Printf.sprintf("(%d, %s)", i, expected_vals);
          Printf.sprintf("| %s => %s", pat_src(p), body);
        },
      )
      |> String.concat(~sep=" ");
    let case_src = Printf.sprintf("case %s %s end", scrut, rules_src);
    let case_ok =
      same_result(eval_src(~with_sum, case_src), expected_pair_exp)
      || QCheck.Test.fail_reportf("case mismatch on %s", case_src);
    let let_fun_ok =
      if (List.is_empty(var_names)) {
        true;
      } else {
        let body = tuple_of(var_names);
        let let_src =
          Printf.sprintf(
            "let (%s : %s) = %s in %s",
            pat_src(win_pat),
            ty_src(ty),
            scrut,
            body,
          );
        let fun_src =
          Printf.sprintf(
            "(fun (%s : %s) -> %s)(%s)",
            pat_src(win_pat),
            ty_src(ty),
            body,
            scrut,
          );
        (
          same_result(eval_src(~with_sum, let_src), expected_vals_exp)
          || QCheck.Test.fail_reportf("let mismatch on %s", let_src)
        )
        && (
          same_result(eval_src(~with_sum, fun_src), expected_vals_exp)
          || QCheck.Test.fail_reportf("fun mismatch on %s", fun_src)
        );
      };
    /* For reordered labeled tuples, also match through an unknown scrutinee
       so PatternMatch's name-based reordering runs directly. */
    let unknown_tuple_ok =
      switch (ty, win_pat) {
      | (TLabeledPair(_, _), PLabeledPair(true, _, _)) =>
        let unk_src =
          Printf.sprintf(
            "case (%s : ?) | %s => (0, %s) | _ => (1, %s) end",
            scrut,
            pat_src(win_pat),
            tuple_of(var_names),
            expected_vals,
          );
        same_result(
          eval_src(~with_sum, unk_src),
          F.Exp.tuple([F.Exp.int(0), expected_vals_exp]),
        )
        || QCheck.Test.fail_reportf("unknown tuple mismatch on %s", unk_src);
      | _ => true
      };
    case_ok && let_fun_ok && unknown_tuple_ok;
  };
};

module HoleMatchLaw = {
  module F = IdTagged.FreshGrammar;

  let match_of = (p: Pat.t, d: DHExp.t) =>
    PatternMatch.matches(Util.Id.Map.empty, p, d).matches;

  let equal_match_result =
      (r1: PatternMatch.match_result, r2: PatternMatch.match_result): bool =>
    switch (r1, r2) {
    | (DoesNotMatch, DoesNotMatch)
    | (IndetMatch, IndetMatch) => true
    | (Matches(e1), Matches(e2)) =>
      List.equal(Environment.equal_binding(Exp.fast_equal), e1, e2)
    | (DoesNotMatch, IndetMatch | Matches(_))
    | (IndetMatch, DoesNotMatch | Matches(_))
    | (Matches(_), DoesNotMatch | IndetMatch) => false
    };

  type atom_pat =
    | AWild
    | AVar(string)
    | AInt(int)
    | ABool(bool)
    | AFloat(float)
    | AA
    | AB(bool, bool); /* (parenthesized head, payload) */

  type atom_val =
    | VHole
    | VInt(int)
    | VBool(bool)
    | VFloat(float)
    | VA
    | VB(bool);

  let to_pat =
    fun
    | AWild => F.Pat.wild()
    | AVar(x) => F.Pat.var(x)
    | AInt(n) => F.Pat.int(n)
    | ABool(b) => F.Pat.bool(b)
    | AFloat(x) => F.Pat.float(x)
    | AA => F.Pat.constructor("A", None)
    | AB(false, b) => F.Pat.ap(F.Pat.constructor("B", None), F.Pat.bool(b))
    | AB(true, b) =>
      F.Pat.ap(F.Pat.parens(F.Pat.constructor("B", None)), F.Pat.bool(b));

  let to_exp =
    fun
    | VHole => F.Exp.empty_hole()
    | VInt(n) => F.Exp.int(n)
    | VBool(b) => F.Exp.bool(b)
    | VFloat(x) => F.Exp.float(x)
    | VA => F.Exp.constructor("A", None)
    | VB(b) =>
      F.Exp.ap(Forward, F.Exp.constructor("B", None), F.Exp.bool(b));

  /* Independent reference for atomic matching: distinguishes -0.0 from 0.0,
     matches parenthesized constructor heads, and rejects A against B(_). */
  let ref_atom = (p: atom_pat, v: atom_val): PatternMatch.match_result =>
    switch (p, v) {
    | (AWild, _) => Matches([])
    | (AVar(x), v) => Matches([(x, to_exp(v))])
    | (_, VHole) => IndetMatch
    | (AInt(a), VInt(b)) => Int.equal(a, b) ? Matches([]) : DoesNotMatch
    | (ABool(a), VBool(b)) => Bool.equal(a, b) ? Matches([]) : DoesNotMatch
    | (AFloat(a), VFloat(b)) =>
      Util.FloatUtil.same(a, b) ? Matches([]) : DoesNotMatch
    | (AA, VA) => Matches([])
    | (AA, VB(_))
    | (AB(_, _), VA) => DoesNotMatch
    | (AB(_, a), VB(b)) => Bool.equal(a, b) ? Matches([]) : DoesNotMatch
    | (AInt(_), VBool(_) | VFloat(_) | VA | VB(_))
    | (ABool(_), VInt(_) | VFloat(_) | VA | VB(_))
    | (AFloat(_), VInt(_) | VBool(_) | VA | VB(_))
    | (AA | AB(_, _), VInt(_) | VBool(_) | VFloat(_)) => IndetMatch
    };

  let gen_atom_pat = (name: string) =>
    QCheck.Gen.oneof_list([
      AWild,
      AVar(name),
      AInt(1),
      AInt(2),
      ABool(true),
      ABool(false),
      AFloat(-0.0),
      AFloat(0.0),
      AA,
      AB(false, true),
      AB(true, true),
    ]);

  let gen_atom_val =
    QCheck.Gen.oneof_list([
      VHole,
      VInt(1),
      VInt(2),
      VBool(true),
      VBool(false),
      VFloat(-0.0),
      VFloat(0.0),
      VA,
      VB(true),
      VB(false),
    ]);

  let concrete_fills =
    F.Exp.[
      int(1),
      int(2),
      bool(true),
      bool(false),
      float(-0.0),
      float(0.0),
      constructor("A", None),
      ap(Forward, constructor("B", None), bool(true)),
    ];

  let fill_holes = (replacement: Exp.t, d: Exp.t): Exp.t =>
    Exp.map_term(
      ~f_exp=
        (continue, e) =>
          switch (e.term) {
          | EmptyHole => replacement
          | _ => continue(e)
          },
      d,
    );

  /* When a pattern matches a value with holes, it still matches every concrete
     filling of those holes with the same bound variable names. */
  let definite_match_survives_filling = (p, d) =>
    switch (match_of(p, d)) {
    | Matches(env) =>
      let names = List.map(env, ~f=fst);
      List.for_all(concrete_fills, ~f=fill =>
        switch (match_of(p, fill_holes(fill, d))) {
        | Matches(env') =>
          List.equal(String.equal, names, List.map(env', ~f=fst))
        | DoesNotMatch
        | IndetMatch => false
        }
      );
    | DoesNotMatch
    | IndetMatch => true
    };

  /* When a pattern does not match a value with holes, it still fails to match
     every concrete filling of those holes. */
  let definite_mismatch_survives_filling = (p, d) =>
    switch (match_of(p, d)) {
    | DoesNotMatch =>
      List.for_all(concrete_fills, ~f=fill =>
        switch (match_of(p, fill_holes(fill, d))) {
        | DoesNotMatch => true
        | Matches(_)
        | IndetMatch => false
        }
      )
    | Matches(_)
    | IndetMatch => true
    };

  type compound_kind =
    | CTuple
    | CListLit
    | CCons;

  let list_of_cons = (ps: list(Pat.t)): Pat.t =>
    List.fold_right(ps, ~init=F.Pat.list_lit([]), ~f=(p, tl) =>
      F.Pat.cons(p, tl)
    );

  let exp_list = (~open_tail: bool, vs: list(Exp.t)): Exp.t =>
    if (open_tail) {
      List.fold_right(vs, ~init=F.Exp.empty_hole(), ~f=(v, tl) =>
        F.Exp.cons(~ty=F.Typ.unknown(Internal), v, tl)
      );
    } else {
      F.Exp.list_lit(~ty=F.Typ.unknown(Internal), vs);
    };

  /* A definite mismatch in any component of a tuple, list literal, or cons
     pattern overrides an indeterminate component in either order. */
  let mismatch_beats_indet_in_compound = ((kind, ap1, ap2, av1, av2)) => {
    let (p1, p2) = (to_pat(ap1), to_pat(ap2));
    let (v1, v2) = (to_exp(av1), to_exp(av2));
    let r1 = match_of(p1, v1);
    let r2 = match_of(p2, v2);
    let atoms_ok =
      equal_match_result(r1, ref_atom(ap1, av1))
      && equal_match_result(r2, ref_atom(ap2, av2));
    let (p, d) =
      switch (kind) {
      | CTuple => (F.Pat.tuple([p1, p2]), F.Exp.tuple([v1, v2]))
      | CListLit => (
          F.Pat.list_lit([p1, p2]),
          exp_list(~open_tail=false, [v1, v2]),
        )
      | CCons => (
          list_of_cons([p1, p2]),
          exp_list(~open_tail=false, [v1, v2]),
        )
      };
    let expected_no =
      switch (r1, r2) {
      | (DoesNotMatch, _)
      | (_, DoesNotMatch) => true
      | (Matches(_) | IndetMatch, Matches(_) | IndetMatch) => false
      };
    let actual = match_of(p, d);
    atoms_ok
    && (!expected_no || actual == DoesNotMatch)
    && definite_match_survives_filling(p, d)
    && definite_mismatch_survives_filling(p, d);
  };

  let arb_compound = {
    let gen =
      QCheck.Gen.(
        map5(
          (kind, p1, p2, v1, v2) => (kind, p1, p2, v1, v2),
          oneof_list([CTuple, CListLit, CCons]),
          gen_atom_pat("x0"),
          gen_atom_pat("x1"),
          gen_atom_val,
          gen_atom_val,
        )
      );
    QCheck.make(
      ~print=
        ((kind, p1, p2, v1, v2)) =>
          Printf.sprintf(
            "%s: (%s, %s) against (%s, %s)",
            switch (kind) {
            | CTuple => "Tuple"
            | CListLit => "ListLit"
            | CCons => "Cons"
            },
            Pat.show(to_pat(p1)),
            Pat.show(to_pat(p2)),
            Exp.show(to_exp(v1)),
            Exp.show(to_exp(v2)),
          ),
      gen,
    );
  };

  /* `[p1, ..., pn]` and `p1 :: ... :: pn :: []` produce the exact same match
     result and bindings on every list literal and indeterminate cons value,
     and `p1 :: tl` binds `tl` to the tail when `p1` matches. */
  let list_lit_matches_like_cons = ((aps, open_tail, avs)) => {
    let ps = List.map(aps, ~f=to_pat);
    let vs = List.map(avs, ~f=to_exp);
    let d = exp_list(~open_tail, vs);
    let lit_res = match_of(F.Pat.list_lit(ps), d);
    let cons_res = match_of(list_of_cons(ps), d);
    let equiv_ok =
      equal_match_result(lit_res, cons_res)
      || QCheck.Test.fail_reportf(
           "ListLit gave %s, Cons gave %s",
           PatternMatch.show_match_result(lit_res),
           PatternMatch.show_match_result(cons_res),
         );
    let tail_bind_ok =
      switch (ps, vs) {
      | ([hp, ..._], [hv, ...tv]) =>
        let expected_tail = exp_list(~open_tail, tv);
        let expected =
          switch (match_of(hp, hv)) {
          | Matches(env) => Unboxing.Matches(env @ [("tl", expected_tail)])
          | DoesNotMatch => DoesNotMatch
          | IndetMatch => IndetMatch
          };
        let actual = match_of(F.Pat.cons(hp, F.Pat.var("tl")), d);
        equal_match_result(actual, expected)
        || QCheck.Test.fail_reportf(
             "Cons tail binding gave %s, expected %s",
             PatternMatch.show_match_result(actual),
             PatternMatch.show_match_result(expected),
           );
      | _ => true
      };
    equiv_ok
    && tail_bind_ok
    && definite_match_survives_filling(F.Pat.list_lit(ps), d)
    && definite_mismatch_survives_filling(F.Pat.list_lit(ps), d);
  };

  let arb_list_match = {
    let gen = rs => {
      let n_pat = QCheck.Gen.int_range(0, 3, rs);
      let n_val = QCheck.Gen.int_range(0, 3, rs);
      let aps =
        List.init(n_pat, ~f=i => gen_atom_pat("x" ++ Int.to_string(i), rs));
      let open_tail = QCheck.Gen.bool(rs);
      let avs = List.init(n_val, ~f=_ => gen_atom_val(rs));
      (aps, open_tail, avs);
    };
    QCheck.make(
      ~print=
        ((aps, open_tail, avs)) =>
          Printf.sprintf(
            "pats=[%s], scrut=%s",
            String.concat(
              ~sep=", ",
              List.map(aps, ~f=p => Pat.show(to_pat(p))),
            ),
            Exp.show(exp_list(~open_tail, List.map(avs, ~f=to_exp))),
          ),
      gen,
    );
  };
};

let tests = (
  "PatternMatch",
  IdTagged.FreshGrammar.[
    test_case("Unknown tuple labels leave matching indeterminate", `Quick, () => {
      List.iter(
        [
          Label.empty_hole(),
          Label.invalid("bad"),
          Label.multi_hole([Exp(Exp.int(1))]),
        ],
        ~f=l => {
          let named_pat =
            Pat.tuple_entries([Pat.labeled("a", Pat.var("x"))]);
          let unknown_pat =
            Pat.tuple_entries([Pat.labeled'(l, Pat.var("x"))]);
          let named_value =
            Exp.tuple_entries([Exp.labeled("a", Exp.int(1))]);
          let unknown_value =
            Exp.tuple_entries([Exp.labeled'(l, Exp.int(1))]);
          List.iter(
            [
              (named_pat, unknown_value),
              (unknown_pat, named_value),
              (unknown_pat, unknown_value),
            ],
            ~f=((pat, value)) => {
              let result =
                PatternMatch.matches(Util.Id.Map.empty, pat, value).matches;
              check(
                Alcotest.bool,
                "no match committed while label is unknown",
                true,
                switch (result) {
                | IndetMatch => true
                | Matches(_)
                | DoesNotMatch => false
                },
              );
            },
          );
        },
      )
    }),
    /* Rows: what the pattern's entry writes; columns: the value's. The
       same rule as for casts (TupleEntry.line_up). A single value without a
       label may be the entry's value, so a label waits for its type; one of
       several has no label (2782/F108). */
    test_case(
      "A match follows the labels of both entries",
      `Quick,
      () => {
        let entry = (labeled', unlabeled, label) =>
          switch (label) {
          | "" => unlabeled
          | "_" => labeled'(Label.explicit_non_label())
          | "?" => labeled'(Label.empty_hole())
          | name => labeled'(Label.label(name))
          };
        let result = (p, v) =>
          switch (
            PatternMatch.matches(
              Util.Id.Map.empty,
              Pat.tuple_entries([
                entry(
                  l => Pat.labeled'(l, Pat.var("x")),
                  Unlabeled(Pat.var("x")),
                  p,
                ),
              ]),
              Exp.tuple_entries([
                entry(
                  l => Exp.labeled'(l, Exp.int(1)),
                  Unlabeled(Exp.int(1)),
                  v,
                ),
              ]),
            ).
              matches
          ) {
          | Matches(_) => "yes"
          | DoesNotMatch => "no"
          | IndetMatch => "unknown"
          };
        List.iter(
          [
            ("", ["yes", "yes", "yes", "yes", "yes"]),
            ("a", ["unknown", "yes", "no", "unknown", "unknown"]),
            ("b", ["unknown", "no", "yes", "unknown", "unknown"]),
            ("_", ["yes", "no", "no", "yes", "unknown"]),
            ("?", ["unknown", "unknown", "unknown", "unknown", "unknown"]),
          ],
          ~f=((p, expected)) =>
          check(
            list(string),
            Printf.sprintf("(%s=x) against 1, a=1, b=1, _=1, ?=1", p),
            expected,
            List.map(["", "a", "b", "_", "?"], ~f=result(p)),
          )
        );
      },
    ),
    /* Statics arranges a pattern's entries as those of the value's type, so
       where it does not know the type, names alone give the order, and a
       match that needs more than names for it waits (2782/F87) */
    test_case(
      "A match in another order goes by the names, or waits",
      `Quick,
      () => {
        let result = (ps, vs) => {
          let entries = (labeled, unlabeled, labels) =>
            List.mapi(labels, ~f=(i, label) =>
              switch (label) {
              | "" => unlabeled(i)
              | "?" => labeled(Label.empty_hole(), i)
              | name => labeled(Label.label(name), i)
              }
            );
          let var = i => Pat.var("x" ++ Int.to_string(i));
          switch (
            PatternMatch.matches(
              Util.Id.Map.empty,
              Pat.tuple_entries(
                entries(
                  (l, i) => Pat.labeled'(l, var(i)),
                  i => Unlabeled(var(i)),
                  ps,
                ),
              ),
              Exp.tuple_entries(
                entries(
                  (l, i) => Exp.labeled'(l, Exp.int(i)),
                  i => Unlabeled(Exp.int(i)),
                  vs,
                ),
              ),
            ).
              matches
          ) {
          | Matches(_) => "yes"
          | DoesNotMatch => "no"
          | IndetMatch => "unknown"
          };
        };
        List.iter(
          [
            (["a", ""], ["", "a"], "unknown"),
            (["", "a"], ["a", ""], "unknown"),
            (["a", "b"], ["b", "a"], "yes"),
            (["a", "b", ""], ["b", "a", ""], "unknown"),
            (["a", "a"], ["a", "b"], "no"),
            (["a", ""], ["b", ""], "no"),
            (["a", "b"], ["", ""], "no"),
            (["a", "b"], ["a", ""], "no"),
            (["", ""], ["", ""], "yes"),
            (["a", "b"], ["", "c"], "no"),
            (["a", "b"], ["c", "d"], "no"),
            (["a", "b"], ["a", "c"], "no"),
            (["a", ""], ["a", "b"], "yes"),
            (["", ""], ["b", "a"], "yes"),
          ],
          ~f=((ps, vs, expected)) => {
            let shown = labels => String.concat(~sep=", ", labels);
            check(
              string,
              Printf.sprintf("(%s) against (%s)", shown(ps), shown(vs)),
              expected,
              result(ps, vs),
            );
          },
        );
      },
    ),
    test_case(
      "Labeled Tuple with casts",
      `Quick,
      () => {
        let pat =
          Pat.(
            tuple_entries([
              labeled("var", var("a")),
              labeled("val", var("b")),
            ])
          );
        let expression =
          Exp.(
            asc(
              tuple_entries([
                labeled(
                  "var",
                  asc(string("get_acne"), Typ.unknown(Internal)),
                ),
                labeled("val", asc(bool(true), Typ.unknown(Internal))),
              ]),
              Typ.(
                prod_entries([
                  labeled("var", unknown(SynSwitch)),
                  labeled("val", unknown(SynSwitch)),
                ])
              ),
            )
          );
        let matches: PatternMatch.match_result =
          PatternMatch.matches(Util.Id.Map.empty, pat, expression).matches;

        let equal_match_result =
            (r1: PatternMatch.match_result, r2: PatternMatch.match_result)
            : bool =>
          switch (r1, r2) {
          | (DoesNotMatch, DoesNotMatch) => true
          | (IndetMatch, IndetMatch) => true
          | (Matches(env1), Matches(env2)) =>
            List.equal(
              Environment.equal_binding(Language.Exp.fast_equal),
              List.sort(~compare, env1),
              List.sort(~compare, env2),
            )
          | _ => false
          };

        check(
          testable(PatternMatch.pp_match_result, equal_match_result),
          "Labeled Tuple with casts",
          Matches([
            ("b", Exp.(bool(true))),
            ("a", Exp.(string("get_acne"))),
          ]),
          matches,
        );
      },
    ),
  ]
  @ QuickAndSlow.law(
      ~quick=25,
      ~count=300,
      "match_binds_what_it_should",
      BindingLaw.arb_case,
      BindingLaw.match_binds_what_it_should,
    )
  @ QuickAndSlow.law(
      ~quick=100,
      ~count=2000,
      "mismatch_beats_indet",
      HoleMatchLaw.arb_compound,
      HoleMatchLaw.mismatch_beats_indet_in_compound,
    )
  @ QuickAndSlow.law(
      ~quick=100,
      ~count=2000,
      "list_lit_matches_like_cons",
      HoleMatchLaw.arb_list_match,
      HoleMatchLaw.list_lit_matches_like_cons,
    ),
);
