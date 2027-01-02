open Language;
open Test_Statics_Prelude;
module K = Test_Statics_Kinds;
module G = IdTagged.FreshGrammar;

let coverage = names => {
  let aims = List.map(names, ~f=QuickAndSlow.aim(~minimum=1));
  let count = what =>
    QuickAndSlow.reach(
      List.find_exn(aims, ~f=a => String.equal(a.what, what)),
    );
  (aims, count);
};

/* Pick a place in a type made by the kinds generator. For a projection we
   want the product itself (parts normally breaks one of its fields).
   In an application only the arguments need a proper type. The function
   may have an arrow kind. */
let rec place = (~product, rs) => {
  let kind = K.Gen.one_in(8, rs) ? K.Gen.kind(rs) : TypKind.Type;
  let t =
    K.Gen.typ(K.Gen.empty(false), kind, QCheck.Gen.int_range(1, 3, rs), rs);
  let choices =
    switch (t) {
    | K.Entry(p, l) => [(true, p, (p => K.Entry(p, l)))]
    | Extend(_) => K.parts(t)
    | Ap(_) =>
      product ? [] : List.filter(K.parts(t), ~f=((proper, _, _)) => proper)
    | Int
    | ModuleEntry(_)
    | Var(_)
    | List(_)
    | Tuple(_)
    | Record(_)
    | Arrow(_)
    | Sum(_)
    | Parens(_)
    | Poly(_)
    | Rec(_)
    | Abs(_)
    | Signature(_) => product ? [] : K.parts(t)
    };
  switch (choices) {
  | [] => place(~product, rs)
  | _ =>
    let (proper, _, put) = QCheck.Gen.oneof_list(choices, rs);
    (proper, put);
  };
};

let form = (t: K.ty) =>
  switch (t) {
  | List(_) => "list"
  | Tuple(_) => "tuple"
  | Record(_) => "record"
  | Arrow(_) => "arrow"
  | Sum(_) => "sum"
  | Parens(_) => "parens"
  | Ap(_) => "argument"
  | Entry(_) => "projection"
  | Extend(_) => "extension"
  | Poly(_) => "poly"
  | Rec(_) => "rec"
  | Signature(ValueMember, _) => "sig let"
  | Signature(TypeMember(_), _) => "sig type"
  | Signature(Submodule, _) => "sig module"
  | Abs(_) => "abs"
  | Int
  | ModuleEntry(_)
  | Var(_) => failwith("a leaf has no parts")
  };

let read = t =>
  switch (
    Test_Statics_ParameterizedTypes.parse_menhir_exp(
      "? : " ++ K.Print.typ(t),
    ).
      term
  ) {
  | Asc(_, t) => t
  /* The text is an annotation, so any other form is a fault of the reader. */
  | _ => failwith("expected a type annotation")
  };

/* An alias must demand its own entry to discover its head. In a
   recursive tuple only the selected field should count. */
let own_entry = rs => {
  let label = QCheck.Gen.oneof_list(["x", "y"], rs);
  let own: K.ty = Entry(Var("Z"), label);
  let z: K.ty = Var("Z");
  let applied: K.ty = Ap(z, [Some(Var("p"))]);
  let ps = K.Gen.params(QCheck.Gen.int_range(1, 3, rs), rs);
  let count = QCheck.Gen.int_range(1, List.length(ps), rs);
  let args = List.map(ps, ~f=p => Some(K.Var(p)));
  let slots =
    QCheck.Gen.shuffle_list(
      List.init(count, ~f=_ => None) @ List.drop(args, count),
      rs,
    );
  let partial: K.ty = Ap(z, slots);
  let deferred: K.ty =
    Ap(
      QCheck.Gen.bool(rs) ? partial : Parens(partial),
      List.take(args, count),
    );
  QCheck.Gen.oneof_list(
    [
      ([], K.Entry(Entry(Record([("a", z)]), "a"), label)),
      ([], Entry(Record([("a", own)]), "a")),
      ([], Entry(Signature(ValueMember, own), "x")),
      ([], Entry(Ap(Abs(["q"], Var("q")), [Some(z)]), label)),
      ([], Abs(["p"], Entry(applied, label))),
      (
        ["p"],
        Abs(["q"], Entry(Ap(applied, [Some(Var("q"))]), label)),
      ),
      ([], Rec("R", own)),
      ([], Rec("R", Entry(Var("R"), label))),
      (["p"], Rec("R", Entry(applied, label))),
      ([], K.Gen.nested_entry(own, "c", rs)),
      ([], Entry(z, "?")),
      ([], Entry(Rec("R", z), "?")),
      (["p"], Entry(applied, "?")),
      (["p"], Entry(Ap(Ap(z, [None]), [Some(Var("p"))]), label)),
      (ps, Entry(deferred, label)),
      (ps, Extend(deferred, Record([("c", Int)]))),
    ],
    rs,
  );
};

/* No binder in Gen.typ binds Unbound, Option or Target. A type function
   alone can define a type member, or be the body of a rec or abs (which
   inherit or return its kind). There, ask for a proper type inside a list. */
let wrong = (~proper, rs) => {
  let x =
    K.Gen.typ(K.Gen.empty(false), Type, QCheck.Gen.int_bound(1, rs), rs);
  let option: K.ty = Var("Option");
  switch (QCheck.Gen.int_bound(11, rs)) {
  | 0
  | 7 => ("nonfunction", read(K.apply_nonfunction(x)))
  | 1
  | 8 => ("arity", read(K.too_many(option, [Some(x)])))
  | 2 => ("free", read(Var("Unbound")))
  | 3 => ("kind", read(proper ? option : List(option)))
  | 4 => (
      "no entries",
      read(Entry(QCheck.Gen.bool(rs) ? Int : List(x), "a")),
    )
  | 5 => ("duplicate", read(Record([("a", x), ("a", Int)])))
  | 10 =>
    /* A valid pattern in a value binding that names no member of a
       signature, whatever its annotation says */
    let name =
      QCheck.Gen.oneof_list(
        [G.Pat.wild(), G.Pat.int(1), G.Pat.list_lit([G.Pat.var("x")])],
        rs,
      );
    let item = G.Sig.sig_let(G.Pat.asc(name, read(x)));
    ("missing name", Typ.fresh(Sig(Open([item]))));
  | 9 =>
    let (params, def) = own_entry(rs);
    ("own entry", read(Signature(TypeMember(params, None), def)));
  | 11 =>
    let n = QCheck.Gen.int_range(1, 6, rs);
    let label = K.Entries.label;
    let circle =
      List.init(n, ~f=i =>
        (label(i), K.Entry(Var("R"), label((i + 1) % n)))
      );
    let fields = circle @ [("c", x)];
    ("circular entry", read(Entry(Rec("R", Record(fields)), label(0))));
  | _ => (
      "malformed",
      G.Typ.unknown(
        Hole(MultiHole([Typ(G.Typ.int()), Typ(G.Typ.int())])),
      ),
    )
  };
};

let type_case = rs => {
  /* Projection and extension request a product instead of just a type. */
  let (proper, put) = place(~product=K.Gen.one_in(4, rs), rs);
  let (error, bad) = wrong(~proper, rs);
  let around = put(K.Var("Target"));
  /* Typ.subst deliberately stops at signatures. Keep the original ids,
     including the label of a duplicate field. */
  let inside =
    Typ.map_term(
      ~f_typ=
        (go, t: Typ.t) =>
          switch (t.term) {
          | Var(x) when String.equal(TyVar.written(x), "Target") => bad
          /* Only a variable is replaced. */
          | _ => go(t)
          },
      read(around),
    );
  (error, form(around), bad, inside);
};

let marks_at = (marks, id) =>
  Id.Map.find(marks, id) |> Option.value(~default=[]);

let ascribed = (t: Typ.t) => G.Exp.asc(G.Exp.empty_hole(), t);
let marks_of_type = t => collect_errors(statics_unchecked(ascribed(t)));

/* The marks are compared, not only their places, where a product error could hide
   the unbound name in Nope.b. */
let lost = mark => QCheck.Test.fail_reportf("lost %s", Mark.show(mark));

/* Every mark that a wrong type has alone is also there inside of another type,
   at the same id. */
let a_wrong_type_stays_wrong = ((bad: Typ.t, inside: Typ.t)) => {
  let within = marks_of_type(inside);
  Id.Map.for_alli(marks_of_type(bad), ~f=(~key as id, ~data as alone) =>
    List.for_all(alone, ~f=mark =>
      List.mem(marks_at(within, id), mark, ~equal=equal_mark) || lost(mark)
    )
  );
};

/* What type_case promises of the type that it puts inside */
let is_wrong = bad =>
  !Id.Map.is_empty(marks_of_type(bad))
  || QCheck.Test.fail_report("the type alone has no mark");

let type_marks = {
  let (aims, count) =
    coverage([
      "nonfunction",
      "arity",
      "free",
      "kind",
      "no entries",
      "duplicate",
      "malformed",
      "own entry",
      "circular entry",
      "missing name",
      "list",
      "tuple",
      "record",
      "arrow",
      "sum",
      "parens",
      "argument",
      "projection",
      "extension",
      "poly",
      "rec",
      "abs",
      "sig let",
      "sig type",
      "sig module",
    ]);
  let show = t => QCheck_Util.show_core_exp(ascribed(t));
  let print = ((_, _, bad, inside)) =>
    show(bad) ++ " inside " ++ show(inside);
  QuickAndSlow.law(
    ~quick=64,
    ~count=1500,
    ~aims,
    "a_wrong_type_stays_wrong",
    QCheck.make(~print, type_case),
    ((error, context, bad, inside)) => {
      count(error);
      count(context);
      is_wrong(bad) && a_wrong_type_stays_wrong((bad, inside));
    },
  );
};

/* Replace name tiles, then let MakeTerm read the edited segment.
   The reader decides when a token is a name, a wildcard, a deferral,
   part of a larger form, or invalid. */
let change = (token, e) => {
  let replaced = ref(Id.Set.empty);
  let segment =
    Haz3lcore.(
      QCheck_Util.editable_segment(e)
      |> Segment.map_deep(
           List.map(
             ~f=
               fun
               | Piece.Tile({ form: Tok(name), _ } as t)
                   when Token.is_var(name) || Token.is_ctr(name) => {
                   replaced := Id.Set.add(replaced^, t.id);
                   Piece.Tile({
                     ...t,
                     form: Tok(token),
                   });
                 }
               /* Other tiles keep their spelling. */
               | p => p,
           ),
           _,
         )
    );
  (segment, replaced^);
};

let tokens = ["_", "let", "+", "1", "A", "^o^"];
let token_case = {
  open QCheck.Gen;
  let full = QCheck_Util.arb_exp_full(~size=3, ~fuel=2, ()).gen;
  let items = QCheck_Util.arb_exp_full(~size=2, ~fuel=2, ~items=true, ()).gen;
  /* A module item contributes no neighbor. This lets the bad item
     stand alone, first, last or between two signature members. */
  let neighbor =
    map(
      (e: Exp.t) =>
        switch (e.term) {
        | TyAlias(_, { term: Sig(Open(members)), _ }, _) => members
        /* Only the alias that gen_item_exp_full makes holds a signature. */
        | _ => []
        },
      items,
    );
  let token = oneof_list(tokens);
  /* A token for the item itself has no Menhir constructor. */
  let signature = {
    let+ (before, after) = pair(neighbor, neighbor);
    G.Exp.asc(
      G.Exp.empty_hole(),
      Typ.fresh(Sig(Open(before @ [G.Sig.invalid("x"), ...after]))),
    );
  };
  /* The ordinary binder generator separates its parameters with commas. */
  let gap = {
    let+ (alias, body) = pair(bool, full);
    let tp =
      G.TPat.multi_hole([TPat(G.TPat.var("a")), TPat(G.TPat.var("b"))]);
    alias
      ? G.Exp.ty_alias(
          G.TPat.param(G.TPat.var("T"), [tp]),
          G.Typ.int(),
          body,
        )
      : G.Exp.typ_fun(tp, body, None);
  };
  let+ (token, e) =
    oneof_weighted([
      (1, pair(token, gap)),
      (6, pair(token, items)),
      (3, pair(token, full)),
      (2, pair(token, signature)),
      /* A module item can be an expression, so use a token invalid there too. */
      (1, return(("^o^", G.Exp.module_([G.Mod.invalid("x")])))),
    ]);
  (token, change(token, e));
};

let invalid = (any: Any.t) =>
  switch (any) {
  | Exp({ term: Invalid(token), _ }) => Some(("exp", token))
  | Pat({ term: Invalid(token), _ }) => Some(("pat", token))
  | Typ({ term: Unknown(Hole(Invalid(token))), _ }) =>
    Some(("typ", token))
  | TPat({ term: Invalid(token), _ }) => Some(("tpat", token))
  | MPat({ term: Invalid(token), _ }) => Some(("mpat", token))
  | Mod({ term: Invalid(token), _ }) => Some(("mod", token))
  | Sig({ term: Invalid(token), _ }) => Some(("sig", token))
  | Label({ term: Invalid(token), _ }) => Some(("label", token))
  /* MakeTerm reads rules as expressions. Derivations use DrvInfo. */
  | Drv(_)
  | Exp(_)
  | Pat(_)
  | Typ(_)
  | TPat(_)
  | Hyp(_)
  | MPat(_)
  | Mod(_)
  | Sig(_)
  | Label(_)
  | Rul(_)
  | Any () => None
  };

let empty = (term: Any.t) =>
  switch (term) {
  | Exp({ term: EmptyHole, _ })
  | Pat({ term: EmptyHole, _ })
  | Typ({ term: Unknown(Hole(EmptyHole)), _ })
  | TPat({ term: EmptyHole, _ })
  | MPat({ term: EmptyHole, _ })
  | Mod({ term: EmptyHole, _ })
  | Sig({ term: EmptyHole, _ })
  | Label({ term: EmptyHole, _ }) => true
  /* Other terms still have content. */
  | _ => false
  };

/* A parameter list and parentheses can stand between an alias name
   and its declaration. Follow only their head, never a parameter. */
let rec alias_name = (infos, id) =>
  switch (Statics.Map.parent_term_of(infos, id)) {
  | Some(
      Exp({ term: TyAlias(_), _ }) | Mod({ term: ModType(_), _ }) |
      Sig({ term: SigType(_), _ }),
    ) =>
    true
  | Some(TPat({ term: Parens(head) | Param(head, _), _ } as tp)) =>
    Id.equal(TPat.rep_id(head), id) && alias_name(infos, TPat.rep_id(tp))
  /* Only a type declaration can introduce an alias. */
  | _ => false
  };

let names_token = (infos, id, term: Any.t, token, mark: Mark.t) =>
  switch (term, mark) {
  | (TPat(_), _) when !alias_name(infos, id) =>
    equal_mark(mark, TPatNotAVar(NotAParameter))
  /* Other sorts name the token. */
  | _ => equal_mark(mark, BadToken(token))
  };

let wrong_or_missing = (sort, token) =>
  QCheck.Test.fail_reportf(
    "wrong or missing error for invalid %s %S",
    sort,
    token,
  );

/* The reader also temporarily uses a multi-hole on the commas of a
   binder list. A missing separator has a grout piece instead. */
let binder_gap = (parsed: Haz3lcore.MakeTerm.t, id, term: Any.t) =>
  switch (term) {
  | TPat({ term: MultiHole(_), _ }) =>
    Option.exists(
      Haz3lcore.TermData.root_piece(id, parsed.term_data),
      ~f=Haz3lcore.Piece.is_grout,
    )
  | _ => false
  };

/* Each parameter remains addressable even when the list owns its commas. */
let parameters_keep_their_ids = (parsed: Haz3lcore.MakeTerm.t) =>
  Id.Map.for_all(parsed.terms, ~f=term =>
    switch (term) {
    | TPat({ term: Param(_, params), _ }) =>
      List.for_all(
        params,
        ~f=p => {
          let id = TPat.rep_id(p);
          Option.exists(Id.Map.find(parsed.terms, id), ~f=tm =>
            Id.equal(id, Any.rep_id(tm))
          )
          || QCheck.Test.fail_report("parameters_keep_their_ids");
        },
      )
    /* Only a parameter list can take over a parameter's id. */
    | _ => true
    }
  );

/* Each invalid name or binder gap has a syntax error of its own. */
let every_invalid_name_has_an_error = (parsed: Haz3lcore.MakeTerm.t, infos) =>
  Id.Map.for_alli(parsed.terms, ~f=(~key as id, ~data as term) =>
    switch (invalid(term)) {
    | None =>
      !binder_gap(parsed, id, term)
      || Option.exists(Id.Map.find(infos, id), ~f=info =>
           Info.is_syntax_error(info)
           && List.mem(
                Info.marks_of(info),
                alias_name(infos, id) ? IsMulti : TPatNotAVar(NotAParameter),
                ~equal=equal_mark,
              )
         )
      || wrong_or_missing("tpat", "gap")
    | Some((sort, token)) =>
      Option.exists(Id.Map.find(infos, id), ~f=info =>
        Info.is_syntax_error(info)
        && List.exists(
             Info.marks_of(info),
             ~f=names_token(infos, id, term, token),
           )
      )
      || wrong_or_missing(sort, token)
    }
  );

/* No token that was put in the place of a name is read as an empty hole. */
let no_token_is_lost = (parsed: Haz3lcore.MakeTerm.t, token, replaced) =>
  Id.Map.for_alli(parsed.terms, ~f=(~key as id, ~data as term) =>
    !(Id.Set.mem(replaced, id) && empty(term))
    || QCheck.Test.fail_reportf("reader lost token %S", token)
  );

/* The terms are those that the reader made: looking only through Info would miss
   an invalid term that the checker skipped altogether. */
let token_marks = {
  open Haz3lcore;
  let (aims, count) =
    coverage(
      tokens
      @ [
        "binder gap",
        "module item",
        "signature item",
        "exp",
        "pat",
        "typ",
        "tpat",
        "mpat",
        "mod",
        "sig",
        "label",
      ],
    );
  QuickAndSlow.law(
    ~quick=42,
    ~count=1500,
    ~aims,
    "every_invalid_name_has_an_error",
    QCheck.make(
      ~print=((_, (seg, _))) => Printer.of_segment(~holes="?", seg),
      token_case,
    ),
    ((token, (program, replaced))) => {
      count(token);
      let parsed =
        MakeTerm.from_zip_for_sem(Zipper.unzip(program), ~root=Exp);
      Id.Map.iteri(
        parsed.terms,
        ~f=(~key as id, ~data as term) => {
          if (binder_gap(parsed, id, term)) {
            count("binder gap");
          };
          switch ((term: Any.t)) {
          | Mod(_) => count("module item")
          | Sig(_) => count("signature item")
          /* Only these two are counted by their sort. */
          | _ => ()
          };
          Option.iter(invalid(term), ~f=((sort, _)) => count(sort));
        },
      );
      let infos = statics_unchecked(parsed.term);
      no_token_is_lost(parsed, token, replaced)
      && parameters_keep_their_ids(parsed)
      && every_invalid_name_has_an_error(parsed, infos);
    },
  );
};

/* `? : { let p }` */
let signature_let = (p: Pat.t): Exp.t =>
  G.Exp.asc(G.Exp.empty_hole(), Typ.fresh(Sig(Open([G.Sig.sig_let(p)]))));
/* The ids of the pattern as written, without those of statics' own copies */
let ids = (p: Pat.t): Id.Set.t => {
  let found = ref(Id.Set.empty);
  Exp.each_tag(
    ({ ids, _ }) => found := List.fold(ids, ~init=found^, ~f=Id.Set.add),
    signature_let(p),
  );
  found^;
};

/* The error that the inspector shows on each part that is only around `inner`:
   `((3))` has two of them, and `3` itself. */
let rec errors_around = (statics, p: Pat.t, inner: Pat.t) => {
  let shown =
    Haz3lcore.Indicated.presented(
      statics,
      Id.Map.find(statics, Pat.rep_id(p)),
    );
  [
    Option.value_map(shown, ~default=[], ~f=Info.marks_of),
    ...switch (p.term) {
       | Parens(q)
       | Projector(_, q)
       | Asc(q, _) when !phys_equal(p, inner) =>
         errors_around(statics, q, inner)
       /* Nothing else is only around another pattern. */
       | _ => []
       },
  ];
};

/* Where a signature's `let` names no variable, all that stands around the
   pattern has its error. */
let what_is_around_no_name_has_its_error = (p: Pat.t) =>
  errors_around(statics_unchecked(signature_let(p)), p, Pat.unannotated(p))
  |> List.for_all(~f=List.equal(equal_mark, [ExpectedSignatureName]));

/* The error of a signature's `let` that names no variable does not depend on its
   annotation. */
let a_signature_name_error_ignores_the_type = (p: Pat.t, t: Typ.t) => {
  let errors = p => collect_errors(statics_unchecked(signature_let(p)));
  let in_pattern = Id.Map.filter_keys(~f=Id.Set.mem(ids(p)));
  let alone = in_pattern(errors(p));
  let annotated = in_pattern(errors(G.Pat.asc(p, t)));
  let its_own = Id.Map.find(alone, Pat.rep_id(Pat.unannotated(p)));
  let same_marks = List.equal(equal_mark);
  Option.equal(same_marks, its_own, Some([ExpectedSignatureName]))
  && Id.Map.equal(same_marks, alone, annotated);
};

/* A pattern that names no variable and is no hole, in up to two pairs of
   parentheses, and any type. It has no annotation yet: of two, `_ : a : t`, the
   first does not bind its `a`. AST
   draws no application of anything but a constructor. */
let no_name_case = {
  open QCheck.Gen;
  let pat =
    map(
      p =>
        MenhirParser.Conversion.Pat.of_menhir_ast(p)
        |> Grammar.map_pat_annotation(_ => IdTagged.IdTag.fresh()),
      MenhirParser.AST.gen_pat_sized(~minimal_idents=true, 6),
    );
  let ap = map2((f, x) => G.Pat.ap(f, x), pat, pat);
  let names_none = (p: Pat.t) =>
    switch (p.term) {
    | Var(_)
    | EmptyHole
    | Invalid(_)
    | MultiHole(_) => false
    | Wild
    | Atom(_)
    | ListLit(_)
    | Qualified(_)
    | Constructor(_)
    | Cons(_)
    | Tuple(_)
    | LabelLit(_)
    | TypeParams(_)
    | Ap(_)
    | Parens(_)
    | Projector(_)
    | Asc(_) => true
    };
  let rec no_name = rs => {
    let p = Pat.unannotated(oneof_weighted([(5, pat), (1, ap)], rs));
    names_none(p) ? p : no_name(rs);
  };
  let rec in_parens = (n, p) =>
    n == 0 ? p : in_parens(n - 1, G.Pat.parens(p));
  pair(
    map2(in_parens, int_bound(2), no_name),
    QCheck_Util.arb_typ_full(~size=2, ~fuel=2, ()).gen,
  );
};

let signature_name_marks = {
  let print = ((p, t)) =>
    QCheck_Util.show_core_exp(signature_let(G.Pat.asc(p, t)));
  QuickAndSlow.law(
    ~quick=60,
    ~count=1500,
    "a_signature_name_error_ignores_the_type",
    QCheck.make(~print, no_name_case),
    ((p, t)) =>
    a_signature_name_error_ignores_the_type(p, t)
    && (
      what_is_around_no_name_has_its_error(G.Pat.asc(p, t))
      || QCheck.Test.fail_report("what_is_around_no_name_has_its_error")
    )
  );
};

/* Any pattern but a bare variable is no name of a theorem. The error stands on
   the whole of it, whatever errors its parts have. */
let theorem_name_marks = {
  let theorem = ((p: Pat.t, t)) => {
    let p = G.Pat.asc(p, t);
    let name: Hyp.t = {
      term: MultiHole([Pat(p)]),
      annotation: p.annotation,
    };
    (name, Exp.fresh(Theorem(name, G.Exp.bool(true), G.Exp.int(0))));
  };
  QuickAndSlow.law(
    ~quick=60,
    ~count=1500,
    "a_theorem_name_that_is_none_has_its_error",
    QCheck.make(
      ~print=case => QCheck_Util.show_core_exp(snd(theorem(case))),
      no_name_case,
    ),
    case => {
      let (name, e) = theorem(case);
      Id.Map.find(statics_unchecked(e), Hyp.rep_id(name))
      |> Option.value_map(~default=[], ~f=Info.marks_of)
      |> List.equal(equal_mark, [ExpectedTheoremName]);
    },
  );
};

let tests = (
  "Statics.Marks",
  type_marks
  @ token_marks
  @ [
    Alcotest.test_case(
      "An extra parameter list leaves the invalid alias name at the head",
      `Quick,
      () => {
        open Haz3lcore;
        let src = "type 1(a)(b) = Int in 1";
        let z = Parser.to_zipper(~root=Exp, src) |> Option.value_exn;
        let parsed = MakeTerm.from_zip_for_sem(z, ~root=Exp);
        let infos = statics_unchecked(parsed.term);
        Alcotest.(check(bool))(
          src,
          true,
          every_invalid_name_has_an_error(parsed, infos),
        );
      },
    ),
  ]
  @ signature_name_marks
  @ theorem_name_marks,
);
