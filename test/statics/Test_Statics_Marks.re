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
  let+ (token, e) =
    oneof_weighted([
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

/* Whether `mark` says that `token`, read as the invalid `term`, is none. */
let names_token = (term: Any.t, token, mark: Mark.t) =>
  switch (term, mark) {
  | (TPat(_), TPatNotAVar(NotCapitalized | NotAParameter)) => true
  | (TPat(_), _) => false
  /* Other sorts name the token. */
  | _ => equal_mark(mark, BadToken(token))
  };

let wrong_or_missing = (sort, token) =>
  QCheck.Test.fail_reportf(
    "wrong or missing error for invalid %s %S",
    sort,
    token,
  );

/* Each term that is read as invalid has a mark of its own that names its
   token. */
let every_invalid_name_has_an_error = (parsed: Haz3lcore.MakeTerm.t, marks) =>
  Id.Map.for_alli(parsed.terms, ~f=(~key as id, ~data as term) =>
    switch (invalid(term)) {
    | None => true
    | Some((sort, token)) =>
      List.exists(marks_at(marks, id), ~f=names_token(term, token))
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
      Id.Map.iter(
        parsed.terms,
        ~f=term => {
          switch ((term: Any.t)) {
          | Mod(_) => count("module item")
          | Sig(_) => count("signature item")
          /* Only these two are counted by their sort. */
          | _ => ()
          };
          Option.iter(invalid(term), ~f=((sort, _)) => count(sort));
        },
      );
      let marks = collect_errors(statics_unchecked(parsed.term));
      no_token_is_lost(parsed, token, replaced)
      && every_invalid_name_has_an_error(parsed, marks);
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

/* ---- MisfitAscription: where a written type disagrees with what is expected ---- */

/* A type of [Test_Statics_Kinds] built from forms MisfitAscription steps into,
   with one leaf `Int` mutated to `Bool` on the annotated side (and bound
   variables alpha-renamed in `poly`/`rec` half the time). */
let misfit_case = {
  open QCheck.Gen;
  let rec shape = (~vars, ~binder_idx, fuel, rs): (string, string, string) => {
    let sub = shape(~vars, ~binder_idx, fuel - 1);
    let unchanged_leaf = oneof_list(["String", ...vars], rs);
    if (fuel <= 0) {
      let ana_leaf =
        switch (vars) {
        | [] => "Int"
        | [_, ..._] => bool(rs) ? oneof_list(vars, rs) : "Int"
        };
      (ana_leaf, "Bool", "leaf");
    } else {
      switch (int_bound(7, rs)) {
      | 0 =>
        let (ana, ann, _) = sub(rs);
        ("[" ++ ana ++ "]", "[" ++ ann ++ "]", "list");
      | 1 =>
        let (ana, ann, _) = sub(rs);
        if (bool(rs)) {
          (
            Printf.sprintf("(%s -> %s)", ana, unchanged_leaf),
            Printf.sprintf("(%s -> %s)", ann, unchanged_leaf),
            "arrow",
          );
        } else {
          (
            Printf.sprintf("(%s -> %s)", unchanged_leaf, ana),
            Printf.sprintf("(%s -> %s)", unchanged_leaf, ann),
            "arrow",
          );
        };
      | 2 =>
        let (ana, ann, _) = sub(rs);
        (
          Printf.sprintf("(a=%s, b=%s)", ana, unchanged_leaf),
          Printf.sprintf("(a=%s, b=%s)", ann, unchanged_leaf),
          "tuple",
        );
      | 3 =>
        let (ana, ann, _) = sub(rs);
        (
          Printf.sprintf("(+ A(%s) + B(%s))", ana, unchanged_leaf),
          Printf.sprintf("(+ B(%s) + A(%s))", unchanged_leaf, ann),
          "sum",
        );
      | 4 =>
        let v_ana = Printf.sprintf("a%d", binder_idx);
        let v_ann =
          int_bound(3, rs) > 0 ? Printf.sprintf("b%d", binder_idx) : v_ana;
        let (ana, ann, _) =
          shape(
            ~vars=[v_ana, ...vars],
            ~binder_idx=binder_idx + 1,
            fuel - 1,
            rs,
          );
        let ann =
          String.substr_replace_all(ann, ~pattern=v_ana, ~with_=v_ann);
        (
          Printf.sprintf("(poly %s -> (%s, %s))", v_ana, v_ana, ana),
          Printf.sprintf("(poly %s -> (%s, %s))", v_ann, v_ann, ann),
          "poly",
        );
      | 5 =>
        let v_ana = Printf.sprintf("r%d", binder_idx);
        let v_ann =
          int_bound(3, rs) > 0 ? Printf.sprintf("s%d", binder_idx) : v_ana;
        let (ana, ann, _) =
          shape(
            ~vars=[v_ana, ...vars],
            ~binder_idx=binder_idx + 1,
            fuel - 1,
            rs,
          );
        let ann =
          String.substr_replace_all(ann, ~pattern=v_ana, ~with_=v_ann);
        (
          Printf.sprintf("(rec %s -> (+ N + C(%s, %s)))", v_ana, ana, v_ana),
          Printf.sprintf("(rec %s -> (+ N + C(%s, %s)))", v_ann, ann, v_ann),
          "rec",
        );
      | 6 =>
        let (ana, ann, _) = sub(rs);
        switch (int_bound(3, rs)) {
        | 0 => (
            Printf.sprintf("Box(%s)", ana),
            Printf.sprintf("Box(%s)", ann),
            "application",
          )
        | 1 => (
            Printf.sprintf("Ign(Int, %s)", ana),
            Printf.sprintf("Ign(String, %s)", ann),
            "application",
          )
        | _ => (
            Printf.sprintf("Ign((Int, Int), %s)", ana),
            Printf.sprintf("Ign((x=Int, Int), %s)", ann),
            "application",
          )
        };
      | _ =>
        let (ana, ann, _) = sub(rs);
        ("(" ++ ana ++ ")", "(" ++ ann ++ ")", "parens");
      };
    };
  };
  rs => {
    let (ana, ann, kind) =
      shape(~vars=[], ~binder_idx=0, int_range(1, 3, rs), rs);
    let in_pat = bool(rs);
    (ana, ann, kind, in_pat);
  };
};

/* When a single leaf of a written type disagrees with the expected type,
   MisfitAscription marks that Bool leaf — not the enclosing sum, arrow, tuple,
   list, binder, or application — and reports an actually inconsistent pair. */
let misfit_marks_the_changed_leaf = ((ana, ann, _kind, in_pat)) => {
  let src =
    in_pat
      ? Printf.sprintf(
          "type Box(x) = (v=x) in type Ign(a, b) = b in let (p : %s) : %s = ? in p",
          ann,
          ana,
        )
      : Printf.sprintf(
          "type Box(x) = (v=x) in type Ign(a, b) = b in let p : %s = (? : %s) in p",
          ana,
          ann,
        );
  let info_map =
    statics_unchecked(Test_Statics_ParameterizedTypes.parse_menhir_exp(src));
  let mismatches =
    Id.Map.fold(info_map, ~init=[], ~f=(~key as _, ~data as info, acc) =>
      switch (info) {
      | Info.InfoTyp({ user_term, marks, ctx, _ }) =>
        List.fold(marks, ~init=acc, ~f=(acc, mark) =>
          switch (mark) {
          | Mark.ExpectationMismatch({ ana, syn, _ }) => [
              (user_term, ctx, ana, syn),
              ...acc,
            ]
          /* Other marks are not mismatches. */
          | _ => acc
          }
        )
      | Info.InfoExp({ marks, _ })
      | Info.InfoPat({ marks, _ }) =>
        List.exists(
          marks,
          ~f=
            fun
            | Mark.ExpectationMismatch(_) => true
            /* Only ExpectationMismatch marks indicate a misfit ascription. */
            | _ => false,
        )
          ? QCheck.Test.fail_reportf(
              "mismatched on term instead of written type in: %s",
              src,
            )
          : acc
      | Info.InfoLabel({ marks: [_, ..._], _ }) =>
        QCheck.Test.fail_reportf("unexpected label mark in: %s", src)
      | Info.InfoDrv(_)
      | Info.InfoTPat(_)
      | Info.InfoMod(_)
      | Info.InfoSig(_)
      | Info.InfoMPat(_)
      | Info.InfoHyp(_)
      | Info.InfoLabel({ marks: [], _ })
      | Info.Secondary(_) => acc
      }
    );
  switch (mismatches) {
  | [(marked, ctx, exp_ana, exp_syn)] =>
    let is_bool_leaf =
      switch (Typ.strip_wrappers(marked).term) {
      | Atom(Bool) => true
      /* Any larger node means localization failed to step down to the leaf. */
      | _ => false
      };
    let ana_in_scope =
      List.for_all(Typ.free_vars(exp_ana), ~f=v =>
        Option.is_some(Ctx.lookup_tvar(ctx, v))
      );
    is_bool_leaf
    && ana_in_scope
    && !Typ.is_consistent(ctx, exp_ana, exp_syn)
    || QCheck.Test.fail_reportf(
         "expected in-scope Bool leaf mark, got %s (ana=%s, syn=%s) in: %s",
         Typ.pretty_print(marked),
         Typ.pretty_print(exp_ana),
         Typ.pretty_print(exp_syn),
         src,
       );
  | _ =>
    QCheck.Test.fail_reportf(
      "expected 1 ExpectationMismatch on type, got %d in: %s",
      List.length(mismatches),
      src,
    )
  };
};

let misfit_ascription_marks = {
  let (aims, count) =
    coverage([
      "list",
      "arrow",
      "tuple",
      "sum",
      "poly",
      "rec",
      "application",
      "parens",
      "exp_asc",
      "pat_asc",
    ]);
  QuickAndSlow.law(
    ~quick=40,
    ~count=1000,
    ~aims,
    "a_misfit_ascription_marks_the_offending_leaf",
    QCheck.make(
      ~print=
        ((ana, ann, _, in_pat)) =>
          (in_pat ? "pat: " : "exp: ") ++ ann ++ " vs " ++ ana,
      misfit_case,
    ),
    ((_, _, kind, in_pat) as case) => {
      count(kind);
      count(in_pat ? "pat_asc" : "exp_asc");
      misfit_marks_the_changed_leaf(case);
    },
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
  @ signature_name_marks
  @ theorem_name_marks
  @ misfit_ascription_marks,
);
