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
          switch (Typ.written_term(t)) {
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
        | TyAlias(_, ty, _) =>
          switch (Typ.written_term(ty)) {
          | Sig(Open(members)) => members
          | _ => []
          }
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
  /* Among all forms a theorem comes up about once in 500 draws. */
  let theorem =
    Exp.fresh(
      Theorem(Hyp.fresh(Var("x")), G.Exp.bool(true), G.Exp.int(0)),
    );
  let+ (token, e) =
    oneof_weighted([
      (6, pair(token, items)),
      (3, pair(token, full)),
      (2, pair(token, signature)),
      (1, pair(token, return(theorem))),
      /* A module item can be an expression, so use a token invalid there too. */
      (1, return(("^o^", G.Exp.module_([G.Mod.invalid("x")])))),
    ]);
  (token, change(token, e));
};

let invalid = (any: Any.t) =>
  switch (any) {
  | Exp({ term: Invalid(token), _ }) => Some(("exp", token))
  | Pat({ term: Invalid(token), _ }) => Some(("pat", token))
  | Typ(t) =>
    switch (Typ.written_term(t)) {
    | Unknown(Hole(Invalid(token))) => Some(("typ", token))
    | _ => None
    }
  | TPat({ term: Invalid(token), _ }) => Some(("tpat", token))
  | MPat({ term: Invalid(token), _ }) => Some(("mpat", token))
  | Mod({ term: Invalid(token), _ }) => Some(("mod", token))
  | Sig({ term: Invalid(token), _ }) => Some(("sig", token))
  | Label({ term: Invalid(token), _ }) => Some(("label", token))
  | Hyp({ term: Invalid(token), _ }) => Some(("theorem name", token))
  /* MakeTerm reads rules as expressions. Derivations use DrvInfo. */
  | Drv(_)
  | Exp(_)
  | Pat(_)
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
  | TPat({ term: EmptyHole, _ })
  | MPat({ term: EmptyHole, _ })
  | Mod({ term: EmptyHole, _ })
  | Sig({ term: EmptyHole, _ })
  | Label({ term: EmptyHole, _ }) => true
  | Typ(t) =>
    switch (Typ.written_term(t)) {
    | Unknown(Hole(EmptyHole)) => true
    | _ => false
    }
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
        "theorem name",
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
      MenhirParser.AST.gen_pat_full(~size=5, ~fuel=2, ()),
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
    ~quick=30,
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

/* Grow two types around a single disagreement. Keep the two names
   for each binder together so a shared leaf can use either spelling. */
let misfit_case = {
  open QCheck.Gen;
  let f = Printf.sprintf;
  let rec shape = (scope, depth, rs) => {
    let sub = shape(scope, depth - 1);
    let (x, y) = oneof_list([("String", "String"), ...scope], rs);
    let wrap = (kind, left, right) => {
      let (a, b, _) = sub(rs);
      (left(a), right(b), kind);
    };
    let both = (kind, put) => wrap(kind, put, put);
    let bind = (kind, put) => {
      let x = f("a%d", depth);
      let y = int_bound(3, rs) > 0 ? f("b%d", depth) : x;
      let (a, b, _) = shape([(x, y), ...scope], depth - 1, rs);
      (put(x, a), put(y, b), kind);
    };
    if (depth == 0) {
      /* Exercise renaming even when the only binder is outside several
         layers of the disagreement. */
      let expected =
        switch (scope) {
        | [] => "Int"
        | [_, ..._] => fst(oneof_list(scope, rs))
        };
      (expected, "Bool", "leaf");
    } else {
      switch (int_bound(8, rs)) {
      | 0 => both("list", f("[%s]"))
      | 1 =>
        let arrow =
          bool(rs)
            ? ((x, a) => f("(%s -> %s)", x, a))
            : ((x, a) => f("(%s -> %s)", a, x));
        wrap("arrow", arrow(x), arrow(y));
      | 2 => wrap("tuple", f("(a=%s, b=%s)", x), f("(a=%s, b=%s)", y))
      | 3 =>
        wrap(
          "sum",
          a => f("(+ A(%s) + B(%s))", a, x),
          f("(+ B(%s) + A(%s))", y),
        )
      | 4 => bind("poly", (v, a) => f("(poly %s -> (%s, %s))", v, v, a))
      | 5 =>
        bind("rec", (v, a) => f("(rec %s -> (+ N + C(%s, %s)))", v, a, v))
      | 6 =>
        let (left, right) =
          oneof_list(
            [
              ("Ign(Int, %s)", "Ign(String, %s)"),
              ("Ign((Int, Int), %s)", "Ign((x=Int, Int), %s)"),
              ("First(%s, Int)", "First(%s, String)"),
              ("Curried(Int)(%s)", "Curried(String)(%s)"),
            ],
            rs,
          );
        let put = (s, t) =>
          String.substr_replace_all(s, ~pattern="%s", ~with_=t);
        wrap("phantom", put(left), put(right));
      | 7 => both("application", f("Box(%s)"))
      /* The final choice puts parentheses around the disagreement. */
      | _ => both("parens", f("(%s)"))
      };
    };
  };
  rs => {
    let (ana, ann, kind) = shape([], int_range(1, 3, rs), rs);
    let pattern = bool(rs);
    let source =
      "type Box(t) = (v=t) in type Ign(a, b) = b in type First(a, b) = a in type Curried(a) = abs b -> b in "
      ++ (
        pattern
          ? f("let (p : %s) : %s = ? in p", ann, ana)
          : f("let p : %s = (? : %s) in p", ana, ann)
      );
    (source, kind, pattern);
  };
};

/* Only the changed Bool leaf has an error, and its expected type is
   inconsistent with Bool and uses names in scope at that leaf. */
let misfit_marks_the_changed_leaf = src => {
  let bool_leaf = ty =>
    switch (Typ.written_term(ty)) {
    | Atom(Bool) => true
    | _ => false
    };
  let info =
    statics_unchecked(Test_Statics_ParameterizedTypes.parse_menhir_exp(src));
  switch (marked(info)) {
  | [
      InfoTyp({
        user_term,
        ctx,
        marks: [ExpectationMismatch({ ana, syn, _ })],
        _,
      }),
    ] =>
    bool_leaf(user_term)
    && bool_leaf(syn)
    && !Typ.is_consistent(ctx, ana, syn)
    && List.for_all(Typ.free_vars(ana), ~f=v =>
         Option.is_some(Ctx.lookup_tvar(ctx, v))
       )
  /* Missing, extra and misplaced marks all violate the same law. */
  | _ =>
    QCheck.Test.fail_reportf(
      "expected one mismatch at Bool, got %s",
      String.concat(~sep=", ", messages(info)),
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
      "phantom",
      "application",
      "parens",
      "expression",
      "pattern",
    ]);
  QuickAndSlow.law(
    ~quick=16,
    ~count=1000,
    ~aims,
    "only the changed leaf of an annotation has a mismatch",
    QCheck.make(~print=((src, _, _)) => src, misfit_case),
    ((src, kind, pattern)) => {
      count(kind);
      count(pattern ? "pattern" : "expression");
      misfit_marks_the_changed_leaf(src);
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

/* What is no path in a call leaves the errors of the rest of the call, and has
   its own beside those of its parts. */
let broken_calls = {
  let not_bound = x => Mark.Free(x);
  let want_path = Mark.TypWantPath;
  let bad_token = x => Mark.BadToken(x);
  Alcotest.test_case(
    "An argument that is no path hides no other error of its call", `Quick, () =>
    List.iter(
      ~f=
        ((text, expected)) => {
          let marks = marks_of_type(parse_typ(text));
          Alcotest.(check(list(string)))(
            text,
            List.map(expected, ~f=Mark.show)
            |> List.sort(~compare=String.compare),
            Id.Map.data(marks)
            |> List.concat
            |> List.map(~f=Mark.show)
            |> List.sort(~compare=String.compare),
          );
        },
      [
        ("_(_).T", [bad_token("_"), want_path]),
        ("Nope(Int).T", [not_bound("Nope"), want_path]),
        ("Nope(M)(Int).T", [not_bound("Nope"), not_bound("M"), want_path]),
        ("Nope(Int)(M).T", [not_bound("Nope"), want_path, not_bound("M")]),
        (
          "Nope([^o^]).T",
          [not_bound("Nope"), bad_token("^o^"), want_path],
        ),
        ("?(Int -> ^o^).T", [bad_token("^o^"), want_path]),
        /* Such an argument is alone in what is wrong. */
        ("?(Int).T", [want_path]),
        ("?(?).T", []),
      ],
    )
  );
};

let tests = (
  "Statics.Marks",
  [broken_calls]
  @ type_marks
  @ token_marks
  @ signature_name_marks
  @ theorem_name_marks
  @ misfit_ascription_marks,
);
