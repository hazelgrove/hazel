open Language;
open Test_Statics_Prelude;
module K = Test_Statics_Kinds;
module G = IdTagged.FreshGrammar;

let coverage = names => {
  /* The reader need not produce an Invalid rule.
     Count those if produced, and require every other draw in a full run. */
  let aims =
    List.map(
      names,
      ~f=what => {
        let minimum =
          switch (what) {
          | "rules" => 0
          | _ => 1
          };
        QuickAndSlow.aim(~minimum, what);
      },
    );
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
  /* Keep R outside the field being selected. Inside that field it can
     hide the dependency on Z (known bug in Statics.Kinds). */
  let next: K.ty = QCheck.Gen.bool(rs) ? Var("R") : Entry(Var("R"), "b");
  let rec_entry: K.ty =
    Entry(
      Rec("R", Record([("b", Record([("c", own)])), ("e", next)])),
      "b",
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
      (["p"], Rec("R", Entry(applied, label))),
      ([], Entry(rec_entry, "c")),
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
  switch (QCheck.Gen.int_bound(10, rs)) {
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
    /* The wildcard is a valid pattern in a value binding but names
       no member of a signature. Its annotation can be any proper type. */
    let item = G.Sig.sig_let(G.Pat.asc(G.Pat.wild(), read(x)));
    ("missing name", Typ.fresh(Sig([item])));
  | 9 =>
    let (params, def) = own_entry(rs);
    ("own entry", read(Signature(TypeMember(params, None), def)));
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
  let marks = t =>
    collect_errors(statics_unchecked(G.Exp.asc(G.Exp.empty_hole(), t)));
  let show = t =>
    QCheck_Util.show_core_exp(G.Exp.asc(G.Exp.empty_hole(), t));
  let print = ((_, _, bad, inside)) =>
    show(bad) ++ " inside " ++ show(inside);
  QuickAndSlow.law(
    ~quick=64,
    ~count=1500,
    ~aims,
    "A wrong type keeps its marks at the same places",
    QCheck.make(~print, type_case),
    ((error, context, bad, inside)) => {
      count(error);
      count(context);
      let alone = marks(bad);
      let within = marks(inside);
      if (Id.Map.is_empty(alone)) {
        QCheck.Test.fail_report("the type alone has no mark");
      };
      /* Keeping the location alone would let a product error hide
         the unbound name in Nope.b. Check the marks themselves too. */
      Id.Map.iteri(
        alone,
        ~f=(~key, ~data) => {
          let found = Id.Map.find(within, key) |> Option.value(~default=[]);
          List.iter(data, ~f=mark =>
            if (!List.mem(found, mark, ~equal=equal_mark)) {
              QCheck.Test.fail_reportf("lost %s", Mark.show(mark));
            }
          );
        },
      );
      true;
    },
  );
};

/* Replace name tiles, then let MakeTerm read the edited segment.
   The reader decides when a token is a name, a wildcard, a deferral,
   part of a larger form, or invalid. */
let change = (token, e) => {
  Haz3lcore.(
    QCheck_Util.editable_segment(e)
    |> Segment.map_deep(
         List.map(
           ~f=
             fun
             | Piece.Tile({ form: Tok(name), _ } as t)
                 when Token.is_var(name) || Token.is_ctr(name) =>
               Piece.Tile({
                 ...t,
                 form: Tok(token),
               })
             /* Only a name is replaced. */
             | p => p,
         ),
         _,
       )
  );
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
        | TyAlias(_, { term: Sig(members), _ }, _) => members
        /* Only the alias that gen_item_exp_full makes holds a signature. */
        | _ => []
        },
      items,
    );
  let* token = oneof_list(tokens);
  /* A token for the item itself has no Menhir constructor. */
  let signature = {
    let+ (before, after) = pair(neighbor, neighbor);
    G.Exp.asc(
      G.Exp.empty_hole(),
      Typ.fresh(Sig(before @ [G.Sig.invalid(token), ...after])),
    );
  };
  let+ e =
    oneof_weighted([
      (6, items),
      (3, full),
      (1, signature),
      (1, return(G.Exp.module_([G.Mod.invalid(token)]))),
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
  | Rul({ term: Invalid(token), _ }) => Some(("rules", token))
  /* Derivations keep their errors apart from marks (DrvInfo). */
  | Drv(_)
  | Exp(_)
  | Pat(_)
  | Typ(_)
  | TPat(_)
  | MPat(_)
  | Mod(_)
  | Sig(_)
  | Label(_)
  | Rul(_)
  | Any () => None
  };

/* TPat.head_of needs a valid name. Here the syntax around the
   invalid token says whether it names the alias or a parameter. */
let is_alias_name = (terms, id) =>
  Id.Map.exists(terms, ~f=(any: Any.t) =>
    switch (any) {
    | Exp({ term: TyAlias(tp, _, _), _ })
    /* A module expression shares its id with the item wrapping it. */
    | Mod({ term: ModExp({ term: TyAlias(tp, _, _), _ }), _ })
    | Mod({ term: ModType(tp, _), _ })
    | Sig({ term: SigType(tp, _), _ }) =>
      let tp = TPat.unwrap_parens(tp);
      let name =
        switch (tp.term) {
        | Param(head, _) => TPat.unwrap_parens(head)
        /* Only a parameterized alias has a separate head. */
        | _ => tp
        };
      Id.equal(TPat.rep_id(name), id);
    /* Only a type declaration binds an alias. */
    | _ => false
    }
  );

/* Read the actual terms by id, independently of statics. Looking only
   through Info would miss any invalid term the checker skipped altogether.
   Count the items visited as well as the invalid terms. */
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
        "rules",
      ],
    );
  QuickAndSlow.law(
    ~quick=42,
    ~count=1500,
    ~aims,
    "Each token read as invalid has a mark of its own",
    QCheck.make(
      ~print=((_, seg)) => Printer.of_segment(~holes="?", seg),
      token_case,
    ),
    ((token, program)) => {
      count(token);
      let parsed =
        MakeTerm.from_zip_for_sem(Zipper.unzip(program), ~root=Exp);
      let marks = lazy(collect_errors(statics_unchecked(parsed.term)));
      Id.Map.iteri(
        parsed.terms,
        ~f=(~key, ~data) => {
          switch ((data: Any.t)) {
          | Mod(_) => count("module item")
          | Sig(_) => count("signature item")
          /* Only these two are counted by their sort. */
          | _ => ()
          };
          Option.iter(
            invalid(data),
            ~f=((sort, token)) => {
              count(sort);
              let found =
                Id.Map.find(Lazy.force(marks), key)
                |> Option.value(~default=[]);
              let expected: Mark.t =
                switch (data) {
                | TPat(_) =>
                  TPatNotAVar(
                    is_alias_name(parsed.terms, key)
                      ? NotCapitalized : NotAParameter,
                  )
                /* Every other sort must name the offending token. */
                | _ => BadToken(token)
                };
              if (!List.mem(found, expected, ~equal=equal_mark)) {
                QCheck.Test.fail_reportf(
                  "wrong or missing error for invalid %s %S",
                  sort,
                  token,
                );
              };
            },
          );
        },
      );
      true;
    },
  );
};

let tests = ("Statics.Marks", type_marks @ token_marks);
