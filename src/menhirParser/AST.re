open Sexplib.Std;

[@deriving (show({with_path: false}), sexp, qcheck, eq)]
type filter_action =
  | Pause
  | Debug
  | Hide
  | Eval;

[@deriving (show({with_path: false}), sexp, qcheck, eq)]
type op_bin_float =
  | Plus
  | Minus
  | Times
  | Power
  | Divide
  | LessThan
  | LessThanOrEqual
  | GreaterThan
  | GreaterThanOrEqual
  | Equals
  | NotEquals;

[@deriving (show({with_path: false}), sexp, qcheck, eq)]
type op_bin_bool =
  | And
  | Or;

[@deriving (show({with_path: false}), sexp, qcheck, eq)]
type op_bin_int =
  | Plus
  | Minus
  | Times
  | Power
  | Divide
  | LessThan
  | LessThanOrEqual
  | GreaterThan
  | GreaterThanOrEqual;

[@deriving (show({with_path: false}), sexp, qcheck, eq)]
type op_bin_string =
  | Concat;

[@deriving (show({with_path: false}), sexp, qcheck, eq)]
type op_bin_poly =
  | Equals
  | NotEquals;

[@deriving (show({with_path: false}), sexp, qcheck, eq)]
type bin_op =
  | IntOp(op_bin_int)
  | FloatOp(op_bin_float)
  | StringOp(op_bin_string)
  | BoolOp(op_bin_bool)
  | PolyOp(op_bin_poly);

[@deriving (show({with_path: false}), sexp, qcheck, eq)]
type op_un_int =
  | Minus;

[@deriving (show({with_path: false}), sexp, qcheck, eq)]
type op_un_bool =
  | Not;

[@deriving (show({with_path: false}), sexp, qcheck, eq)]
type op_un =
  | Int(op_un_int)
  | Bool(op_un_bool);

[@deriving (show({with_path: false}), sexp, qcheck, eq)]
type typ_provenance =
  | Internal
  | EmptyHole;

/* Mixed into the generators so the MakeTerm/Menhir equivalence tests
 * exercise the name alphabet rather than only ASCII.
 *
 * Constructors keep an ASCII-uppercase LEAD: ocamllex cannot test the case
 * of a multi-byte character, so `Ć…` lexes as an identifier there while the
 * editor calls it a constructor — a known divergence, not worth generating. */
let nonascii_name_chars = [
  "é",
  "ß",
  "λ",
  "日",
  "©" /* a symbol rather than a letter -- still a name */,
  "😀",
  /* man, ZWJ, woman, ZWJ, girl: one grapheme. Escaped so the invisible
     joiners, which are what this entry tests, can't be lost in an edit. */
  "\xf0\x9f\x91\xa8\xe2\x80\x8d\xf0\x9f\x91\xa9\xe2\x80\x8d\xf0\x9f\x91\xa7",
];

/* Usually empty, so most generated names stay ASCII and shrink well. */
let nonascii_name_suffix: QCheck.Gen.t(string) =
  QCheck.Gen.(
    frequency([(4, pure("")), (1, oneofl(nonascii_name_chars))])
  );

/* CONSTRUCTOR_IDENT: ['A'-'Z'] ['a'-'z' 'A'-'Z' '0'-'9' '_']* */
let gen_constructor_ident: QCheck.Gen.t(string) =
  QCheck.Gen.(
    let* leading = char_range('A', 'Z');
    let* tail = string_size(~gen=char_range('a', 'z'), int_range(1, 4));
    let+ suffix = nonascii_name_suffix;
    let ident = String.make(1, leading) ++ tail ++ suffix;
    /* every capitalized token Lexer.mll reserves; a collision lexes
       as a type keyword and fails the parse */
    let reserved = Language.Token.base_typs @ ["Unknown", "Internal"];
    if (List.mem(reserved, ident, ~equal=String.equal)) {
      "Keyword";
    } else {
      ident;
    }
  );

/**
 * Generates a random IDENT string. Used for IDENT in the lexer.
 *
 * @return A QCheck generator for Identifier.
 *
 * ['a'-'z' '_'] ['a'-'z' 'A'-'Z' '0'-'9' '_']*
 */
let gen_ident: QCheck.Gen.t(string) =
  // Currently there is an issue if the keyword is a prefix of another word.
  // `let ? = ina in ?`
  // Temporarily doing single char identifiers as a fix
  /* Non-ASCII names are single graphemes, so like the single-character
   * ASCII ones they cannot be a prefix of a keyword. */
  QCheck.Gen.(
    frequency([
      (4, string_size(~gen=char_range('a', 'z'), int_range(1, 1))),
      (1, oneofl(nonascii_name_chars)),
    ])
  );

/**
 * Generates a string literal for use in the program.
 * This generator produces strings that match the `string` pattern in the lexer.
 */
let gen_string_literal: QCheck.Gen.t(string) =
  // TODO This should be anything printable other than `"`
  QCheck.Gen.(
    let* ascii = string_small_of(char_range('a', 'z'));
    let+ extra = nonascii_name_suffix;
    ascii ++ extra
  );

/* Payload generators for the [@deriving qcheck] annotations below, which
 * derive generators covering every constructor of the grammar.
 *
 * String payloads stay lexically valid via [@gen ...]. List payloads are
 * overridden because the ppx default can reach ~10k elements and explode
 * recursive terms; they draw from a size budget (gen_ppx_list).
 * The [@gen ...] payloads use names internal to ppx_deriving_qcheck: `n`
 * (the fuel) and the derived `gen_<t>_sized`. If the ppx renames them, these
 * stop compiling. */

/* Names for the derived generators. At least half are one name and a sixth
 * a second (a fresh name can also be one of them), so binders and their uses
 * often meet; the rest are fresh. */
let gen_name = (~first, ~second, fresh: QCheck.Gen.t(string)) =>
  QCheck.Gen.(
    frequency([(3, pure(first)), (1, pure(second)), (2, fresh)])
  );

module Var = {
  let gen = gen_name(~first="x", ~second="y", gen_ident);
};

module Constructor = {
  let gen = gen_name(~first="A", ~second="B", gen_constructor_ident);
};

/* The same names as variables, so labels pun with them (`(x=x)`). */
module Label = {
  let gen = Var.gen;
};

/* LivelitName stores the lexeme including its leading caret, so the generated
 * name must match Lexer.livelit_ident: '^' ['a'-'z'] ['a'-'z' 'A'-'Z' '0'-'9' '_']*. */
let gen_ppx_livelit_ident: QCheck.Gen.t(string) =
  QCheck.Gen.map(name => "^" ++ name, Var.gen);

/* Round-trip tests canonicalize Nat/SInt → Int (same digits, no distinct
 * literal syntax). Crash PBTs should still see every atom kind. */
let gen_ppx_atom: QCheck.Gen.t(Language.Atom.t) =
  QCheck.Gen.(
    oneof([
      map(x => Language.Atom.Int(Bigint.of_int(x)), small_nat),
      map(x => Language.Atom.SInt(x), small_nat),
      map(x => Language.Atom.Nat(Bigint.of_int(x)), small_nat),
      map(x => Language.Atom.Float(x), QCheck.pos_float.gen),
      map(x => Language.Atom.Bool(x), bool),
      map(x => Language.Atom.String(x), gen_string_literal),
    ])
  );

/* DynamicErrorHole's payload must parse as an InvalidOperationError sexp:
 * Conversion.Exp.of_menhir_ast feeds it to t_of_sexp. */
let gen_ppx_error: QCheck.Gen.t(string) =
  QCheck.Gen.map(
    err =>
      Sexplib.Sexp.to_string(Language.InvalidOperationError.sexp_of_t(err)),
    QCheck.Gen.oneofl(Language.InvalidOperationError.all),
  );

/* Junk tokens MakeTerm classifies as Invalid: single operand-shaped tiles
 * that aren't a real form. Operator-shaped junk (`!!!`) molds as an infix
 * with holes instead. The lexer's invalid_face rule (added in #2884) reads
 * exactly this set as INVALID, so print→parse round-trips. */
let invalid_token_examples: list(string) = [
  "^o^",
  "^_^",
  "^w^",
  "o^o",
  "?_?",
  "$_$",
];

let gen_invalid_token: QCheck.Gen.t(string) =
  QCheck.Gen.oneof(List.map(~f=QCheck.Gen.pure, invalid_token_examples));

/* Size, separate from depth (proptest-style). The ppx's fuel `n` bounds
 * depth: it halves at each level, and the derived generator is built
 * eagerly, so it can't grow far. List-like positions (lists, tuples, case
 * rules, sum entries, module and signature items) instead draw from a size
 * budget: the most elements the whole generated term may have. A list takes
 * its length out of the budget and splits what is left among its elements,
 * so each element's own lists are bounded by its share. Consulted at
 * generation time, so it costs nothing to build;
 * suites set it per term (with_ppx_size, below). */
let default_ppx_size = 50;
let ppx_size_budget: ref(int) = ref(default_ppx_size);

/* Half the time a short list (at most 3); otherwise one as long as the
 * budget allows. */
let gen_ppx_list = (~min=0, gen: QCheck.Gen.t('a)): QCheck.Gen.t(list('a)) =>
  st => {
    let avail = ppx_size_budget^;
    let most = Stdlib.max(min, avail);
    let most =
      Stdlib.Random.State.int(st, 2) == 0
        ? most : Stdlib.min(most, Stdlib.max(min, 3));
    let len = min + Stdlib.Random.State.int(st, most - min + 1);
    let rest = Stdlib.max(0, avail - len);
    if (len == 0) {
      ppx_size_budget := rest;
      [];
    } else {
      /* Each element gets its share; what it leaves unused goes back. */
      let (left, xs) =
        QCheck.Gen.nat_split(~size=len, rest, st)
        |> Array.fold(
             ~f=
               ((left, xs), share) => {
                 ppx_size_budget := share;
                 let x = gen(st);
                 (left + ppx_size_budget^, [x, ...xs]);
               },
             ~init=(0, []),
           );
      ppx_size_budget := left;
      List.rev(xs);
    };
  };

/* Each generated term starts with a fresh size budget. */
let with_ppx_size = (size: int, gen: QCheck.Gen.t('a)): QCheck.Gen.t('a) =>
  st => {
    let prev = ppx_size_budget^;
    ppx_size_budget := size;
    switch (gen(st)) {
    | x =>
      ppx_size_budget := prev;
      x;
    | exception e =>
      ppx_size_budget := prev;
      raise(e);
    };
  };

/* Tuple fields: mostly plain, sometimes `lab=e` or `_=e`. */
let gen_tuple_fields =
    (
      ~labeled: (string, 'a) => 'a,
      ~unlabeled: 'a => 'a,
      gen: QCheck.Gen.t('a),
    )
    : QCheck.Gen.t(list('a)) =>
  QCheck.Gen.(
    gen_ppx_list(
      frequency([
        (3, gen),
        (
          1,
          {
            let* l = Label.gen
            and* x = gen;
            return(labeled(l, x));
          },
        ),
        (1, map(unlabeled, gen)),
      ]),
    )
  );

/* A TupLabel's left side must be a Label or ExplicitNonlabel — the only forms
 * that print and parse as `lab=…` / `_=…`. */
let gen_tup_label_lhs =
    (~label: string => 'a, ~nonlabel: 'a): QCheck.Gen.t('a) =>
  QCheck.Gen.(
    frequency([(3, map(label, Label.gen)), (1, pure(nonlabel))])
  );

[@deriving (show({with_path: false}), sexp, qcheck, eq)]
type tpat =
  | InvalidTPat([@gen gen_invalid_token] string)
  | EmptyHoleTPat
  /* Concave grout isn't generated: see `gen_exp_sized`. */
  | [@weight 0] BinHoleTPat(tpat, tpat) /* concave grout (the `⧖` marker) */
  | VarTPat([@gen Var.gen] string);

[@deriving (show({with_path: false}), sexp, qcheck, eq)]
type typ =
  | ParenTyp(typ)
  | IntType
  | SIntType
  | StringType
  | FloatType
  | BoolType
  | NatType
  | VoidType
  | SumTyp([@gen gen_ppx_list(~min=1, gen_sumterm_sized(n / 2))] sumtype)
  | UnknownType(typ_provenance)
  | TupleType(
      [@gen
        gen_tuple_fields(
          ~labeled=(l, t) => TupLabelType(LabelType(l), t),
          ~unlabeled=t => TupLabelType(ExplicitNonlabelType, t),
          gen_typ_sized(n / 2),
        )
      ]
      list(typ),
    )
  | ArrayType(typ)
  | ArrowType(typ, typ)
  /* Not generated, like `BinHoleTPat`. */
  | [@weight 0] BinHoleTyp(typ, typ) /* concave grout (the `⧖` marker) */
  | TypVar([@gen Var.gen] string)
  | InvalidTyp([@gen gen_invalid_token] string)
  | PolyType(tpat, typ)
  | RecType(tpat, typ)
  /* Not generated: a `proof_of` type quoting a term exposes term-level
     differences no other type can (an inserted cast re-read as an
     ascription turns `0` into `0.0` inside it).
     TODO: generate once proofs are separate from expressions (#2753). */
  | [@weight 0] ProofOfType(exp)
  /* Also injected as tuple fields via TupleType above. */
  | LabelType([@gen Label.gen] string)
  | ExplicitNonlabelType
  | TupLabelType(
      [@gen
        gen_tup_label_lhs(
          ~label=l => LabelType(l),
          ~nonlabel=ExplicitNonlabelType,
        )
      ] typ,
      typ,
    )
  | IndicationTyp(typ)
  | ProdProjection(typ, typ)
  | ProdExtension(typ, typ)
  | Sig([@gen gen_ppx_list(gen_sig_item_sized(n / 2))] list(sig_item))
and sumterm =
  | Variant([@gen Constructor.gen] string, option(typ))
  /* No distinct surface syntax — prints as the inner typ. Menhir classifies
     like MakeTerm: TypVar → Variant, anything else → BadEntry. */
  | BadEntry(typ)
and sumtype = list(sumterm)

and pat =
  | ParenPat(pat)
  | AscPat(pat, typ)
  | EmptyHolePat
  /* Not generated, like `BinHoleTPat`. */
  | [@weight 0] BinHolePat(pat, pat) /* concave grout (the `⧖` marker) */
  | WildPat
  | AtomPat([@gen gen_ppx_atom] Language.Atom.t)
  | VarPat([@gen Var.gen] string)
  /* Constructor type payloads are not printed. */
  | ConstructorPat([@gen Constructor.gen] string, option(option(typ)))
  | TuplePat(
      [@gen
        gen_tuple_fields(
          ~labeled=(l, p) => TupLabelPat(LabelPat(l), p),
          ~unlabeled=p => TupLabelPat(ExplicitNonlabelPat, p),
          gen_pat_sized(n / 2),
        )
      ]
      list(pat),
    )
  | ConsPat(pat, pat)
  | ListPat([@gen gen_ppx_list(gen_pat_sized(n / 2))] list(pat))
  | ApPat(pat, pat)
  | InvalidPat([@gen gen_invalid_token] string)
  /* Also injected as tuple fields via TuplePat above. */
  | TupLabelPat(
      [@gen
        gen_tup_label_lhs(
          ~label=l => LabelPat(l),
          ~nonlabel=ExplicitNonlabelPat,
        )
      ] pat,
      pat,
    )
  | LabelPat([@gen Label.gen] string)
  | IndicationPat(pat)
  | ExplicitNonlabelPat

and exp =
  | ParenExp(exp)
  | Atom([@gen gen_ppx_atom] Language.Atom.t)
  | Var([@gen Var.gen] string)
  | LivelitName([@gen gen_ppx_livelit_ident] string) /* lexeme with the leading caret */
  /* Constructor type payloads are not printed. */
  | Constructor([@gen Constructor.gen] string, option(option(typ)))
  | ListExp([@gen gen_ppx_list(gen_exp_sized(n / 2))] list(exp))
  | TupleExp(
      [@gen
        gen_tuple_fields(
          ~labeled=(l, e) => TupLabel(Label(l), e),
          ~unlabeled=e => TupLabel(ExplicitNonlabel, e),
          gen_exp_sized(n / 2),
        )
      ]
      list(exp),
    )
  | BinExp(exp, bin_op, exp)
  | UnOp(op_un, exp)
  | Let(pat, exp, exp)
  | Theorem(pat, exp, exp)
  /* Not generated, for the same reason as `ProofOfType`. */
  | [@weight 0] ProofObject(exp)
  /* Named funs print as plain `fun`. */
  | Fun(pat, exp, [@gen QCheck.Gen.option(Var.gen)] option(string))
  | ForallExp(pat, exp)
  | CaseExp(
      exp,
      [@gen
        gen_ppx_list(
          ~min=1,
          QCheck.Gen.pair(gen_pat_sized(n / 2), gen_exp_sized(n / 2)),
        )
      ]
      list((pat, exp)),
    )
  | Label([@gen Label.gen] string)
  /* Prints as `_`. */
  | ExplicitNonlabel
  /* Also injected as tuple fields via TupleExp above. */
  | TupLabel(
      [@gen
        gen_tup_label_lhs(~label=l => Label(l), ~nonlabel=ExplicitNonlabel)
      ] exp,
      exp,
    )
  | Dot(exp, exp)
  | ApExp(exp, exp)
  | PipelineExp(exp, exp) /* e1 |> e2 == Ap(Reverse, e2, e1) */
  | FixF(pat, exp)
  | Asc(exp, typ)
  | EmptyHole
  /* Not generated, like `BinHoleTPat`. */
  | [@weight 0] BinHole(exp, exp) /* concave grout: an operator hole (the `⧖` marker) */
  | Filter(filter_action, exp, exp)
  /* Prints as a bare name. */
  | BuiltinFun([@gen Var.gen] string)
  | Undefined
  | Seq(exp, exp)
  | Test(exp)
  | HintedTest(exp, exp)
  | Deferral
  | TypFun(tpat, exp)
  | Cons(exp, exp)
  | ListConcat(exp, exp)
  | If(exp, exp, exp)
  | InvalidExp([@gen gen_invalid_token] string)
  | TypAp(exp, typ)
  /* Stripped on print. */
  | DynamicErrorHole(exp, [@gen gen_ppx_error] string)
  | TyAlias(tpat, typ, exp)
  | Use(typ, exp)
  | IndicationExp(exp)
  | TupleExtension(exp, exp)
  | Module([@gen gen_ppx_list(gen_mod_item_sized(n / 2))] list(mod_item))
  /* NB: the parser reads only `_` as an InvalidMPat, so a module binder
     drawn from gen_invalid_token (e.g. `^o^`) is a Menhir grammar gap until
     A1 adds the INVALID token. */
  | ModuleExp(mpat, exp, exp)

and mod_item =
  | ModItemLet(pat, exp)
  | ModItemType(tpat, typ)
  | ModItemExp(exp)
  | ModItemModule(mpat, exp)

/* A module binder, MakeTerm's MPat sort. */
and mpat =
  | InvalidMPat([@gen gen_invalid_token] string)
  | EmptyHoleMPat
  | VarMPat([@gen QCheck.Gen.oneof([Var.gen, Constructor.gen])] string)
  | AscMPat(mpat, typ)

and sig_item =
  | SigItemLet(pat)
  | SigItemType(tpat, typ);

/* The derived generators build their whole frequency tree before the first
 * draw, about positions^levels closures. Fuel halves at each level, so fuel
 * 5 is three levels (5, 2, 1) and takes about 0.5 GB; 8 adds a fourth and
 * runs out of memory. So the fuel is fixed, and each tree is built once, on
 * first use. */
let full_fuel = 5;
let gen_typ_full: (~size: int=?, unit) => QCheck.Gen.t(typ) = {
  let tree = lazy(gen_typ_sized(full_fuel));
  (~size=default_ppx_size, ()) =>
    with_ppx_size(size, st => Lazy.force(tree, st));
};
let gen_exp_full: (~size: int=?, unit) => QCheck.Gen.t(exp) = {
  let tree = lazy(gen_exp_sized(full_fuel));
  (~size=default_ppx_size, ()) =>
    with_ppx_size(size, st => Lazy.force(tree, st));
};

/* The ppx also derives gen_<t> and arb_<t>, which take their fuel from
 * QCheck's size and so run out of memory on the first draw. Shadow them so
 * nothing calls them by accident: use arb_exp_full and arb_typ_full. */
let gen_typ = ();
let gen_sumterm = ();
let gen_sumtype = ();
let gen_pat = ();
let gen_exp = ();
let gen_mod_item = ();
let gen_sig_item = ();
let arb_tpat = ();
let arb_sumterm = ();
let arb_sumtype = ();
let arb_pat = ();
let arb_mod_item = ();
let arb_sig_item = ();

/* Shrinks a string by dropping whole grapheme clusters, so a shrink never
   splits what a user sees as one character (an emoji ZWJ sequence, say). */
let shrink_string_literal: QCheck.Shrink.t(string) =
  s =>
    QCheck.Iter.map(
      String.concat,
      QCheck.Shrink.list(Util.Unicode.to_list(s)),
    );

/* A generated name is a single character (see gen_ident), so the one shrink
   worth trying is the plainest valid name. */
let shrink_ident: QCheck.Shrink.t(string) =
  x => String.equal(x, "x") ? QCheck.Iter.empty : QCheck.Iter.return("x");

let pat_typ_opt = (p: pat): option(typ) =>
  switch (p) {
  | AscPat(_, t) => Some(t)
  | _ => None
  };

let rec shrink_exp: QCheck.Shrink.t(exp) =
  QCheck.(
    (exp: exp) =>
      Iter.(
        switch (exp) {
        | ParenExp(e) => return(e)
        | Atom(a) =>
          return(TupleExp([]))
          <+> (
            switch (a) {
            | Int(i) =>
              switch (Bigint.to_int(i)) {
              | Some(i) =>
                Shrink.int(i)
                >|= ((i: int) => Atom(Int(Bigint.of_int(i))))
              | None => Iter.empty
              }
            | String(s) =>
              shrink_string_literal(s) >|= ((s: string) => Atom(String(s)))
            | Bool(b) => Shrink.bool(b) >|= ((b: bool) => Atom(Bool(b)))
            | Nat(n) =>
              if (Bigint.(<)(n, Bigint.of_int(2))) {
                Iter.empty;
              } else {
                return(Atom(Nat(Bigint.(/)(n, Bigint.of_int(2)))));
              }
            | SInt(i) => Shrink.int(i) >|= ((i: int) => Atom(SInt(i)))
            | _ => Iter.empty
            }
          )
        | Var(x) =>
          return(TupleExp([]))
          <+> (shrink_ident(x) >|= ((x: string) => Var(x)))
        | Constructor(_, _) => return(TupleExp([])) // Constructor ident format is preserved; only allow collapse to unit
        | ListExp(l) =>
          let* shrunk = Shrink.list(l, ~shrink=shrink_exp);
          switch (shrunk) {
          | [x] => return(ListExp(shrunk)) <+> Iter.return(x)
          | _ => return(ListExp(shrunk))
          };
        | TupleExp(l) =>
          if (List.length(l) <= 1) {
            Iter.empty;
          } else {
            let* shrunk = Shrink.list(l, ~shrink=shrink_exp);
            switch (shrunk) {
            | [] => Iter.return(TupleExp([]))
            | [x] =>
              switch (x) {
              | TupLabel(_, _) => Iter.return(TupleExp(shrunk))
              | _ => Iter.return(x)
              }
            | _ => return(TupleExp(shrunk))
            };
          }
        | BinExp(e1, op, e2) =>
          {
            of_list([e1, e2]);
          }
          <+> {
            shrink_exp(e1) >|= (e1 => BinExp(e1, op, e2));
          }
          <+> {
            shrink_exp(e2) >|= (e2 => BinExp(e1, op, e2));
          }
        | UnOp(op, e) =>
          return(e)
          <+> {
            let* shrunk = shrink_exp(e);
            return(UnOp(op, shrunk));
          }
        | Let(p, e1, e2) =>
          of_list([e1, e2])
          <+> (
            switch (pat_typ_opt(p)) {
            | Some(t) => of_list([Asc(e1, t), Asc(e2, t)])
            | None => Iter.empty
            }
          )
          <+> {
            let* shrunk = shrink_exp(e1);
            return(Let(p, shrunk, e2));
          }
          <+> {
            let* shrunk = shrink_exp(e2);
            return(Let(p, e1, shrunk));
          }
          <+> {
            let* shrunk = shrink_pat(p);
            return(Let(shrunk, e1, e2));
          }
        | Theorem(p, e1, e2) =>
          of_list([e1, e2])
          <+> (
            switch (pat_typ_opt(p)) {
            | Some(t) => of_list([Asc(e1, t), Asc(e2, t)])
            | None => Iter.empty
            }
          )
          <+> {
            let* shrunk = shrink_exp(e1);
            return(Theorem(p, shrunk, e2));
          }
          <+> {
            let* shrunk = shrink_exp(e2);
            return(Theorem(p, e1, shrunk));
          }
          <+> {
            let* shrunk = shrink_pat(p);
            return(Theorem(shrunk, e1, e2));
          }
        | ProofObject(t) =>
          let* shrunk = shrink_exp(t);
          return(ProofObject(shrunk));
        | ForallExp(pat, e) =>
          return(e)
          <+> (
            switch (pat_typ_opt(pat)) {
            | Some(t) => return(Asc(e, t))
            | None => Iter.empty
            }
          )
          <+> {
            let* shrunk = shrink_exp(e);
            return(ForallExp(pat, shrunk));
          }
          <+> {
            let* shrunk = shrink_pat(pat);
            return(ForallExp(shrunk, e));
          }
        | Fun(p, e, name) =>
          return(e)
          <+> (
            switch (pat_typ_opt(p)) {
            | Some(t) => return(Asc(e, t))
            | None => Iter.empty
            }
          )
          <+> {
            let* shrunk = shrink_exp(e);
            return(Fun(p, shrunk, name): exp);
          }
          <+> {
            let* shrunk = shrink_pat(p);
            return(Fun(shrunk, e, name): exp);
          }
        | CaseExp(e, cases) =>
          {
            return(e);
          }
          <+> {
            let* shrunk = shrink_exp(e);
            return(CaseExp(shrunk, cases));
          }
          <+> {
            let shrink_case: QCheck.Shrink.t((pat, exp)) =
              QCheck.(
                (
                  ((pat, exp)) =>
                    Iter.(
                      {
                        let* pat = shrink_pat(pat);
                        return((pat, exp));
                      }
                      <+> {
                        let* exp = shrink_exp(exp);
                        return((pat, exp));
                      }
                    )
                )
              );
            let* shrunk = Shrink.list(cases, ~shrink=shrink_case);
            return(CaseExp(e, shrunk));
          }
        | Label(l) => shrink_ident(l) >|= ((l: string) => Label(l))
        | ExplicitNonlabel => Iter.empty
        | TupLabel(e1, e2) =>
          {
            return(
              e2 // e1 is a label
            );
          }
          <+> {
            let* shrunk = shrink_exp(e1);
            return(TupLabel(shrunk, e2));
          }
          <+> {
            let* shrunk = shrink_exp(e2);
            return(TupLabel(e1, shrunk));
          }
        | Dot(e1, e2) =>
          {
            return(
              e1 // e2 is a label
            );
          }
          <+> {
            let* shrunk = shrink_exp(e1);
            return(Dot(shrunk, e2));
          }
          <+> {
            let* shrunk = shrink_exp(e2);
            return(Dot(e1, shrunk));
          }
        | ApExp(e1, e2) =>
          {
            of_list([e1, e2]);
          }
          <+> {
            let* shrunk = shrink_exp(e1);
            return(ApExp(shrunk, e2));
          }
          <+> {
            let* shrunk = shrink_exp(e2);
            return(ApExp(e1, shrunk));
          }
        | PipelineExp(e1, e2) =>
          {
            of_list([e1, e2]);
          }
          <+> {
            let* shrunk = shrink_exp(e1);
            return(PipelineExp(shrunk, e2));
          }
          <+> {
            let* shrunk = shrink_exp(e2);
            return(PipelineExp(e1, shrunk));
          }
        | TypAp(e, t) =>
          {
            return(e);
          }
          <+> {
            let* shrunk = shrink_exp(e);
            return(TypAp(shrunk, t));
          }
          <+> {
            let* shrunk = shrink_typ(t);
            return(TypAp(e, shrunk));
          }
        | FixF(p, e) =>
          return(e)
          <+> (
            switch (pat_typ_opt(p)) {
            | Some(t) => return(Asc(e, t))
            | None => Iter.empty
            }
          )
          <+> {
            let* shrunk = shrink_exp(e);
            return(FixF(p, shrunk));
          }
          <+> {
            let* shrunk = shrink_pat(p);
            return(FixF(shrunk, e));
          }
        | Asc(e, t) =>
          return(e)
          <+> {
            let* shrunk = shrink_exp(e);
            return(Asc(shrunk, t));
          }
          <+> {
            let* shrunk = shrink_typ(t);
            return(Asc(e, shrunk));
          }
        | Filter(fa, e1, e2) =>
          {
            of_list([e1, e2]);
          }
          <+> {
            let* shrunk = shrink_exp(e1);
            return(Filter(fa, shrunk, e2));
          }
          <+> {
            let* shrunk = shrink_exp(e2);
            return(Filter(fa, e1, shrunk));
          }
        | Seq(e1, e2) =>
          {
            of_list([e1, e2]);
          }
          <+> {
            let* shrunk = shrink_exp(e1);
            return(Seq(shrunk, e2));
          }
          <+> {
            let* shrunk = shrink_exp(e2);
            return(Seq(e1, shrunk));
          }
        | Test(e) =>
          return(e)
          <+> {
            let* shrunk = shrink_exp(e);
            return(Test(shrunk));
          }
        | HintedTest(e1, e2) =>
          {
            of_list([e1, e2]);
          }
          <+> {
            let* shrunk = shrink_exp(e1);
            return(HintedTest(shrunk, e2));
          }
          <+> {
            let* shrunk = shrink_exp(e2);
            return(HintedTest(e1, shrunk));
          }
        | Deferral => Iter.empty
        | TypFun(tpat, e) =>
          return(e)
          <+> {
            let* shrunk = shrink_exp(e);
            return(TypFun(tpat, shrunk));
          } // Not worth shrinking tpat
        | Cons(e1, e2) =>
          {
            of_list([e1, e2]);
          }
          <+> {
            let* shrunk = shrink_exp(e1);
            return(Cons(shrunk, e2));
          }
          <+> {
            let* shrunk = shrink_exp(e2);
            return(Cons(e1, shrunk));
          }
        | TupleExtension(e1, e2) =>
          {
            of_list([e1, e2]);
          }
          <+> {
            let* shrunk = shrink_exp(e1);
            return(TupleExtension(shrunk, e2));
          }
          <+> {
            let* shrunk = shrink_exp(e2);
            return(TupleExtension(e1, shrunk));
          }
        | ListConcat(e1, e2) =>
          {
            of_list([e1, e2]);
          }
          <+> {
            let* shrunk = shrink_exp(e1);
            return(ListConcat(shrunk, e2));
          }
          <+> {
            let* shrunk = shrink_exp(e2);
            return(ListConcat(e1, shrunk));
          }
        | DynamicErrorHole(e, s) =>
          return(e)
          <+> {
            let* shrunk = shrink_exp(e);
            return(DynamicErrorHole(shrunk, s));
          }
        | TyAlias(tpat, t, e) =>
          return(e)
          <+> {
            let* shrunk = shrink_exp(e);
            return(TyAlias(tpat, t, shrunk));
          }
          <+> {
            let* shrunk = shrink_typ(t);
            return(TyAlias(tpat, shrunk, e));
          }
        | Use(t, e) =>
          return(e)
          <+> {
            let* shrunk = shrink_exp(e);
            return(Use(t, shrunk));
          }
          <+> {
            let* shrunk = shrink_typ(t);
            return(Use(shrunk, e));
          }
        | If(e1, e2, e3) =>
          {
            of_list([e1, e2, e3]);
          }
          <+> {
            let* shrunk = shrink_exp(e1);
            return(If(shrunk, e2, e3));
          }
          <+> {
            let* shrunk = shrink_exp(e2);
            return(If(e1, shrunk, e3));
          }
          <+> {
            let* shrunk = shrink_exp(e3);
            return(If(e1, e2, shrunk));
          }
        | ModuleExp(mp, e1, e2) =>
          of_list([e1, e2])
          <+> {
            let* shrunk = shrink_exp(e1);
            return(ModuleExp(mp, shrunk, e2));
          }
          <+> {
            let* shrunk = shrink_exp(e2);
            return(ModuleExp(mp, e1, shrunk));
          }
          <+> {
            let* shrunk = shrink_mpat(mp);
            return(ModuleExp(shrunk, e1, e2));
          }
        | IndicationExp(_)
        | EmptyHole
        | BuiltinFun(_)
        | Undefined
        | InvalidExp(_)
        | LivelitName(_)
        | BinHole(_) /* not generated; see gen_exp_sized */
        | Module(_) => Iter.empty
        }
      )
  )
and shrink_pat: QCheck.Shrink.t(pat) =
  QCheck.(
    (pat: pat) =>
      Iter.(
        switch (pat) {
        | ParenPat(p) => return(p)
        | AtomPat(a) =>
          return(WildPat)
          <+> (
            switch (a) {
            | Int(i) =>
              switch (Bigint.to_int(i)) {
              | Some(i) =>
                Shrink.int(i)
                >|= ((i: int) => AtomPat(Int(Bigint.of_int(i))))
              | None => Iter.empty
              }
            | String(s) =>
              shrink_string_literal(s)
              >|= ((s: string) => AtomPat(String(s)))
            | Bool(b) => Shrink.bool(b) >|= ((b: bool) => AtomPat(Bool(b)))
            | Nat(n) =>
              if (Bigint.(<)(n, Bigint.of_int(2))) {
                Iter.empty;
              } else {
                return(AtomPat(Nat(Bigint.(/)(n, Bigint.of_int(2)))));
              }
            | SInt(i) => Shrink.int(i) >|= ((i: int) => AtomPat(SInt(i)))
            | _ => Iter.empty
            }
          )
        | VarPat(x) =>
          return(WildPat)
          <+> (shrink_ident(x) >|= ((x: string) => VarPat(x)))
        | ConstructorPat(_) => return(WildPat) // Constructor ident format is preserved; only allow collapse to wild
        | ListPat(l) =>
          let* shrunk = Shrink.list(l, ~shrink=shrink_pat);
          switch (shrunk) {
          | [x] => return(ListPat(shrunk)) <+> Iter.return(x)
          | _ => return(ListPat(shrunk))
          };
        | AscPat(p, t) =>
          return(p)
          <+> {
            let* shrunk = shrink_pat(p);
            return(AscPat(shrunk, t));
          }
          <+> {
            let* shrunk = shrink_typ(t);
            return(AscPat(p, shrunk));
          }
        | ApPat(p1, p2) =>
          {
            of_list([p1, p2]);
          }
          <+> {
            let* shrunk = shrink_pat(p1);
            return(ApPat(shrunk, p2));
          }
          <+> {
            let* shrunk = shrink_pat(p2);
            return(ApPat(p1, shrunk));
          }
        | TuplePat(l) =>
          let* shrunk = Shrink.list(l, ~shrink=shrink_pat);
          switch (shrunk) {
          | [] => Iter.return(TuplePat([]))
          | [x] => Iter.return(x)
          | _ => return(TuplePat(shrunk))
          };
        | ConsPat(p1, p2) =>
          {
            of_list([p1, p2]);
          }
          <+> {
            let* shrunk = shrink_pat(p1);
            return(ConsPat(shrunk, p2));
          }
          <+> {
            let* shrunk = shrink_pat(p2);
            return(ConsPat(p1, shrunk));
          }
        | TupLabelPat(p1, p2) =>
          {
            return(
              p2 // p1 is a label
            );
          }
          <+> {
            let* shrunk = shrink_pat(p1);
            return(TupLabelPat(shrunk, p2));
          }
          <+> {
            let* shrunk = shrink_pat(p2);
            return(TupLabelPat(p1, shrunk));
          }
        | LabelPat(l) => shrink_ident(l) >|= ((l: string) => LabelPat(l))
        | ExplicitNonlabelPat
        | InvalidPat(_)
        | IndicationPat(_)
        | WildPat
        | BinHolePat(_) /* not generated; see gen_exp_sized */
        | EmptyHolePat => Iter.empty
        }
      )
  )
and shrink_mpat: QCheck.Shrink.t(mpat) =
  QCheck.(
    (mp: mpat) =>
      Iter.(
        switch (mp) {
        | VarMPat(x) => shrink_ident(x) >|= ((x: string) => VarMPat(x))
        | AscMPat(mp, t) =>
          return(mp)
          <+> {
            let* shrunk = shrink_mpat(mp);
            return(AscMPat(shrunk, t));
          }
          <+> {
            let* shrunk = shrink_typ(t);
            return(AscMPat(mp, shrunk));
          }
        | InvalidMPat(_)
        | EmptyHoleMPat => Iter.empty
        }
      )
  )
and shrink_typ: QCheck.Shrink.t(typ) =
  QCheck.(
    (typ: typ) =>
      Iter.(
        switch (typ) {
        | ParenTyp(t) => return(t)
        | SumTyp(l) =>
          let payloads =
            List.filter_map(
              ~f=
                fun
                | Variant(_, Some(t)) => Some(t)
                | BadEntry(t) => Some(t)
                | Variant(_, None) => None,
              l,
            );
          let shrink_sumterm: QCheck.Shrink.t(sumterm) =
            QCheck.(
              (
                (sumterm: sumterm) =>
                  Iter.(
                    switch (sumterm) {
                    | Variant(_) => Iter.empty
                    | BadEntry(t) =>
                      let* shrunk = shrink_typ(t);
                      return(BadEntry(shrunk));
                    }
                  )
              )
            );
          of_list(payloads)
          <+> {
            let* shrunk = Shrink.list(l, ~shrink=shrink_sumterm);
            switch (shrunk) {
            | [] => Iter.empty
            | _ => return(SumTyp(shrunk))
            };
          };
        | TupleType(l) =>
          let* shrunk = Shrink.list(l, ~shrink=shrink_typ);
          switch (shrunk) {
          | [x] => Iter.return(x)
          | _ => return(TupleType(shrunk))
          };
        | ArrayType(t) =>
          return(t)
          <+> {
            let* shrunk = shrink_typ(t);
            return(ArrayType(shrunk));
          }
        | ArrowType(t1, t2) =>
          of_list([t1, t2])
          <+> {
            let* shrunk1 = shrink_typ(t1);
            return(ArrowType(shrunk1, t2));
          }
          <+> {
            let* shrunk2 = shrink_typ(t2);
            return(ArrowType(t1, shrunk2));
          }
        | TypVar(x) => shrink_ident(x) >|= ((x: string) => TypVar(x))
        | PolyType(tpat, t) =>
          return(t)
          <+> {
            let* shrunk = shrink_typ(t);
            return(PolyType(tpat, shrunk));
          }
        | RecType(tpat, t) =>
          return(t)
          <+> {
            let* shrunk = shrink_typ(t);
            return(RecType(tpat, shrunk));
          }
        | ExplicitNonlabelType => Iter.empty
        | ProofOfType(e) =>
          let* shrunk = shrink_exp(e);
          return(ProofOfType(shrunk));
        | LabelType(x) => shrink_ident(x) >|= ((x: string) => LabelType(x))
        | TupLabelType(t1, t2) =>
          return(t2)
          <+> {
            let* shrunk1 = shrink_typ(t1);
            return(TupLabelType(shrunk1, t2));
          }
          <+> {
            let* shrunk2 = shrink_typ(t2);
            return(TupLabelType(t1, shrunk2));
          }
        | ProdProjection(t1, t2) =>
          return(t1)
          <+> {
            let* shrunk1 = shrink_typ(t1);
            return(ProdProjection(shrunk1, t2));
          }
          <+> {
            let* shrunk2 = shrink_typ(t2);
            return(ProdProjection(t1, shrunk2));
          }
        | ProdExtension(t1, t2) =>
          return(t1)
          <+> {
            let* shrunk1 = shrink_typ(t1);
            return(ProdExtension(shrunk1, t2));
          }
          <+> {
            let* shrunk2 = shrink_typ(t2);
            return(ProdExtension(t1, shrunk2));
          }
        | IntType
        | SIntType
        | StringType
        | FloatType
        | BoolType
        | NatType => return(TupleType([]))
        | VoidType
        | IndicationTyp(_)
        | UnknownType(_)
        | InvalidTyp(_)
        | BinHoleTyp(_) /* not generated; see gen_exp_sized */
        | Sig(_) => Iter.empty
        }
      )
  );
/* Every constructor, to a fixed depth (see full_fuel). `size` is the most
   list-like elements the term may have (see gen_ppx_list). */
let arb_typ_full = (~size=?, ()) =>
  QCheck.make(~print=show_typ, ~shrink=shrink_typ, gen_typ_full(~size?, ()));
let arb_exp_full = (~size=?, ()) =>
  QCheck.make(~print=show_exp, ~shrink=shrink_exp, gen_exp_full(~size?, ()));
