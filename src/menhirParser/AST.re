open Sexplib.Std;

[@deriving (show({ with_path: false }), sexp, qcheck, eq)]
type filter_action =
  | Pause
  | Debug
  | Hide
  | Eval;

[@deriving (show({ with_path: false }), sexp, qcheck, eq)]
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

[@deriving (show({ with_path: false }), sexp, qcheck, eq)]
type op_bin_bool =
  | And
  | Or;

[@deriving (show({ with_path: false }), sexp, qcheck, eq)]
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

[@deriving (show({ with_path: false }), sexp, qcheck, eq)]
type op_bin_string =
  | Concat;

[@deriving (show({ with_path: false }), sexp, qcheck, eq)]
type op_bin_poly =
  | Equals
  | NotEquals;

[@deriving (show({ with_path: false }), sexp, qcheck, eq)]
type bin_op =
  | IntOp(op_bin_int)
  | FloatOp(op_bin_float)
  | StringOp(op_bin_string)
  | BoolOp(op_bin_bool)
  | PolyOp(op_bin_poly);

[@deriving (show({ with_path: false }), sexp, qcheck, eq)]
type op_un_int =
  | Minus;

[@deriving (show({ with_path: false }), sexp, qcheck, eq)]
type op_un_bool =
  | Not;

[@deriving (show({ with_path: false }), sexp, qcheck, eq)]
type op_un =
  | Int(op_un_int)
  | Bool(op_un_bool);

[@deriving (show({ with_path: false }), sexp, qcheck, eq)]
type typ_provenance =
  | Internal
  | EmptyHole;

/* A label as the parser reads it: a name, quoted or not, a `_`, a `?`, or a
   token of another sort (the `1` of `(1="hello")`), which reads as an invalid
   label */
type label_token =
  | LabelName(string)
  | NonLabel
  | LabelHole
  | IllSortedLabel(string);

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
    oneof_weighted([(4, pure("")), (1, oneof_list(nonascii_name_chars))])
  );

/* Repeat two short names so declarations and uses often meet, without
   the prelude already supplying a definition. B now names an HTML
   element, making even a lone B elaborate to the whole Html family. */
let (first_ctor, second_ctor) = ("A", "C");

/**
 * Generates a random CONSTRUCTOR_IDENT string. Used for CONSTRUCTOR_IDENT in the lexer.
 *
 * @return A QCheck generator for Constructor Identifier.
 *
 * ['A'-'Z'] ['a'-'z' 'A'-'Z' '0'-'9' '_']*
 */
// TODO handle full constructor ident including nums and '
let gen_constructor_ident: (~minimal_idents: bool) => QCheck.Gen.t(string) =
    (~minimal_idents) =>
  QCheck.Gen.(
    if (minimal_idents) {
      oneof([pure(first_ctor), pure(second_ctor)]);
    } else {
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
      };
    }
  );

/**
 * Generates a random IDENT string. Used for IDENT in the lexer.
 *
 * @return A QCheck generator for Identifier.
 *
 * ['a'-'z' '_'] ['a'-'z' 'A'-'Z' '0'-'9' '_']*
 */
let gen_ident: (~minimal_idents: bool) => QCheck.Gen.t(string) =
    (~minimal_idents) =>
  // Currently there is an issue if the keyword is a prefix of another word.
  // `let ? = ina in ?`
  // Temporarily doing single char identifiers as a fix
  QCheck.Gen.(
    if (minimal_idents) {
      oneof([pure("x"), pure("y")]);
    } else {
      /* Non-ASCII names are single graphemes, so like the single-character
       * ASCII ones they cannot be a prefix of a keyword. */
      oneof_weighted([
        (4, string_size(~gen=char_range('a', 'z'), int_range(1, 1))),
        (1, oneof_list(nonascii_name_chars)),
      ]);
    }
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

/* A float a literal can write. `float_pos` draws raw bits, so one in some 2000
 * is nan or infinite, which have no literal: `nan` is a builtin variable. */
let gen_float_literal: QCheck.Gen.t(float) =
  QCheck.Gen.map(x => Float.is_finite(x) ? x : 0., QCheck.float_pos.gen);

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
    oneof_weighted([(3, pure(first)), (1, pure(second)), (2, fresh)])
  );

module Var = {
  let gen =
    gen_name(~first="x", ~second="y", gen_ident(~minimal_idents=false));
};

module Constructor = {
  let gen =
    gen_name(
      ~first=first_ctor,
      ~second=second_ctor,
      gen_constructor_ident(~minimal_idents=false),
    );
};

/* Names that only backticks make a label: with a space, a keyword, a number, an
   operator, a constructor's, a quotation mark, and none at all. */
let quoted_names = ["a b", "let", "1", "a-b", "A", "a\"b", ""];

/* Mostly the same names as variables, so labels pun with them (`(x=x)`). */
let gen_label_name = (gen_name: QCheck.Gen.t(string)): QCheck.Gen.t(string) =>
  QCheck.Gen.(
    oneof_weighted([(9, gen_name), (1, oneof_list(quoted_names))])
  );

module Label = {
  let gen = gen_label_name(Var.gen);
};

/* LivelitName stores the lexeme including its leading caret. The lexer's
 * livelit_ident allows after the caret any variable name without a `'`, and
 * Var.gen makes none with one. */
let gen_ppx_livelit_ident: QCheck.Gen.t(string) =
  QCheck.Gen.map(name => "^" ++ name, Var.gen);

/* Round-trip tests canonicalize Nat/SInt → Int (same digits, no distinct
 * literal syntax). Crash PBTs should still see every atom kind. */
let gen_ppx_atom: QCheck.Gen.t(Language.Atom.t) =
  QCheck.Gen.(
    oneof([
      map(x => Language.Atom.Int(Bigint.of_int(x)), nat_small),
      map(x => Language.Atom.SInt(x), nat_small),
      map(x => Language.Atom.Nat(Bigint.of_int(x)), nat_small),
      map(x => Language.Atom.Float(x), gen_float_literal),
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
    QCheck.Gen.oneof_list(Language.InvalidOperationError.all),
  );

/* Junk tokens MakeTerm classifies as Invalid: single operand-shaped tiles
 * that aren't a real form. Operator-shaped junk (`===`) molds as an infix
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
  QCheck.Gen.oneof_list(invalid_token_examples);

/* Size, separate from depth (proptest-style). The ppx's fuel `n` bounds
 * depth: it halves at each level, and the derived generator is built
 * eagerly, so it can't grow far. List-like positions (lists, tuples, case
 * rules, sum entries, module and signature items, type parameters and
 * arguments) instead draw from a size budget: how many elements the whole
 * generated term may have, not counting the one or two that some forms, such
 * as a sum type or a `case`, need even when the budget is used up.
 * A list takes its length out of the budget and splits what is left among
 * its elements, so each element's own lists are bounded by its share.
 * Consulted at generation time, so it costs nothing to build. Each draw of a
 * full generator starts with a budget of its own (with_ppx_size, below). */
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

/* Tuple fields: mostly plain, sometimes `lab=e`, `_=e` or `?=e`. */
let gen_tuple_fields =
    (
      ~labeled: (string, 'a) => 'a,
      ~unlabeled: 'a => 'a,
      ~unnamed: 'a => 'a,
      gen: QCheck.Gen.t('a),
    )
    : QCheck.Gen.t(list('a)) =>
  QCheck.Gen.(
    gen_ppx_list(
      oneof_weighted([
        (6, gen),
        (
          3,
          {
            let* l = Label.gen
            and* x = gen;
            return(labeled(l, x));
          },
        ),
        (2, map(unlabeled, gen)),
        (1, map(unnamed, gen)),
      ]),
    )
  );

/* A TupLabel's left side must be a Label, ExplicitNonlabel or a hole — the only
 * forms that print and parse as `lab=…` / `_=…` / `?=…`. */
let gen_tup_label_lhs =
    (~label: string => 'a, ~nonlabel: 'a, ~hole: 'a): QCheck.Gen.t('a) =>
  QCheck.Gen.(
    oneof_weighted([
      (6, map(label, Label.gen)),
      (2, pure(nonlabel)),
      (1, pure(hole)),
    ])
  );

/* The argument of `T(…)` or `e@<…>`: one type, or several in a [group], the
 * `TypTuple` that has no syntax anywhere else. */
let gen_typ_args =
    (~group: list('a) => 'a, gen: QCheck.Gen.t('a)): QCheck.Gen.t('a) =>
  QCheck.Gen.(
    oneof_weighted([(2, gen), (1, map(group, gen_ppx_list(~min=2, gen)))])
  );

[@deriving (show({ with_path: false }), sexp, qcheck, eq)]
type tpat =
  | InvalidTPat([@gen gen_invalid_token] string)
  | EmptyHoleTPat
  /* Concave grout isn't generated: see `gen_exp_sized`. */
  | [@weight 0] BinHoleTPat(tpat, tpat) /* concave grout (the `⧖` marker) */
  | VarTPat([@gen Var.gen] string)
  /* These hold type patterns. gen_tpat and gen_ppx_binders, below, generate
     them. */
  | ParamTPat([@gen Var.gen] string, list(tpat))
  | NonrecTPat(tpat)
  | TupleTPat(list(tpat))
  | ParenTPat(tpat);

/* The ppx builds a generator for every payload before it looks at the
 * weights, and for a recursive type that is a whole tree. For a constructor
 * at [@weight 0] nothing ever draws from it, so don't build it.
 *
 * Here, that is fuel 0, the leaves. The derived gen_tpat would build a new
 * tree on every draw, to a depth taken from QCheck's size. The forms that hold
 * others are made of the leaves instead, once, and where they have a syntax:
 * a type pattern by itself is an alias's head or the binder of a `rec`, and
 * only the binder of a `poly`, an `abs` or a `typfun` can be a list. */
let gen_tpat = {
  open QCheck.Gen;
  let leaf = gen_tpat_sized(0);
  let paren = map(tp => ParenTPat(tp));
  let param = {
    let* head = oneof([Constructor.gen, Var.gen]);
    let+ params =
      gen_ppx_list(~min=1, oneof_weighted([(4, leaf), (1, paren(leaf))]));
    ParamTPat(head, params);
  };
  oneof_weighted([
    (4, leaf),
    (2, param),
    (1, paren(oneof([leaf, param]))),
  ]);
};
/* Keep the existing sample of the rest of the grammar (Test_Grammar).
   Draw this independent choice on a branch of the same stream. */
let sometimes = (change, gen, rs) => {
  let local = Stdlib.Random.State.split(Stdlib.Random.State.copy(rs));
  let x = gen(rs);
  QCheck.Gen.int_bound(4, local) == 0 ? change(x) : x;
};
let gen_alias_head = sometimes(tp => NonrecTPat(tp));
let gen_ppx_binders = {
  open QCheck.Gen;
  let binders = map(tps => TupleTPat(tps), gen_ppx_list(~min=2, gen_tpat));
  oneof_weighted([
    (4, gen_tpat),
    (2, binders),
    (1, map(tp => ParenTPat(tp), binders)),
  ]);
};
/* And below, this for each payload. */
let not_generated: 'a. QCheck.Gen.t('a) = _ =>
  failwith("AST.not_generated: drew a constructor at [@weight 0]");

[@deriving (show({ with_path: false }), sexp, qcheck, eq)]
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
          ~unnamed=t => TupLabelType(UnknownType(EmptyHole), t),
          gen_typ_sized(n / 2),
        )
      ]
      list(typ),
    )
  | ArrayType(typ)
  | ArrowType(typ, typ)
  /* These occur inside paths, never as standalone types. */
  | [@weight 0] PathLiteral([@gen not_generated] Language.Atom.t)
  | [@weight 0] PathInst([@gen not_generated] typ, [@gen not_generated] typ)
  | [@weight 0] PathAsc([@gen not_generated] typ, [@gen not_generated] typ)
  /* An argument can be deferred, `T(String, _)`. */
  | TypParamAp(
      typ,
      [@gen
        gen_typ_args(
          ~group=args => TypTuple(args),
          QCheck.Gen.(
            oneof_weighted([
              (4, gen_typ_sized(n / 2)),
              (1, pure(ExplicitNonlabelType)),
            ])
          ),
        )
      ] typ,
    )
  /* Only as arguments: see TypParamAp and TypAp. */
  | [@weight 0] TypTuple([@gen not_generated] list(typ))
  /* Not generated, like `BinHoleTPat`. */
  | [@weight 0] BinHoleTyp([@gen not_generated] typ, [@gen not_generated] typ) /* concave grout (the `⧖` marker) */
  | TypVar([@gen Var.gen] string)
  | InvalidTyp([@gen gen_invalid_token] string)
  | PolyType([@gen gen_ppx_binders] tpat, typ)
  | TypAbsType([@gen gen_ppx_binders] tpat, typ)
  | RecType(tpat, typ)
  /* Also injected as tuple fields via TupleType above. */
  | LabelType([@gen Label.gen] string)
  | ExplicitNonlabelType
  | TupLabelType(
      [@gen
        gen_tup_label_lhs(
          ~label=l => LabelType(l),
          ~nonlabel=ExplicitNonlabelType,
          ~hole=UnknownType(EmptyHole),
        )
      ] typ,
      typ,
    )
  | IndicationTyp(typ)
  | ModuleProjection(typ, typ)
  | ProdProjection(typ, typ)
  | ProdExtension(typ, typ)
  | Sig([@gen gen_ppx_list(gen_sig_item_sized(n / 2))] list(sig_item))
and sumterm =
  | Variant([@gen Constructor.gen] string, option(typ))
  /* No distinct surface syntax — prints as the inner typ. Menhir classifies
     like MakeTerm: a name alone or applied gives a Variant. */
  | BadEntry(typ)
and sumtype = list(sumterm)

and pat =
  | ParenPat(pat)
  | [@weight 8] AscPat(pat, typ)
  | EmptyHolePat
  /* Not generated, like `BinHoleTPat`. */
  | [@weight 0] BinHolePat([@gen not_generated] pat, [@gen not_generated] pat) /* concave grout (the `⧖` marker) */
  | WildPat
  | AtomPat([@gen gen_ppx_atom] Language.Atom.t)
  | VarPat([@gen Var.gen] string)
  /* No type, as in a program a user types: statics looks the name up only if
     there is none. */
  | ConstructorPat(
      [@gen Constructor.gen] string,
      [@gen QCheck.Gen.pure(None)] option(option(typ)),
    )
  | TuplePat(
      [@gen
        gen_tuple_fields(
          ~labeled=(l, p) => TupLabelPat(LabelPat(l), p),
          ~unlabeled=p => TupLabelPat(ExplicitNonlabelPat, p),
          ~unnamed=p => TupLabelPat(EmptyHolePat, p),
          gen_pat_sized(n / 2),
        )
      ]
      list(pat),
    )
  | ConsPat(pat, pat)
  | ListPat([@gen gen_ppx_list(gen_pat_sized(n / 2))] list(pat))
  | [@weight 0] QualifiedPat(
      [@gen not_generated] exp,
      [@gen not_generated] pat,
    )
  | ApPat(pat, pat)
  | TypeParamsPat(pat, [@gen gen_ppx_binders] tpat)
  | InvalidPat([@gen gen_invalid_token] string)
  /* Also injected as tuple fields via TuplePat above. */
  | TupLabelPat(
      [@gen
        gen_tup_label_lhs(
          ~label=l => LabelPat(l),
          ~nonlabel=ExplicitNonlabelPat,
          ~hole=EmptyHolePat,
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
  /* No type, as for `ConstructorPat`. A variable of the same name, such as a
     module, is found only this way. */
  | Constructor(
      [@gen Constructor.gen] string,
      [@gen QCheck.Gen.pure(None)] option(option(typ)),
    )
  | ListExp([@gen gen_ppx_list(gen_exp_sized(n / 2))] list(exp))
  | TupleExp(
      [@gen
        gen_tuple_fields(
          ~labeled=(l, e) => TupLabel(Label(l), e),
          ~unlabeled=e => TupLabel(ExplicitNonlabel, e),
          ~unnamed=e => TupLabel(EmptyHole, e),
          gen_exp_sized(n / 2),
        )
      ]
      list(exp),
    )
  /* A binary expression draws a family and then one of up to eleven
     operators. Give those choices room in shallow samples too. */
  | [@weight 9] BinExp(exp, bin_op, exp)
  | UnOp(op_un, exp)
  | Let(pat, exp, exp)
  | Theorem(pat, exp, exp)
  /* No name, as in a program a user types: `fun` has no syntax for one, and
     elaboration names a function after its `let` binder. */
  | Fun(pat, exp, [@gen QCheck.Gen.pure(None)] option(string))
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
        gen_tup_label_lhs(
          ~label=l => Label(l),
          ~nonlabel=ExplicitNonlabel,
          ~hole=EmptyHole,
        )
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
  | [@weight 0] BinHole([@gen not_generated] exp, [@gen not_generated] exp) /* concave grout: an operator hole (the `⧖` marker) */
  | Filter(filter_action, exp, exp)
  /* Prints as a bare name. */
  | BuiltinFun([@gen Var.gen] string)
  | Undefined
  | Seq(exp, exp)
  | Test(exp)
  | HintedTest(exp, exp)
  | Deferral
  | TypFun([@gen gen_ppx_binders] tpat, exp)
  | Cons(exp, exp)
  | ListConcat(exp, exp)
  | If(exp, exp, exp)
  | InvalidExp([@gen gen_invalid_token] string)
  | TypAp(
      exp,
      [@gen
        gen_typ_args(~group=args => TypTuple(args), gen_typ_sized(n / 2))
      ] typ,
    )
  /* Stripped on print. */
  | DynamicErrorHole(exp, [@gen gen_ppx_error] string)
  | TyAlias([@gen gen_alias_head(gen_tpat)] tpat, typ, exp)
  | Use(typ, exp)
  | IndicationExp(exp)
  | TupleExtension(exp, exp)
  | Module([@gen gen_ppx_list(gen_mod_item_sized(n / 2))] list(mod_item))
  | ModuleExp(mpat, exp, exp)

and mod_item =
  | ModItemLet(pat, exp)
  | ModItemType([@gen gen_alias_head(gen_tpat)] tpat, typ)
  | ModItemExp(exp)
  /* The annotation on a nested module needs both this and AscMPat. */
  | [@weight 4] ModItemModule(mpat, exp)

/* A module binder, MakeTerm's MPat sort. */
and mpat =
  | InvalidMPat([@gen gen_invalid_token] string)
  | EmptyHoleMPat
  | VarMPat([@gen QCheck.Gen.oneof([Var.gen, Constructor.gen])] string)
  | ArgumentsMPat(mpat, pat)
  | TypeParamsMPat(mpat, [@gen gen_ppx_binders] tpat)
  | [@weight 8] AscMPat(mpat, typ)

and sig_item =
  | SigItemHole
  | SigItemLet(pat)
  | SigItemType([@gen gen_alias_head(gen_tpat)] tpat, typ)
  | SigItemTypeAbstract(tpat)
  | SigItemModule(mpat);

let name_of_typ: typ => option(string) =
  fun
  | TypVar(name) => Some(name)
  | IntType => Some(Language.BaseAtom.atom_token(Int))
  | SIntType => Some(Language.BaseAtom.atom_token(SInt))
  | NatType => Some(Language.BaseAtom.atom_token(Nat))
  | FloatType => Some(Language.BaseAtom.atom_token(Float))
  | BoolType => Some(Language.BaseAtom.atom_token(Bool))
  | StringType => Some(Language.BaseAtom.atom_token(String))
  | VoidType => Some(Language.BaseAtom.void_token)
  | ParenTyp(_)
  | SumTyp(_)
  | UnknownType(_)
  | TupleType(_)
  | ArrayType(_)
  | ArrowType(_)
  | PathLiteral(_)
  | PathInst(_)
  | PathAsc(_)
  | TypParamAp(_)
  | TypTuple(_)
  | BinHoleTyp(_)
  | InvalidTyp(_)
  | PolyType(_)
  | TypAbsType(_)
  | RecType(_)
  | LabelType(_)
  | ExplicitNonlabelType
  | TupLabelType(_)
  | IndicationTyp(_)
  | ModuleProjection(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_) => None;

/* The derived generators build their whole frequency tree before the first
 * draw, about positions^levels closures. Fuel halves at each level, so fuel
 * 5 is three levels (5, 2, 1) and takes about 0.7 GB; 8 adds a fourth and
 * runs out of memory. So the fuel is fixed, unless a property asks for less (2
 * is two levels, in no time), and each tree is built once, on first use. Bound
 * here, before the curated generators below shadow the derived names. */
let full_fuel = 5;
let gen_full =
    (gen_sized: int => QCheck.Gen.t('a))
    : ((~size: int=?, ~fuel: int=?, unit) => QCheck.Gen.t('a)) => {
  let tree = Core.Memo.general(~hashable=Core.Int.hashable, gen_sized);
  (~size=default_ppx_size, ~fuel=full_fuel, ()) =>
    with_ppx_size(size, st => tree(fuel, st));
};
let gen_typ_full = gen_full(gen_typ_sized);
let gen_pat_full = gen_full(gen_pat_sized);
/* A pair with a real cycle. Arbitrary type names almost never give
   two definitions that mention each other. */
let module_group = items => [
  ModItemType(VarTPat("Even"), ArrayType(TypVar("Odd"))),
  ModItemType(VarTPat("Odd"), ArrayType(TypVar("Even"))),
  ...items,
];
let signature_group = items => [
  SigItemType(VarTPat("Odd"), ArrayType(TypVar("Even"))),
  SigItemType(VarTPat("Even"), ArrayType(TypVar("Odd"))),
  ...items,
];
/* Exercise both sorts of item without spending the first level of
   fuel reaching the enclosing module or signature. */
let gen_member = n =>
  sometimes(
    module_group,
    QCheck.Gen.map(item => [item], gen_mod_item_sized(n)),
  );
let gen_sig_member = n =>
  sometimes(
    signature_group,
    QCheck.Gen.map(item => [item], gen_sig_item_sized(n)),
  );
let gen_module_member =
  gen_full(n => QCheck.Gen.map(items => Module(items), gen_member(n)));
let gen_signature_member =
  gen_full(n => QCheck.Gen.map(items => Sig(items), gen_sig_member(n)));
/* A closing angle immediately before a dot or equals can become a
   comparison. Draw the pair together, including in shallow programs. */
let after_angle = (~allow_sum=true, name, label) => {
  open QCheck.Gen;
  let* x = name;
  let* l = label;
  let m = TypAp(Var(x), IntType);
  let pairs = [
    (3, pure(Dot(m, Label(l)))),
    (1, pure(TupleExtension(m, Var(x)))),
    (1, pure(BinExp(m, PolyOp(Equals), Var(x)))),
    (1, pure(BinExp(m, FloatOp(Equals), Var(x)))),
  ];
  if (allow_sum) {
    let sum = BinExp(Var(x), IntOp(Plus), m);
    oneof_weighted(
      pairs @ [(1, pure(BinExp(sum, PolyOp(Equals), Var(x))))],
    );
  } else {
    oneof_weighted(pairs);
  };
};
let gen_exp_mixed = after_angle => {
  let all = gen_full(gen_exp_sized);
  /* Through an arbitrary expression the signature spends its fuel
     before a binder can draw its annotation. Start at the item. */
  let signature = size => {
    open QCheck.Gen;
    let* x = Var.gen;
    let+ t = gen_signature_member(~size, ~fuel=2, ());
    Asc(Var(x), t);
  };
  (~size=default_ppx_size, ~fuel=?, ()) => {
    let focused = Int.min(size, 2);
    QCheck.Gen.oneof_weighted([
      (10, all(~size, ~fuel?, ())),
      (1, after_angle(Var.gen, Label.gen)),
      (2, signature(focused)),
      (2, gen_module_member(~size=focused, ~fuel=2, ())),
    ]);
  };
};

/* TypAp under a projection or comparison needs two levels. Putting
   the application in a sum first needs three. */
let gen_exp_full = {
  let general = gen_full(gen_exp_sized);
  let pairs = gen_exp_mixed(after_angle(~allow_sum=false));
  let triples = gen_exp_mixed(after_angle(~allow_sum=true));
  (~size=?, ~fuel=full_fuel, ()) => {
    let gen = fuel < 2 ? general : fuel / 2 < 2 ? pairs : triples;
    gen(~size?, ~fuel, ());
  };
};

/* Draw an item directly. Otherwise a signature member is three draws
   below an expression, too rare for laws about declarations. */
let gen_item_exp_full =
  gen_full(fuel =>
    QCheck.Gen.(
      oneof([
        map(items => Module(items), gen_member(fuel)),
        map(
          items => TyAlias(VarTPat("S"), Sig(items), TupleExp([])),
          gen_sig_member(fuel),
        ),
      ])
    )
  );

/* Forms that the whole grammar has too rarely for a law to meet them: a
   constructor's name as a label, an ascribed module member, `+ Void`, and a
   field that is no name with something after it. */
let rare_forms = (exp, typ) => {
  open QCheck.Gen;
  let* e = exp;
  let* t = typ;
  let* c = Constructor.gen;
  oneof_list([
    TupleExp([TupLabel(Label(c), e)]),
    Dot(Var("x"), Label(c)),
    Asc(e, TupleType([TupLabelType(LabelType(c), t)])),
    Fun(TuplePat([TupLabelPat(LabelPat(c), VarPat("x"))]), e, None),
    Module([ModItemExp(Asc(e, t))]),
    Module([ModItemExp(Asc(Var("x"), t)), ModItemExp(e)]),
    Asc(e, SumTyp([Variant(Language.BaseAtom.void_token, None)])),
    Use(SumTyp([Variant(Language.BaseAtom.void_token, Some(t))]), e),
    Seq(Dot(Var("x"), Fun(VarPat("y"), e, None)), Var("z")),
    ApExp(Dot(Var("x"), e), Var("z")),
    TyAlias(
      VarTPat("a"),
      ProdProjection(TypVar("x"), RecType(VarTPat("b"), t)),
      e,
    ),
  ]);
};
let gen_exp_rare_forms =
  rare_forms(
    gen_full(gen_exp_sized, ~size=2, ~fuel=2, ()),
    gen_typ_full(~size=2, ~fuel=2, ()),
  );

/* The ppx also derives gen_<t> and arb_<t>, which take their fuel from
 * QCheck's size and so run out of memory on the first draw, and
 * gen_<t>_sized and arb_<t>_sized, which draw from the shared size budget
 * without resetting it. AST.rei hides them: use arb_exp_full and
 * arb_typ_full. */

/**
 * Generates an array of natural numbers of a given size.
 * Useful for generating recursive structures with arrays/lists.
 *
 * @param size - The size of the array, which also represents the number of elements in the array.
 * @return A QCheck generator that produces arrays of integers that have a size (sum of elements + num of elements) of n

 * This function is useful for size tracking purposes.
 */
let gen_sized_array = (n: int): QCheck.Gen.t(array(int)) =>
  QCheck.Gen.(
    let* list_size = n <= 1 ? pure(0) : int_range(2, n);
    switch (list_size) {
    | 0 => pure([||])
    | _ => nat_split(~size=list_size, n - list_size)
    }
  );

/**
 * Generates an array of natural numbers that is either empty or has a length of at least 2.
 * Useful for generating recursive structures with arrays/lists.
 *
 * @param n The size parameter used for generating the array.
 * @return A QCheck generator that produces arrays of integers that have a size (sum of elements + num of elements) of n
 *
 * This function is useful for size tracking purposes, similar to `gen_sized_array`.
 */
let gen_non_singleton_array = (n: int): QCheck.Gen.t(array(int)) =>
  QCheck.Gen.(
    let* list_size =
      oneof_weighted([
        (1, pure(0)),
        (n, n <= 1 ? pure(0) : int_range(2, n)),
      ]);

    switch (list_size) {
    | 0 => pure([||])
    | _ => nat_split(~size=list_size, n - list_size)
    }
  );

/* The sizes of a tuple's entries: mostly none or at least two, sometimes one,
   which is a tuple if it is labeled. */
let gen_tuple_array = (n: int): QCheck.Gen.t(array(int)) =>
  QCheck.Gen.(
    n <= 1
      ? gen_non_singleton_array(n)
      : oneof_weighted([
          (3, gen_non_singleton_array(n)),
          (1, pure([|n - 1|])),
        ])
  );

/**
 * Generates an array of natural numbers has a length of at least 1.
 * Useful for generating recursive structures with arrays/lists.
 *
 * @param n The size parameter used for generating the array.
 * @return A QCheck generator that produces arrays of integers that have a size (sum of elements + num of elements) of n
 *
 * This function is useful for size tracking purposes, similar to `gen_sized_array`.
 */
let gen_non_empty_array = (n: int): QCheck.Gen.t(array(int)) =>
  QCheck.Gen.(
    let* list_size = n <= 1 ? pure(0) : int_range(1, n);

    switch (list_size) {
    | 0 => pure([|0|]) // I'm a bit concerned about this not tracking size. But it seems to work in practice.
    | _ => nat_split(~size=list_size, n - list_size)
    }
  );

/**
 * Generates a random `tpat` value using QCheck.
 *
 * @return A generator for `tpat` values.
 */
let gen_tpat: (~minimal_idents: bool) => QCheck.Gen.t(tpat) =
    (~minimal_idents) =>
  QCheck.Gen.(
    let gen_ident = gen_ident(~minimal_idents);
    let gen_var = map(x => VarTPat(x), gen_ident);
    let gen_empty = pure(EmptyHoleTPat);
    // let gen_invalid = map(x => InvalidTPat(x), gen_ident); // Menhir parser doesn't actually support invalid tpat
    oneof([gen_var, gen_empty])
  );

/**
 * `tpat` for a `Poly`/`TypFun` binder. May be a single `Var`/hole or a
 * comma-separated `TupleTPat([...])` for n-ary type abstractions
 * (`poly a, b, c -> …`), parenthesized or not. `ParamTPat(_, _)` is rejected
 * in binder position so we don't generate it here.
 */
let gen_tpat_binder: (~minimal_idents: bool) => QCheck.Gen.t(tpat) =
    (~minimal_idents) => {
  open QCheck.Gen;
  let gen_simple = gen_tpat(~minimal_idents);
  /* Inner binders of a `TupleTPat` can only be plain Var/hole. */
  let gen_tuple_inner = gen_simple;
  let gen_tuple = {
    let* len = int_range(2, 4);
    let+ tps = list_size(return(len), gen_tuple_inner);
    TupleTPat(tps);
  };
  let gen_bare = oneof([gen_simple, gen_tuple]);
  oneof([gen_bare, map(tp => ParenTPat(tp), gen_bare)]);
};

/**
 * `tpat` for the head of a `type T(a, …) = body` declaration. May be
 * a plain `Var(name)` or `ParamTPat(name, params)` with each param a
 * fresh distinct variable. `TupleTPat` is rejected at the alias
 * head, so it isn't generated here.
 */
let gen_tpat_alias: (~minimal_idents: bool) => QCheck.Gen.t(tpat) =
    (~minimal_idents) => {
  open QCheck.Gen;
  let gen_ident = gen_ident(~minimal_idents);
  let gen_paren = gen => oneof([gen, map(tp => ParenTPat(tp), gen)]);
  let gen_var = gen_paren(map(x => VarTPat(x), gen_ident));
  let gen_param = {
    let* head = gen_ident;
    let* len = int_range(1, 3);
    let+ params = list_size(return(len), gen_var);
    ParamTPat(head, params);
  };
  oneof([gen_var, gen_paren(gen_param)]);
};

/* The same names as variables, so that labels pun with them, repeat, and are
   the ones a dot asks for. */
let gen_label = (~minimal_idents: bool): QCheck.Gen.t(string) =>
  gen_label_name(gen_ident(~minimal_idents));

/* What is written where an entry's label goes, if anything is */
type entry_label =
  | EntryName(string)
  | EntryNonLabel
  | EntryLabelHole;

/* A tuple's entries of the given sizes, half of them with something written
   for a label, of which `entry` makes an entry */
let gen_curated_entries =
    (
      ~minimal_idents: bool,
      ~entry: (entry_label, 'a) => 'a,
      gen: int => QCheck.Gen.t('a),
      sizes: array(int),
    )
    : QCheck.Gen.t(list('a)) => {
  open QCheck.Gen;
  let entry_label =
    oneof_weighted([
      (6, map(l => EntryName(l), gen_label(~minimal_idents))),
      (2, pure(EntryNonLabel)),
      (1, pure(EntryLabelHole)),
    ]);
  let with_label = n => map2(entry, entry_label, gen(n - 1));
  /* The value of a single entry without a label is no tuple. */
  let gen_entry = n =>
    Array.length(sizes) == 1
      ? with_label(n) : oneof([with_label(n), gen(n)]);
  map(Array.to_list, flatten_array(Array.map(~f=gen_entry, sizes)));
};

let labeled_exp = (label: entry_label, e: exp): exp =>
  switch (label) {
  | EntryName(l) => TupLabel(Label(l), e)
  | EntryNonLabel => TupLabel(ExplicitNonlabel, e)
  | EntryLabelHole => TupLabel(EmptyHole, e)
  };

/* The builtins that take a tuple and labels */
let label_builtins = ["select_labels", "omit_labels", "project_labels"];

/* Both F(A, B) and e@<A, B> pack two or more arguments in TypTuple.
   Keep it out of the generator for standalone types. */
let gen_typ_application = (n, gen_fn, gen_typ) =>
  QCheck.Gen.(
    let* arity = int_range(1, Int.min(4, n));
    let size = (n - 1) / (arity + 1);
    let* fn = gen_fn(size);
    let+ args = list_size(return(arity), gen_typ(size));
    switch (args) {
    | [] => invalid_arg("a type application requires at least one argument")
    | [arg] => (fn, arg)
    | [_, _, ..._] => (fn, TypTuple(args))
    }
  );

let gen_module_path = {
  open QCheck.Gen;
  let* head = oneof_list(["make", "M", "Make"]);
  let* ty =
    oneof_list([
      IntType,
      BoolType,
      UnknownType(EmptyHole),
      ArrayType(IntType),
    ]);
  let* n = int_bound(10);
  let* arg =
    oneof_list([
      PathLiteral(Int(Bigint.of_int(n))),
      PathLiteral(Bool(n > 4)),
      PathLiteral(String("abc")),
      PathLiteral(Float(1.5)),
      TypVar("A"),
      PathAsc(TypVar("N"), TypVar("Ord")),
    ]);
  let f = PathInst(TypVar(head), ty);
  let+ p =
    oneof_list([
      f,
      ModuleProjection(f, LabelType("Inner")),
      TypParamAp(f, arg),
      TypParamAp(f, TypTuple([TypVar("A"), arg])),
      TypParamAp(
        f,
        TypTuple([
          TupLabelType(LabelType("a"), TypVar("A")),
          TupLabelType(LabelType("b"), arg),
        ]),
      ),
      TypParamAp(TypVar(head), arg),
    ]);
  ModuleProjection(p, LabelType("T"));
};

/**
 * Generates an expression of a given size.
 *
 * @param n The size of the expression to generate.
 * @return A generator for expressions of the specified size.
 *
 * This function is currently used for property tests between MakeTerm and the Menhir parser,
 * so it's not currently set up to generate every possible expression.
 * It does not generate concave grout (BinHole and friends): most of the
 * properties using it print concave grout as whitespace (Printer's
 * default ~concave_holes), which does not reparse as an operator hole.
 */
let rec gen_exp_sized =
        (~with_makers=true, ~minimal_idents: bool, n: int): QCheck.Gen.t(exp) => {
  open QCheck.Gen;
  let gen_constructor_ident = gen_constructor_ident(~minimal_idents);
  let gen_ident = gen_ident(~minimal_idents);
  let gen_label = gen_label(~minimal_idents);

  let gen_pat_sized = n => gen_pat_sized(~with_makers, ~minimal_idents, n);
  let gen_typ_sized = n => gen_typ_sized(~with_makers, ~minimal_idents, n);
  let gen_tpat_binder = gen_tpat_binder(~minimal_idents);
  let gen_tpat_alias = gen_alias_head(gen_tpat_alias(~minimal_idents));
  let leaf =
    oneof([
      map(x => Atom(Int(x |> Bigint.of_int)), nat_small),
      map(x => Atom(String(x)), gen_string_literal),
      map(x => Atom(Float(x)), gen_float_literal), // Floats are positive because we use UnOp minus
      map(x => Var(x), gen_ident),
      map(x => Atom(Bool(x)), bool),
      pure(EmptyHole),
      pure(Undefined),
      pure(TupleExp([])),
      pure(ListExp([])),
      map(x => Constructor(x, None), gen_constructor_ident),
    ]);
  let gen_mpat = size =>
    oneof([
      map(x => VarMPat(x), gen_constructor_ident),
      map(x => VarMPat(x), gen_ident),
      pure(EmptyHoleMPat),
      {
        let* name = oneof([gen_constructor_ident, gen_ident]);
        let+ t = gen_typ_sized(size);
        AscMPat(VarMPat(name), t);
      },
    ]);
  fix(
    (self: int => t(exp), n) => {
      switch (n) {
      | n when n <= 1 => leaf
      | _ =>
        let forms = [
          leaf,
          {
            let* sizes = gen_sized_array(n);
            let+ exps =
              flatten_array(Array.map(~f=(n: int) => self(n), sizes));
            ListExp(Array.to_list(exps));
          },
          {
            let* sizes = gen_tuple_array(n);
            let+ entries =
              gen_curated_entries(
                ~minimal_idents,
                ~entry=labeled_exp,
                self,
                sizes,
              );
            TupleExp(entries);
          },
          {
            /* A label is an expression where a builtin takes it. */
            let* name = oneof_list(label_builtins);
            let* e = self(n - 1);
            let+ ls = list_size(int_range(1, 2), gen_label);
            ApExp(
              Var(name),
              TupleExp([e, ...List.map(ls, ~f=l => Label(l))]),
            );
          },
          {
            let+ l = gen_label;
            Label(l);
          },
          {
            /* A partial application, `f(_, a=1, b=_)` */
            let* f = self((n - 1) / 2);
            let* sizes = gen_tuple_array((n - 1) / 2);
            let+ args =
              gen_curated_entries(
                ~minimal_idents,
                ~entry=labeled_exp,
                n => oneof([pure(Deferral), self(n)]),
                sizes,
              );
            ApExp(f, TupleExp(args));
          },
          {
            let+ inner = self(n - 1);
            Test(inner);
          },
          {
            let* hint = map(s => Atom(String(s)), gen_string_literal);
            let+ inner = self(n - 1);
            HintedTest(inner, hint);
          },
          {
            let* e = self((n - 1) / 2);
            let+ t = gen_typ_sized((n - 1) / 2);
            Asc(e, t);
          },
          {
            let* e1 = self((n - 1) / 2);
            let+ e2 = self((n - 1) / 2);
            PipelineExp(e1, e2);
          },
          {
            let* t = gen_typ_sized((n - 1) / 2);
            let+ e = self((n - 1) / 2);
            Use(t, e);
          },
          {
            let* p = gen_pat_sized((n - 1) / 3);
            let* e1 = self((n - 1) / 3);
            let+ e2 = self((n - 1) / 3);
            Theorem(p, e1, e2);
          },
          {
            let* p = gen_pat_sized((n - 1) / 2);
            let+ e = self((n - 1) / 2);
            ForallExp(p, e);
          },
          {
            let* mp = gen_mpat((n - 1) / 3);
            let* def = self((n - 1) / 3);
            let+ body = self((n - 1) / 3);
            ModuleExp(mp, def, body);
          },
          {
            let* op = gen_bin_op;
            let* e1 = self((n - 1) / 2);
            let+ e2 = self((n - 1) / 2);
            BinExp(e1, op, e2);
          },
          after_angle(gen_ident, gen_label),
          {
            /* The operand of `e.x` is a name, which is a constructor's in
               `M.C`. */
            let* e1 = self(n - 1);
            let+ l = oneof([gen_label, gen_constructor_ident]);
            Dot(e1, Label(l));
          },
          {
            let* e1 = self((n - 1) / 2);
            let+ e2 = self((n - 1) / 2);
            TupleExtension(e1, e2);
          },
          {
            let* op = gen_op_un;
            let+ e = self(n - 1);
            UnOp(op, e);
          },
          {
            let* e1 = self((n - 1) / 3);
            let* e2 = self((n - 1) / 3);
            let+ e3 = self((n - 1) / 3);
            If(e1, e2, e3);
          },
          {
            let* p = gen_pat_sized((n - 1) / 3);
            let* e1 = self((n - 1) / 3);
            let+ e2 = self((n - 1) / 3);
            Let(p, e1, e2);
          },
        ];
        let header = {
          /* Draw definition headers as well as applications. */
          let* tp = gen_tpat_binder;
          let* x = gen_ident;
          let* m = bool;
          let* def = self((n - 1) / 3);
          let+ body = self((n - 1) / 3);
          m
            ? ModuleExp(
                ArgumentsMPat(TypeParamsMPat(VarMPat("M"), tp), VarPat(x)),
                def,
                body,
              )
            : Let(
                ApPat(TypeParamsPat(VarPat("f"), tp), VarPat(x)),
                def,
                body,
              );
        };
        let rest = [
          {
            let* p = gen_pat_sized((n - 1) / 2);
            let+ e = self((n - 1) / 2);
            Fun(p, e, None);
          },
          {
            let case = n => {
              let p = gen_pat_sized((n - 1) / 2);
              let e = self((n - 1) / 2);
              tup2(p, e);
            };
            let* e = self((n - 1) / 2);
            let* sizes = gen_sized_array((n - 1) / 2);
            let+ cases = flatten_array(Array.map(~f=case, sizes));
            CaseExp(e, Array.to_list(cases));
          },
          {
            let* e1 = self((n - 1) / 2);
            let+ e2 =
              oneof_weighted([
                (5, self((n - 1) / 2)),
                (1, return(Deferral)),
              ]);
            ApExp(e1, e2);
          },
          {
            let* p = gen_pat_sized((n - 1) / 2);
            let+ e = self((n - 1) / 2);
            FixF(p, e);
          },
          {
            let* fa = gen_filter_action;
            let* e1 = self((n - 1) / 2);
            let+ e2 = self((n - 1) / 2);
            Filter(fa, e1, e2);
          },
          {
            let* e1 = self((n - 1) / 2);
            let+ e2 = self((n - 1) / 2);
            Seq(e1, e2);
          },
          {
            let* e1 = self((n - 1) / 2);
            let+ e2 = self((n - 1) / 2);
            Cons(e1, e2);
          },
          {
            let* e1 = self((n - 1) / 2);
            let+ e2 = self((n - 1) / 2);
            ListConcat(e1, e2);
          },
          {
            let* tp = gen_tpat_binder;
            let+ e = self(n - 1);
            TypFun(tp, e);
          },
          {
            let+ (e, t) = gen_typ_application(n, self, gen_typ_sized);
            TypAp(e, t);
          },
          {
            let* tp = gen_tpat_alias;
            let* t = gen_typ_sized((n - 1) / 2);
            let+ e = self((n - 1) / 2);
            TyAlias(tp, t, e);
          },
          {
            /* Module literal bound by a let. Members are of every kind, and
               half of the types name one from before. */

            let* name = gen_ident;
            let* sizes = gen_sized_array((n - 1) / 2);
            let* items =
              flatten_array(
                Array.map(
                  ~f=
                    (size: int) =>
                      oneof([
                        {
                          let* p = gen_pat_sized(size / 2);
                          let+ e = self(size / 2);
                          ModItemLet(p, e);
                        },
                        {
                          let* tp = gen_tpat_alias;
                          let+ t = gen_typ_sized(size / 2);
                          ModItemType(tp, t);
                        },
                        {
                          let+ e = self(size);
                          ModItemExp(e);
                        },
                        {
                          let* mp = gen_mpat(size / 2);
                          let+ e = self(size / 2);
                          ModItemModule(mp, e);
                        },
                      ]),
                  sizes,
                ),
              );
            let* name_earlier =
              array_size(return(Array.length(items)), bool);
            let* group = int_bound(3);
            let+ body = self((n - 1) / 2);
            let rec name_of = (
              fun
              | VarTPat(x)
              | ParamTPat(x, _) => Some(x)
              | NonrecTPat(tp)
              | ParenTPat(tp) => name_of(tp)
              /* The generator makes no other alias. */
              | _ => None
            );
            let (_, items) =
              List.fold_map(
                List.zip_exn(
                  Array.to_list(items),
                  Array.to_list(name_earlier),
                ),
                ~init=None,
                ~f=(earlier, (item, name_earlier)) =>
                switch (item, earlier) {
                | (ModItemType(tp, t), Some(x)) when name_earlier => (
                    name_of(tp),
                    ModItemType(tp, ArrowType(TypVar(x), t)),
                  )
                | (ModItemType(tp, _), _) => (name_of(tp), item)
                /* No other item names a type. */
                | _ => (earlier, item)
                }
              );
            let items = group == 0 ? module_group(items) : items;
            Let(VarPat(name), Module(items), body);
          },
          {
            /* Builtin-livelit name in expression position: ^name —
               combines with the existing Ap/Dot generators for uses. */

            let+ name = gen_ident;
            LivelitName("^" ++ name);
          },
        ];
        oneof(forms @ (with_makers ? [header, ...rest] : rest));
      }
    },
    n,
  );
}
/**
 * Generates a type of a given size.
 *
 * @param n The size of the type to generate.
 * @return A generator for types of the specified size.
 *
 * This function is currently used for property tests between MakeTerm and the Menhir parser,
 * so it's not currently set up to generate every possible type.
 */
and gen_typ_sized
    : (~with_makers: bool=?, ~minimal_idents: bool, int) => QCheck.Gen.t(typ) =
    (~with_makers=true, ~minimal_idents, n) =>
  QCheck.Gen.(
    let gen_ident = gen_ident(~minimal_idents);
    let gen_label = gen_label(~minimal_idents);
    let gen_constructor_ident = gen_constructor_ident(~minimal_idents);
    let gen_tpat = gen_tpat(~minimal_idents);
    let gen_tpat_binder = gen_tpat_binder(~minimal_idents);
    let gen_tpat_alias = gen_tpat_alias(~minimal_idents);
    let leaf_nodes =
      oneof([
        return(IntType),
        return(SIntType),
        return(NatType),
        return(StringType),
        return(FloatType),
        return(BoolType),
        return(VoidType),
        return(TupleType([])),
        return(UnknownType(EmptyHole)), // Only doing emptyhole because internal doesn't have a distinct representation in ExpToSegment
        map(x => TypVar(x), gen_constructor_ident),
        map(x => SumTyp([Variant(x, None)]), gen_constructor_ident),
      ]);
    fix(
      (self, n) =>
        switch (n) {
        | n when n <= 1 => leaf_nodes
        | _ =>
          let forms = [
            leaf_nodes,
            {
              let* sizes = gen_tuple_array(n - 1);
              let+ entries =
                gen_curated_entries(
                  ~minimal_idents,
                  ~entry=
                    (label, t) =>
                      switch (label) {
                      | EntryName(l) => TupLabelType(LabelType(l), t)
                      | EntryNonLabel => TupLabelType(ExplicitNonlabelType, t)
                      | EntryLabelHole =>
                        TupLabelType(UnknownType(EmptyHole), t)
                      },
                  self,
                  sizes,
                );
              TupleType(entries);
            },
            {
              let+ t = self(n - 1);
              ArrayType(t);
            },
            {
              let* t1 = self((n - 1) / 2);
              let+ t2 = self((n - 1) / 2);
              ArrowType(t1, t2);
            },
            {
              let+ ident = gen_ident;
              TypVar(ident);
            },
            {
              let+ l = gen_label;
              LabelType(l);
            },
            {
              let* tp = gen_tpat_binder;
              let+ t = self(n - 1);
              PolyType(tp, t);
            },
            {
              let* tp = gen_tpat_binder;
              let+ t = self(n - 1);
              TypAbsType(tp, t);
            },
            {
              /* An argument slot may be deferred, `T(String, _)`. */
              let gen_slot = size =>
                oneof_weighted([
                  (1, return(ExplicitNonlabelType)),
                  (4, self(size)),
                ]);
              let+ (fn, arg) = gen_typ_application(n, self, gen_slot);
              TypParamAp(fn, arg);
            },
            {
              /* `Rec` doesn't accept tuple binders surface-side
                 (it's an internal-only form for recursive type
                 bodies). Stick with plain Var/hole binders. */
              let* tp = gen_tpat;
              let+ t = self(n - 1);
              RecType(tp, t);
            },
            {
              let* sizes = gen_non_empty_array(n - 1);
              let+ sumterms =
                flatten_array(
                  Array.map(
                    ~f=
                      (n: int) => {
                        oneof_weighted([
                          (1, return(BadEntry(UnknownType(EmptyHole)))),
                          (
                            5,
                            {
                              let* optional_typ = option(self(n - 1));
                              let+ constructor = gen_constructor_ident;
                              Variant(constructor, optional_typ);
                            },
                          ),
                        ])
                      },
                    sizes,
                  ),
                );

              SumTyp(Array.to_list(sumterms));
            },
            {
              let* t1 = self(n - 1);
              let* l = gen_label;
              let+ from_module = bool;
              from_module
                ? ModuleProjection(t1, LabelType(l))
                : ProdProjection(t1, LabelType(l));
            },
          ];
          let rest = [
            {
              let* t1 = self((n - 1) / 2);
              let+ t2 = self((n - 1) / 2);
              ProdExtension(t1, t2);
            },
            {
              let* sizes = gen_non_empty_array(n - 1);
              let* group = int_bound(3);
              let+ items =
                flatten_array(
                  Array.map(
                    ~f=
                      (size: int) =>
                        oneof([
                          return(SigItemHole),
                          {
                            let+ p =
                              gen_pat_sized(
                                ~with_makers,
                                ~minimal_idents,
                                size,
                              );
                            SigItemLet(p);
                          },
                          {
                            let* tp = gen_alias_head(gen_tpat_alias);
                            let+ t = self(size);
                            SigItemType(tp, t);
                          },
                          {
                            let+ tp = gen_tpat_alias;
                            SigItemTypeAbstract(tp);
                          },
                          {
                            let+ m = gen_constructor_ident;
                            SigItemModule(VarMPat(m));
                          },
                        ]),
                    sizes,
                  ),
                );
              let items = Array.to_list(items);
              Sig(group == 0 ? signature_group(items) : items);
            },
          ];
          oneof(forms @ (with_makers ? [gen_module_path, ...rest] : rest));
        },
      n,
    )
  )

/**
 * Generates an pattern of a given size.
 *
 * @param n The size of the pattern to generate.
 * @return A generator for expressions of the specified size.
 *
 * This function is currently used for property tests between MakeTerm and the Menhir parser,
 * so it's not currently set up to generate every possible pattern.
 */
and gen_pat_sized
    : (~with_makers: bool=?, ~minimal_idents: bool, int) => QCheck.Gen.t(pat) =
    (~with_makers=true, ~minimal_idents, n) =>
  QCheck.Gen.(
    let gen_ident = gen_ident(~minimal_idents);
    let gen_constructor_ident = gen_constructor_ident(~minimal_idents);
    let gen_typ_sized = n => gen_typ_sized(~with_makers, ~minimal_idents, n);
    fix(
      (self, n) => {
        let leaf_nodes =
          oneof([
            return(WildPat),
            return(EmptyHolePat),
            map(x => AtomPat(Int(x |> Bigint.of_int)), nat_small),
            map(x => AtomPat(Int(Bigint.of_int(- (x + 1)))), nat_small),
            map(x => AtomPat(Float(x)), gen_float_literal),
            map(x => AtomPat(Float(-. x)), gen_float_literal),
            map(x => VarPat(x), gen_ident),
            map(x => AtomPat(String(x)), gen_string_literal),
            map(x => AtomPat(Bool(x)), bool),
            map(x => ConstructorPat(x, None), gen_constructor_ident),
            return(TuplePat([])),
            return(ListPat([])),
          ]);

        switch (n) {
        | n when n <= 1 => leaf_nodes
        | _ =>
          oneof([
            leaf_nodes,
            {
              let+ l = gen_label(~minimal_idents);
              LabelPat(l);
            },
            {
              let* p1 = self((n - 1) / 2);
              let+ p2 = self((n - 1) / 2);
              ConsPat(p1, p2);
            },
            {
              let* sizes = gen_tuple_array(n - 1);
              let+ entries =
                gen_curated_entries(
                  ~minimal_idents,
                  ~entry=
                    (label, p) =>
                      switch (label) {
                      | EntryName(l) => TupLabelPat(LabelPat(l), p)
                      | EntryNonLabel => TupLabelPat(ExplicitNonlabelPat, p)
                      | EntryLabelHole => TupLabelPat(EmptyHolePat, p)
                      },
                  self,
                  sizes,
                );
              TuplePat(entries);
            },
            {
              let* sizes = gen_sized_array(n - 1);
              let+ pats =
                flatten_array(
                  Array.map(~f=(size: int) => self(size), sizes),
                );
              ListPat(Array.to_list(pats));
            },
            {
              let* constructor = gen_constructor_ident;
              let+ p = self(n - 1);
              ApPat(ConstructorPat(constructor, None), p);
            }, // The parser only handles ApPat with a constructor
            {
              let* p = self((n - 1) / 2);
              let+ t1 = gen_typ_sized((n - 1) / 2);
              AscPat(p, t1);
            },
          ])
        };
      },
      n,
    )
  );

/* Shrinks a string by dropping whole grapheme clusters, so a shrink never
   splits what a user sees as one character (an emoji ZWJ sequence, say). */
let shrink_string_literal: QCheck.Shrink.t(string) = s =>
  QCheck.Iter.map(
    String.concat,
    QCheck.Shrink.list(Util.Unicode.to_list(s)),
  );

/* A generated name is a single character (see gen_ident), so the one shrink
   worth trying is the plainest valid name. */
let shrink_ident: QCheck.Shrink.t(string) = x =>
  String.equal(x, "x") ? QCheck.Iter.empty : QCheck.Iter.return("x");

let pat_typ_opt = (p: pat): option(typ) =>
  switch (p) {
  | AscPat(_, t) => Some(t)
  | _ => None
  };

/* Unwrap forms that cannot stand alone as a surface type (a labeled tuple
   entry or a multi-argument type-application group) when shrinking drops
   their enclosing tuple or application. A deferred argument slot `_` and
   path fragments such as M@<Int> cannot be types on their own. */
let rec standalone_typs = (t: typ): list(typ) =>
  switch (t) {
  | TupLabelType(_, inner) => standalone_typs(inner)
  | TypTuple(args) => List.concat_map(args, ~f=standalone_typs)
  | PathLiteral(_)
  | PathAsc(_) => []
  | PathInst(_)
  | ExplicitNonlabelType => []
  | ParenTyp(_)
  | IntType
  | SIntType
  | StringType
  | FloatType
  | BoolType
  | NatType
  | VoidType
  | SumTyp(_)
  | UnknownType(_)
  | TupleType(_)
  | ArrayType(_)
  | ArrowType(_)
  | TypParamAp(_)
  | BinHoleTyp(_)
  | TypVar(_)
  | InvalidTyp(_)
  | PolyType(_)
  | TypAbsType(_)
  | RecType(_)
  | LabelType(_)
  | IndicationTyp(_)
  | ModuleProjection(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_) => [t]
  };

/* The element of a one-element tuple, if it can stand without the tuple. A
   labeled field can't. */
let sole_exp = (l: list(exp)): option(exp) =>
  switch (l) {
  | []
  | [TupLabel(_, _)]
  | [_, _, ..._] => None
  /* Only a label belongs to its tuple. Any other form, new ones included, is
     an expression by itself. */
  | [e] => Some(e)
  };
let sole_pat = (l: list(pat)): option(pat) =>
  switch (l) {
  | []
  | [TupLabelPat(_, _)]
  | [_, _, ..._] => None
  /* Only a label belongs to its tuple. Any other form, new ones included, is
     a pattern by itself. */
  | [p] => Some(p)
  };
/* A label's field stays in its tuple, as above, though its type can stand
   alone. */
let sole_typ = (l: list(typ)): option(typ) =>
  switch (l) {
  | []
  | [TupLabelType(_, _)]
  | [_, _, ..._] => None
  | [t] =>
    switch (standalone_typs(t)) {
    | [t] => Some(t)
    | []
    | [_, _, ..._] => None
    }
  };

let rec shrink_exp: QCheck.Shrink.t(exp) =
  QCheck.(
    (exp: exp) =>
      Iter.(
        switch (exp) {
        | ParenExp(e) =>
          return(e) <+> (shrink_exp(e) >|= ((e: exp) => ParenExp(e)))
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
          {
            let* shrunk = Shrink.list(l, ~shrink=shrink_exp);
            return(
              Option.value(sole_exp(shrunk), ~default=TupleExp(shrunk)),
            );
          }
          <+> (
            switch (sole_exp(l)) {
            | None
            | Some(TupleExp([])) /* already offered, as the empty list */ => Iter.empty
            | Some(e) => return(e)
            }
          )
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
        | IndicationExp(e) =>
          return(e) <+> (shrink_exp(e) >|= ((e: exp) => IndicationExp(e)))
        | Module(items) =>
          of_list(
            List.filter_map(
              ~f=
                fun
                | ModItemLet(_, e)
                | ModItemExp(e)
                | ModItemModule(_, e) => Some(e)
                | ModItemType(_) => None,
              items,
            ),
          )
          <+> (
            Shrink.list(items, ~shrink=shrink_mod_item)
            >|= ((items: list(mod_item)) => Module(items))
          )
        | EmptyHole
        | BuiltinFun(_)
        | Undefined
        | InvalidExp(_)
        | LivelitName(_)
        | BinHole(_) /* not generated; see gen_exp_sized */ => Iter.empty
        }
      )
  )
and shrink_mod_item: QCheck.Shrink.t(mod_item) =
  QCheck.(
    (item: mod_item) =>
      Iter.(
        switch (item) {
        | ModItemLet(p, e) =>
          shrink_exp(e)
          >|= ((e: exp) => ModItemLet(p, e))
          <+> (shrink_pat(p) >|= ((p: pat) => ModItemLet(p, e)))
        | ModItemType(tpat, t) =>
          shrink_typ(t) >|= ((t: typ) => ModItemType(tpat, t))
        | ModItemExp(e) => shrink_exp(e) >|= ((e: exp) => ModItemExp(e))
        | ModItemModule(mp, e) =>
          shrink_exp(e)
          >|= ((e: exp) => ModItemModule(mp, e))
          <+> (shrink_mpat(mp) >|= ((mp: mpat) => ModItemModule(mp, e)))
        }
      )
  )
and shrink_pat: QCheck.Shrink.t(pat) =
  QCheck.(
    (pat: pat) =>
      Iter.(
        switch (pat) {
        | ParenPat(p) =>
          return(p) <+> (shrink_pat(p) >|= ((p: pat) => ParenPat(p)))
        | IndicationPat(p) =>
          return(p) <+> (shrink_pat(p) >|= ((p: pat) => IndicationPat(p)))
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
        | QualifiedPat(_)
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
        | TypeParamsPat(p, _) => Iter.return(p)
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
          {
            let* shrunk = Shrink.list(l, ~shrink=shrink_pat);
            return(
              Option.value(sole_pat(shrunk), ~default=TuplePat(shrunk)),
            );
          }
          <+> (
            switch (sole_pat(l)) {
            | None
            | Some(TuplePat([])) /* already offered, as the empty list */ => Iter.empty
            | Some(p) => return(p)
            }
          )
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
        | ArgumentsMPat(mp, _)
        | TypeParamsMPat(mp, _) => Iter.return(mp)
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
        | ParenTyp(t) =>
          of_list(standalone_typs(t))
          <+> (shrink_typ(t) >|= ((t: typ) => ParenTyp(t)))
        | IndicationTyp(t) =>
          of_list(standalone_typs(t))
          <+> (shrink_typ(t) >|= ((t: typ) => IndicationTyp(t)))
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
                    | Variant(_, None) => Iter.empty
                    | Variant(c, Some(t)) =>
                      return(Variant(c, None))
                      <+> (
                        shrink_typ(t) >|= ((t: typ) => Variant(c, Some(t)))
                      )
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
          {
            let* shrunk = Shrink.list(l, ~shrink=shrink_typ);
            return(
              Option.value(sole_typ(shrunk), ~default=TupleType(shrunk)),
            );
          }
          <+> (
            switch (sole_typ(l)) {
            | None
            | Some(TupleType([])) /* already offered, as the empty list */ => Iter.empty
            | Some(t) => return(t)
            }
          )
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
        | PathLiteral(_)
        | PathAsc(_)
        | PathInst(_) => Iter.empty
        | TypParamAp(t1, t2) =>
          of_list(standalone_typs(t1) @ standalone_typs(t2))
          <+> {
            let* shrunk1 = shrink_typ(t1);
            return(TypParamAp(shrunk1, t2));
          }
          <+> {
            let* shrunk2 = shrink_typ(t2);
            return(TypParamAp(t1, shrunk2));
          }
        | TypTuple(l) =>
          let* shrunk = Shrink.list(l, ~shrink=shrink_typ);
          switch (shrunk) {
          | [] => Iter.empty
          | [x] => of_list(standalone_typs(x))
          | [_, _, ..._] => return(TypTuple(shrunk))
          };
        | TypVar(x) => shrink_ident(x) >|= ((x: string) => TypVar(x))
        | PolyType(tpat, t) =>
          return(t)
          <+> {
            let* shrunk = shrink_typ(t);
            return(PolyType(tpat, shrunk));
          }
        | TypAbsType(tpat, t) =>
          return(t)
          <+> {
            let* shrunk = shrink_typ(t);
            return(TypAbsType(tpat, shrunk));
          }
        | RecType(tpat, t) =>
          return(t)
          <+> {
            let* shrunk = shrink_typ(t);
            return(RecType(tpat, shrunk));
          }
        | ExplicitNonlabelType => Iter.empty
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
        | ModuleProjection(t1, t2) =>
          of_list(standalone_typs(t1))
          <+> {
            let* shrunk1 = shrink_typ(t1);
            return(ModuleProjection(shrunk1, t2));
          }
          <+> {
            let* shrunk2 = shrink_typ(t2);
            return(ModuleProjection(t1, shrunk2));
          }
        | ProdProjection(t1, t2) =>
          of_list(standalone_typs(t1))
          <+> {
            let* shrunk1 = shrink_typ(t1);
            return(ProdProjection(shrunk1, t2));
          }
          <+> {
            let* shrunk2 = shrink_typ(t2);
            return(ProdProjection(t1, shrunk2));
          }
        | ProdExtension(t1, t2) =>
          of_list(standalone_typs(t1))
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
        | Sig(items) =>
          Shrink.list(items, ~shrink=shrink_sig_item)
          >|= ((items: list(sig_item)) => Sig(items))
        | VoidType
        | UnknownType(_)
        | InvalidTyp(_)
        | BinHoleTyp(_) /* not generated; see gen_exp_sized */ => Iter.empty
        }
      )
  )
and shrink_sig_item: QCheck.Shrink.t(sig_item) =
  QCheck.(
    (item: sig_item) =>
      Iter.(
        switch (item) {
        | SigItemHole => Iter.empty
        | SigItemLet(p) => shrink_pat(p) >|= ((p: pat) => SigItemLet(p))
        | SigItemTypeAbstract(_) => Iter.empty
        | SigItemType(tpat, t) =>
          shrink_typ(t) >|= ((t: typ) => SigItemType(tpat, t))
        | SigItemModule(mp) =>
          shrink_mpat(mp) >|= ((mp: mpat) => SigItemModule(mp))
        }
      )
  );
let arb_typ = (~minimal_idents=false, size) =>
  QCheck.make(
    ~print=show_typ,
    ~shrink=shrink_typ,
    gen_typ_sized(~minimal_idents, size),
  );
let arb_exp = (~with_makers=?, ~minimal_idents=false, size) =>
  QCheck.make(
    ~print=show_exp,
    ~shrink=shrink_exp,
    gen_exp_sized(~with_makers?, ~minimal_idents, size),
  );

/* Every constructor, to a fixed depth (see full_fuel). `size` is the term's
   budget of list-like elements (see ppx_size_budget). */
let arb_typ_full = (~size=?, ~fuel=?, ()) =>
  QCheck.make(
    ~print=show_typ,
    ~shrink=shrink_typ,
    gen_typ_full(~size?, ~fuel?, ()),
  );
let arb_exp_full = (~size=?, ~fuel=?, ()) =>
  QCheck.make(
    ~print=show_exp,
    ~shrink=shrink_exp,
    gen_exp_full(~size?, ~fuel?, ()),
  );
let arb_exp_rare_forms =
  QCheck.make(~print=show_exp, ~shrink=shrink_exp, gen_exp_rare_forms);
