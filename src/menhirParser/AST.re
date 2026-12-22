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

[@deriving (show({ with_path: false }), sexp, eq)]
type tpat =
  | InvalidTPat(string)
  | EmptyHoleTPat
  | BinHoleTPat(tpat, tpat) /* concave grout (the `⧖` marker) */
  | VarTPat(string)
  | ParamTPat(string, list(tpat))
  | TupleTPat(list(tpat))
  | ParenTPat(tpat);

[@deriving (show({ with_path: false }), sexp, eq)]
type typ =
  | ParenTyp(typ)
  | IntType
  | SIntType
  | StringType
  | FloatType
  | BoolType
  | NatType
  | VoidType
  | SumTyp(sumtype)
  | UnknownType(typ_provenance)
  | TupleType(list(typ))
  | ArrayType(typ)
  | ArrowType(typ, typ)
  | TypParamAp(typ, typ)
  | TypTuple(list(typ))
  | BinHoleTyp(typ, typ) /* concave grout (the `⧖` marker) */
  | TypVar(string)
  | InvalidTyp(string)
  | PolyType(tpat, typ)
  | TypAbsType(tpat, typ)
  | RecType(tpat, typ)
  | ProofOfType(exp)
  | LabelType(string)
  | ExplicitNonlabel
  | TupLabelType(typ, typ)
  | IndicationTyp(typ)
  | ProdProjection(typ, typ)
  | ProdExtension(typ, typ)
  | Sig(list(sig_item))
and sumterm =
  | Variant(string, option(typ))
  | BadEntry(typ)
and sumtype = list(sumterm)

and pat =
  | ParenPat(pat)
  | AscPat(pat, typ)
  | EmptyHolePat
  | BinHolePat(pat, pat) /* concave grout (the `⧖` marker) */
  | WildPat
  | AtomPat(Language.Atom.t)
  | VarPat(string)
  | ConstructorPat(string, option(option(typ)))
  | TuplePat(list(pat))
  | ConsPat(pat, pat)
  | ListPat(list(pat))
  | ApPat(pat, pat)
  | InvalidPat(string) // Menhir parser doesn't actually support invalid pats
  | TupLabelPat(pat, pat)
  | LabelPat(string)
  | IndicationPat(pat)
  | ExplicitNonlabel

and exp =
  | ParenExp(exp)
  | Atom(Language.Atom.t)
  | Var(string)
  | LivelitName(string) /* lexeme with the leading caret */
  | Constructor(string, option(option(typ)))
  | ListExp(list(exp))
  | TupleExp(list(exp))
  | BinExp(exp, bin_op, exp)
  | UnOp(op_un, exp)
  | Let(pat, exp, exp)
  | Theorem(pat, exp, exp)
  | ProofObject(exp)
  | Fun(pat, exp, option(string))
  | ForallExp(pat, exp)
  | CaseExp(exp, list((pat, exp)))
  | Label(string)
  | ExplicitNonlabel
  | TupLabel(exp, exp)
  | Dot(exp, exp)
  | ApExp(exp, exp)
  | PipelineExp(exp, exp) /* e1 |> e2 == Ap(Reverse, e2, e1) */
  | FixF(pat, exp)
  | Asc(exp, typ)
  | EmptyHole
  | BinHole(exp, exp) /* concave grout: an operator hole (the `⧖` marker) */
  | Filter(filter_action, exp, exp)
  | BuiltinFun(string)
  | Undefined
  | Seq(exp, exp)
  | Test(exp)
  | HintedTest(exp, exp)
  | Deferral
  | TypFun(tpat, exp)
  | Cons(exp, exp)
  | ListConcat(exp, exp)
  | If(exp, exp, exp)
  | InvalidExp(string)
  | TypAp(exp, typ)
  | DynamicErrorHole(exp, string)
  | TyAlias(tpat, typ, exp)
  | Use(typ, exp)
  | IndicationExp(exp)
  | TupleExtension(exp, exp)
  | Module(list(mod_item))
  | ModuleExp(pat, exp, exp)

and mod_item =
  | ModItemLet(pat, exp)
  | ModItemType(tpat, typ)
  | ModItemExp(exp)
  | ModItemModule(pat, exp)

and sig_item =
  | SigItemLet(pat)
  | SigItemType(tpat, typ);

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
      oneof([pure("A"), pure("B")]);
    } else {
      let* leading = char_range('A', 'Z');
      let* tail = string_size(~gen=char_range('a', 'z'), int_range(1, 4));
      let+ suffix = nonascii_name_suffix;
      let ident = String.make(1, leading) ++ tail ++ suffix;
      /* every capitalized token Lexer.mll reserves; a collision lexes
         as a type keyword and fails the parse (seed-dependent flake) */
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

let gen_label: QCheck.Gen.t(string) = gen_ident(~minimal_idents=false);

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

/**
 * Generates an expression of a given size.
 *
 * @param n The size of the expression to generate.
 * @return A generator for expressions of the specified size.
 *
 * This function is currently used for property tests between MakeTerm and the Menhir parser,
 * so it's not currently set up to generate every possible expression.
 * It does not generate concave grout (BinHole and friends): ExpToSegment
 * parenthesizes a MultiHole's operands without regard to the hole's
 * precedence, so `(if a then b else c) ⧖ d` prints without its parens
 * and reparses with the hole in the else branch.
 */
let rec gen_exp_sized = (~minimal_idents: bool, n: int): QCheck.Gen.t(exp) => {
  open QCheck.Gen;
  let gen_constructor_ident = gen_constructor_ident(~minimal_idents);
  let gen_ident = gen_ident(~minimal_idents);

  let gen_pat_sized = n => gen_pat_sized(~minimal_idents, n);
  let gen_typ_sized = n => gen_typ_sized(~minimal_idents, n);
  let gen_tpat_binder = gen_tpat_binder(~minimal_idents);
  let gen_tpat_alias = gen_tpat_alias(~minimal_idents);
  let leaf =
    oneof([
      map(x => Atom(Int(x |> Bigint.of_int)), nat_small),
      map(x => Atom(String(x)), gen_string_literal),
      map(x => Atom(Float(x)), gen_float_literal), // Floats are positive because we use UnOp minus
      map(x => Var(x), gen_ident),
      map(x => Atom(Bool(x)), bool),
      pure(EmptyHole),
      pure(TupleExp([])),
      pure(ListExp([])),
      map(x => Constructor(x, None), gen_constructor_ident),
    ]);
  fix(
    (self: int => t(exp), n) => {
      switch (n) {
      | n when n <= 1 => leaf
      | _ =>
        oneof([
          leaf,
          {
            let* sizes = gen_sized_array(n);
            let+ exps =
              flatten_array(Array.map(~f=(n: int) => self(n), sizes));
            ListExp(Array.to_list(exps));
          },
          {
            let* sizes = gen_non_singleton_array(n);
            let+ exps =
              flatten_array(
                Array.map(
                  ~f=
                    (n: int) =>
                      oneof([
                        {
                          let* l = gen_label;
                          let+ e = self(n - 1);
                          TupLabel(Label(l), e);
                        },
                        self(n),
                      ]),
                  sizes,
                ),
              );
            TupleExp(Array.to_list(exps));
          },
          {
            let+ inner = self(n - 1);
            Test(inner);
          },
          {
            let* op = gen_bin_op;
            let* e1 = self((n - 1) / 2);
            let+ e2 = self((n - 1) / 2);
            BinExp(e1, op, e2);
          },
          {
            /* `e.x` field/label access: the right operand must be a
               name (Var or Constructor) for a meaningful projection.
               Generating arbitrary expressions on the right (e.g. a
               Module body or a binding form) round-trips poorly
               through `ExpToSegment` / Menhir because `.` precedence
               interacts with right-extending forms in surprising
               ways. */
            let* e1 = self((n - 1) / 2);
            let+ e2 =
              oneof([
                map(x => Var(x), gen_ident),
                map(x => Constructor(x, None), gen_constructor_ident),
              ]);
            Dot(e1, e2);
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
            /* Module literal bound by a let. Members are value and type
               items. */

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
                      ]),
                  sizes,
                ),
              );
            let+ body = self((n - 1) / 2);
            Let(VarPat(name), Module(Array.to_list(items)), body);
          },
          {
            /* Builtin-livelit name in expression position: ^name —
               combines with the existing Ap/Dot generators for uses. */

            let+ name = gen_ident;
            LivelitName("^" ++ name);
          },
        ])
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
and gen_typ_sized: (~minimal_idents: bool, int) => QCheck.Gen.t(typ) =
    (~minimal_idents, n) =>
  QCheck.Gen.(
    let gen_ident = gen_ident(~minimal_idents);
    let gen_constructor_ident = gen_constructor_ident(~minimal_idents);
    let gen_tpat = gen_tpat(~minimal_idents);
    let gen_tpat_binder = gen_tpat_binder(~minimal_idents);
    let leaf_nodes =
      oneof([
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
          oneof([
            leaf_nodes,
            {
              let* sizes = gen_non_singleton_array(n - 1);
              let+ typs =
                flatten_array(
                  Array.map(
                    ~f=
                      (size: int) =>
                        oneof([
                          self(size),
                          {
                            let* l = gen_label;
                            let+ t = self(size);
                            TupLabelType(LabelType(l), t);
                          },
                        ]),
                    sizes,
                  ),
                );
              TupleType(Array.to_list(typs));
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
                  (1, return(ExplicitNonlabel)),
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
              let* t1 = self((n - 1) / 2);
              let+ t2 = self((n - 1) / 2);
              ProdProjection(t1, t2);
            },
            {
              let* t1 = self((n - 1) / 2);
              let+ t2 = self((n - 1) / 2);
              ProdExtension(t1, t2);
            },
          ])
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
and gen_pat_sized: (~minimal_idents: bool, int) => QCheck.Gen.t(pat) =
    (~minimal_idents, n) =>
  QCheck.Gen.(
    let gen_ident = gen_ident(~minimal_idents);
    let gen_constructor_ident = gen_constructor_ident(~minimal_idents);
    let gen_typ_sized = n => gen_typ_sized(~minimal_idents, n);
    fix(
      (self, n) => {
        let leaf_nodes =
          oneof([
            return(WildPat),
            return(EmptyHolePat),
            map(x => AtomPat(Int(x |> Bigint.of_int)), nat_small),
            map(x => AtomPat(Float(x)), gen_float_literal),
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
              let* p1 = self((n - 1) / 2);
              let+ p2 = self((n - 1) / 2);
              ConsPat(p1, p2);
            },
            {
              let* sizes = gen_non_singleton_array(n - 1);
              let+ pats =
                flatten_array(
                  Array.map(
                    ~f=
                      (n: int) =>
                        oneof([
                          self(n),
                          {
                            let* l = gen_label;
                            let+ p = self(n - 1);
                            TupLabelPat(LabelPat(l), p);
                          },
                        ]),
                    sizes,
                  ),
                );
              TuplePat(Array.to_list(pats));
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
   their enclosing tuple or application. A deferred argument slot `_` has
   no standalone form at all. */
let rec standalone_typs = (t: typ): list(typ) =>
  switch (t) {
  | TupLabelType(_, inner) => standalone_typs(inner)
  | TypTuple(args) => List.concat_map(args, ~f=standalone_typs)
  | ExplicitNonlabel => []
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
  | ProofOfType(_)
  | LabelType(_)
  | IndicationTyp(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_) => [t]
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
        | ModuleExp(p, e1, e2) =>
          of_list([e1, e2])
          <+> {
            let* shrunk = shrink_exp(e1);
            return(ModuleExp(p, shrunk, e2));
          }
          <+> {
            let* shrunk = shrink_exp(e2);
            return(ModuleExp(p, e1, shrunk));
          }
          <+> {
            let* shrunk = shrink_pat(p);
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
        | ExplicitNonlabel
        | InvalidPat(_)
        | IndicationPat(_)
        | WildPat
        | BinHolePat(_) /* not generated; see gen_exp_sized */
        | EmptyHolePat => Iter.empty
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
          | [x] => of_list(standalone_typs(x))
          | []
          | [_, _, ..._] => return(TupleType(shrunk))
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
        | TypParamAp(t1, t2) =>
          of_list([t1, ...standalone_typs(t2)])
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
        | ExplicitNonlabel => Iter.empty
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
let arb_typ = (~minimal_idents=false, size) =>
  QCheck.make(
    ~print=show_typ,
    ~shrink=shrink_typ,
    gen_typ_sized(~minimal_idents, size),
  );
let arb_exp = (~minimal_idents=false, size) =>
  QCheck.make(
    ~print=show_exp,
    ~shrink=shrink_exp,
    gen_exp_sized(~minimal_idents, size),
  );
