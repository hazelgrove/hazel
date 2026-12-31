/* Evidence for an undefined operation. Only look at the data in the term.
   Calling the primitive again would make a broken primitive its own excuse. */
open Language;

/* Division and power have two spellings. With an operator there must be an
   error hole. With a named function the call itself is indeterminate. */
let arithmetic =
    (op: Operators.op_bin, x: Atom.t, y: Atom.t)
    : option(InvalidOperationError.t) =>
  switch (op, x, y) {
  | (Int(Divide), Int(_), Int(n))
  | (Nat(Divide), Nat(_), Nat(n)) when Bigint.equal(n, Bigint.zero) =>
    Some(DivideByZero)
  | (SInt(Divide), SInt(_), SInt(0)) => Some(DivideByZero)
  | (Int(Power), Int(_), Int(n)) when Bigint.(n < zero) =>
    Some(NegativeExponent)
  | (Int(Power), Int(_), Int(n))
  | (Nat(Power), Nat(_), Nat(n)) when Bigint.(n > of_int(Int.max_value)) =>
    Some(IntegerTooBig)
  | (SInt(Power), SInt(_), SInt(n)) when n < 0 => Some(NegativeExponent)
  /* No other arithmetic operation on these literals produces an error. */
  | _ => None
  };

/* A pattern has to be ill-formed in both Unicode and ordinary mode.
   Ask the host grammar, without running a search on the user's string. */
let bad_pattern = src => {
  open Js_of_ocaml.Js;
  let rejected = flags =>
    try(
      {
        ignore(
          Unsafe.new_obj(
            regExp_withFlags,
            [|Unsafe.inject(string(src)), Unsafe.inject(string(flags))|],
          ): t(regExp),
        );
        false;
      }
    ) {
    | Js_error.Exn(e) when String.equal(Js_error.name(e), "SyntaxError") =>
      true
    };
  rejected("u") && rejected("");
};

/* Whether the builtin has no result for this argument, which excuses a call
   that is stuck. The wildcards give no excuse, so Final.check fails on a
   builtin that gets stuck and is not listed here, a new one too. */
let outside_domain = (f: BuiltinFun.t, arg: Exp.t) =>
  switch (f, arg.term) {
  | (String(Unescaped), Atom(String(s))) =>
    /* The whole input must be readable as the contents of a string. */
    Option.is_none(Scanf.sscanf_opt("\"" ++ s ++ "\"", "%S%!", _ => ()))
  | (
      String(Match) | String(Replace),
      Tuple([Unlabeled({ term: Atom(String(re)), _ }), ..._]),
    ) =>
    bad_pattern(re)
  | (
      String(Search),
      Tuple([
        Unlabeled({ term: Atom(String(re)), _ }),
        _,
        Unlabeled({ term: Atom(Int(_)), _ }),
      ]),
    ) =>
    bad_pattern(re)
  | (Convert(IntOfString), Atom(String(s))) =>
    Option.is_none(Bigint.of_string_opt(s))
  | (Convert(NatOfString), Atom(String(s))) =>
    switch (Bigint.of_string_opt(s)) {
    | None => true
    | Some(n) => Bigint.(n < zero)
    }
  | (Convert(SIntOfString), Atom(String(s))) =>
    Option.is_none(int_of_string_opt(s))
  | (Convert(BoolOfString), Atom(String(s))) =>
    Option.is_none(bool_of_string_opt(s))
  | (Convert(FloatOfString), Atom(String(s))) =>
    Option.is_none(float_of_string_opt(s))
  | (Convert(NatOfInt), Atom(Int(n))) => Bigint.(n < zero)
  | (Convert(NatOfSInt), Atom(SInt(n))) => n < 0
  | (Convert(IntOfFloat), Atom(Float(n))) => !Float.is_finite(n)
  | (Convert(NatOfFloat), Atom(Float(n))) =>
    !Float.is_finite(n) || Float.(n < 0.)
  | (Convert(SIntOfInt), Atom(Int(n)))
  | (Convert(SIntOfNat), Atom(Nat(n))) => Option.is_none(Bigint.to_int(n))
  | (
      _,
      Tuple([
        Unlabeled({ term: Atom(x), _ }),
        Unlabeled({ term: Atom(y), _ }),
      ]),
    ) =>
    let undefined = op => Option.is_some(arithmetic(op, x, y));
    switch (f) {
    | Op(Int(Divide)) => undefined(Int(Divide))
    | Op(SInt(Divide)) => undefined(SInt(Divide))
    | Op(Nat(Divide)) => undefined(Nat(Divide))
    | Op(Int(Power)) => undefined(Int(Power))
    | Op(Nat(Power)) => undefined(Nat(Power))
    | Op(SInt(Power)) => undefined(SInt(Power))
    /* No excuse: see above. */
    | _ => false
    };
  /* No excuse: see above. An argument of the wrong shape is an unboxing
     failure instead. */
  | _ => false
  };

/* The call and its arguments must explain this particular error. The
   wildcards say that they do not, so Final.check fails on an error hole
   around any call not listed here, one of a new builtin too. */
let domain_error = (op: Exp.t, err: InvalidOperationError.t) =>
  switch (op.term, err) {
  | (BinOp(op, { term: Atom(x), _ }, { term: Atom(y), _ }), _) =>
    Option.exists(arithmetic(op, x, y), ~f=InvalidOperationError.equal(err))
  | (
      Ap(
        _,
        { term: BuiltinFun(f), _ },
        {
          term:
            Tuple([
              Unlabeled({ term: Atom(x), _ }),
              Unlabeled({ term: Atom(y), _ }),
            ]),
          _,
        },
      ),
      DivideByZero,
    ) =>
    switch (f, x, y) {
    | (Mod(Int), Int(_), Int(n))
    | (Mod(Nat), Nat(_), Nat(n)) => Bigint.equal(n, Bigint.zero)
    | (Mod(SInt), SInt(_), SInt(0)) => true
    | (Mod(Float), Float(_), Float(n)) => Float.equal(n, 0.)
    /* Unexplained: see above. */
    | _ => false
    }
  | (
      Ap(
        _,
        { term: BuiltinFun(String(Sub)), _ },
        {
          term:
            Tuple([
              Unlabeled({ term: Atom(String(s)), _ }),
              Unlabeled({ term: Atom(Int(start)), _ }),
              Unlabeled({ term: Atom(Int(len)), _ }),
            ]),
          _,
        },
      ),
      IndexOutOfBounds,
    ) =>
    let size = Bigint.of_int(Util.HazelString.length(s));
    Bigint.(start < zero || len < zero || start + len > size);
  /* Unexplained: see above. */
  | _ => false
  };

/* The type of the observable data used by equality. An empty list says
   nothing about its elements. Collect the evidence across *both* lists,
   including lists inside a tuple. A function is never comparable. */
module Types = Test_Statics_ElabTypes;

let merge = Typ.meet(~labels_known=true, Ctx.empty_post_elaboration);
let rec data = (v: Exp.t): option(Typ.t) => {
  open Util.OptUtil.Syntax;
  let ty = term => Some(Typ.temp(term));
  switch (v.term) {
  | Atom(a) => ty(Atom(Atom.cls_of_t(a)))
  | LabelLit(l) => ty(Label(l))
  | DrvQuote(_, sort) => ty(DrvQuoteTy(sort))
  | Tuple(es) =>
    let+ fields =
      Util.OptUtil.traverse(
        entry => {
          let+ t = data(TupleEntry.value(entry));
          TupleEntry.map(_ => t, entry);
        },
        es,
      );
    Typ.temp(Prod(fields));
  | ListLit((vs, _)) =>
    let+ t =
      Util.OptUtil.fold_left_opt(
        (t, v) => {
          let* next = data(v);
          merge(t, next);
        },
        vs,
        Types.unknown,
      );
    Typ.temp(List(t));
  | Constructor(_, Some(Some(t)))
  | Ap(
      _,
      { term: Constructor(_, Some(Some({ term: Arrow(_, t), _ }))), _ },
      _,
    ) =>
    Option.some_if(!Typ.has_fun(t), t)
  /* Nothing else is data for equality. */
  | _ => None
  };
};

/* A constructor's declared payload can be ?. Only the data actually
   compared have to support equality there. For example, B(1) and B(true)
   give no answer, whereas B(1) and C(true) have different tags. A prior
   difference, including two different list lengths, also settles it. */
let same_data =
  Equality.equality({
    ...Equality.semantic_settings,
    ignore_constructor_types: true,
    ignore_ascriptions: true,
  });

let rec observable = (a: Exp.t, b: Exp.t) => {
  let rec prefix = (xs, ys) =>
    switch (xs, ys) {
    | ([x, ...xs], [y, ...ys]) =>
      observable(x, y) && (!same_data.exp(x, y) || prefix(xs, ys))
    /* The lists have the same length. */
    | ([], _)
    | (_, []) => true
    };
  switch (a.term, b.term) {
  | (Atom(x), Atom(y)) =>
    Atom.equal_cls(Atom.cls_of_t(x), Atom.cls_of_t(y))
  | (LabelLit(x), LabelLit(y)) => String.equal(x, y)
  | (DrvQuote(_), DrvQuote(_)) => true
  | (ListLit((xs, _)), ListLit((ys, _))) =>
    List.length(xs) != List.length(ys) || prefix(xs, ys)
  | (Tuple(xs), Tuple(ys)) =>
    List.equal(
      (x, y) =>
        Poly.equal(TupleEntry.label_status(x), TupleEntry.label_status(y)),
      xs,
      ys,
    )
    && prefix(
         List.map(xs, ~f=TupleEntry.value),
         List.map(ys, ~f=TupleEntry.value),
       )
  | (
      Ap(_, { term: Constructor(c, _), _ }, x),
      Ap(_, { term: Constructor(d, _), _ }, y),
    ) =>
    !String.equal(c, d) || observable(x, y)
  | (Constructor(_), Constructor(_) | Ap(_, { term: Constructor(_), _ }, _))
  | (Ap(_, { term: Constructor(_), _ }, _), Constructor(_)) => true
  /* The data disagree in shape, or one of them is a function. */
  | _ => false
  };
};

let comparable = (a, b) =>
  switch (data(a), data(b)) {
  | (Some(t), Some(u)) => Option.is_some(merge(t, u)) && observable(a, b)
  | _ => false
  };

type demand =
  | Ready
  | Wrong_shape
  | Undefined;

let atom = (cls: Atom.cls, v: Exp.t) =>
  switch (v.term) {
  | Atom(x) => Atom.equal_cls(Atom.cls_of_t(x), cls)
  /* Only an atom of this class can supply the operand. */
  | _ => false
  };

let unary = (op: Operators.op_un, v) => {
  let needs = cls => atom(cls, v) ? Ready : Wrong_shape;
  switch (op) {
  | Int(_) => needs(Int)
  | SInt(_) => needs(SInt)
  | Float(_) => needs(Float)
  | Bool(_) => needs(Bool)
  | Nat(Minus) => Undefined
  };
};

let binary = (op: Operators.op_bin, a, b) => {
  let needs = cls => atom(cls, a) && atom(cls, b) ? Ready : Wrong_shape;
  switch (op) {
  | Int(_) => needs(Int)
  | SInt(_) => needs(SInt)
  | Float(_) => needs(Float)
  | Bool(_) => needs(Bool)
  | String(_) => needs(String)
  | Nat(Minus) => Undefined
  | Nat(_) => needs(Nat)
  | Poly(_) => comparable(a, b) ? Ready : Undefined
  };
};

/* For an ordinary builtin its declaration tells us what data the
   argument must supply. A bare ? accepts a label too, as in fst. */
let rec supplies = (v: Exp.t, t) =>
  switch (v.term, Types.head(t)) {
  | (_, Unknown(_)) => true
  | (_, Atom(cls)) => atom(cls, v)
  | (ListLit((vs, _)), List(t)) => List.for_all(vs, ~f=supplies(_, t))
  | (Tuple(es), Prod(ts)) =>
    List.length(es) == List.length(ts)
    && List.for_all2_exn(es, ts, ~f=(e, t) =>
         (
           Poly.equal(Typ.label_claim(t), Open)
           || Poly.equal(
                TupleEntry.label_status(e),
                TupleEntry.label_status(t),
              )
         )
         && supplies(TupleEntry.value(e), TupleEntry.value(t))
       )
  | (Constructor(_, Some(Some(s))), Sum(_))
  | (
      Ap(
        _,
        { term: Constructor(_, Some(Some({ term: Arrow(_, s), _ }))), _ },
        _,
      ),
      Sum(_),
    ) =>
    Typ.is_consistent(Ctx.empty, s, t)
  /* These demands are on the outer constructor. */
  | (_, List(_) | Prod(_) | Sum(_)) => false
  /* No other type witnesses a failed primitive demand. */
  | _ => true
  };

let rec string_field = (v: Exp.t) =>
  switch (v.term) {
  | Asc(v, _) => string_field(v)
  | Atom(String(_)) => true
  /* Only a string literal can name a field. */
  | _ => false
  };

/* A label hole might name this field, unless another entry already does.
   Omission and extension both need to know which fields to keep. */
let may_hide = (es, name) =>
  List.exists(es, ~f=TupleEntry.label_unknown)
  && !
       List.exists(es, ~f=e =>
         Option.exists(
           TupleEntry.known_label_name(e),
           ~f=String.equal(name),
         )
       );

/* A tuple builtin can require more than its declared arrow. */
let tuple_input = (kind: Ctx.custom_statics, v: Exp.t) =>
  switch (kind, v.term) {
  | (ToLvs, Tuple(es)) =>
    List.for_all(es, ~f=e => Option.is_some(TupleEntry.known_label_name(e)))
  | (OmitAllLabels, Tuple(_)) => true
  | (
      GroupByLabel,
      Tuple([
        Unlabeled({ term: ListLit((rows, _)), _ }),
        Unlabeled({ term: LabelLit(name), _ }),
      ]),
    ) =>
    List.for_all(rows, ~f=row =>
      switch (row.term) {
      | Tuple(fields) =>
        List.exists(fields, ~f=field =>
          Option.exists(
            TupleEntry.known_label_name(field),
            ~f=String.equal(name),
          )
          && string_field(TupleEntry.value(field))
        )
      /* Each row needs a string pivot. */
      | _ => false
      }
    )
  | (
      SelectLabels | ProjectLabels | OmitLabels,
      Tuple([Unlabeled(receiver), lab, ...labs]),
    ) =>
    List.for_all(
      [lab, ...labs],
      ~f=
        fun
        | Unlabeled({ term: LabelLit(name), _ }) =>
          switch (kind, receiver.term) {
          | (OmitLabels, Tuple(es)) => !may_hide(es, name)
          | (OmitLabels, _) => false
          /* Projection and selection return field accesses. Only
             omission needs the actual set of remaining entries. */
          | _ => true
          }
        /* Every requested label must be a bare label literal. */
        | _ => false,
    )
  /* All other shapes fail these demands. */
  | _ => false
  };

let builtin = (f, arg) =>
  switch (Ctx.lookup_var(Builtins.ctx_init(None), BuiltinFun.to_string(f))) {
  | Some({ custom_statics: Some(kind), _ }) => tuple_input(kind, arg)
  | Some({ typ, _ }) =>
    switch (Types.head(Typ.normalize(Builtins.ctx_init(None), typ))) {
    | Arrow(input, _) => supplies(arg, input)
    /* No declaration of a demand cannot justify a stop. */
    | _ => true
    }
  | None => true
  };
