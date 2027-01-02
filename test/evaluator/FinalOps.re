/* Evidence for an undefined operation. Only look at the data in the term.
   Calling the primitive again would make a broken primitive its own excuse. */
open Language;

/* Node permits up to 2^30 bits. For q = floor(limit / n), only a
   base between 2^q and 2^(q+1) can need a closer look. Shifting to
   that bit avoids counting every bit of a very large base in JS. */
let oversized_power = (~limit=1073741824, ~multiply=Z.mul, base, exponent) => {
  let x = Z.abs(Bigint.to_zarith_bigint(base));
  /* The caller has already ruled out exponents outside machine range. */
  let n = Option.value_exn(Bigint.to_int(exponent));
  let q = n == 0 ? 0 : limit / n;
  let leading = Z.shift_right(x, q);
  if (n == 0 || Z.equal(x, Z.one) || Z.equal(leading, Z.zero)) {
    false;
  } else if (Z.gt(leading, Z.one) || limit mod n == 0) {
    true;
  } else {
    let exceeds = (precision, ~up) => {
      let round = (a, drop) =>
        if (drop == 0) {
          a;
        } else if (up) {
          Z.succ(Z.shift_right(Z.pred(a), drop));
        } else {
          Z.shift_right(a, drop);
        };
      /* Bound the base before the first multiplication. Even a cube
         could otherwise overflow before we round its leading bits. */
      let shift = Int.max(0, q + 1 - precision);
      let top = round(x, shift);
      /* (a, e) represents a * 2^e, a bound on top^k. */
      let rec power = k =>
        if (k == 1) {
          (top, 0);
        } else {
          let (a, e) = power(k / 2);
          let a = multiply(a, a);
          let a = k mod 2 == 0 ? a : multiply(a, top);
          let drop = Int.max(0, Z.numbits(a) - precision);
          (round(a, drop), 2 * e + drop);
        };
      let (a, e) = power(n);
      Z.numbits(a) + e > limit - n * shift;
    };
    /* Rounding up can add a bit. Even before rounding the product,
       the square times the top must fit. If the next refinement
       could cross the limit, compare by division instead. */
    let exact = () => {
      /* x < 2^(q+1) and q >= 1, so x^(n/2) fits in q*n bits.
         Build the largest allowed integer without forming 2^limit. */
      let high = Z.shift_left(Z.one, limit - 1);
      let largest = Z.logor(high, Z.pred(high));
      let half = Z.pow(x, n / 2);
      let room = Z.div(largest, half);
      Z.gt(half, n mod 2 == 0 ? room : Z.div(room, x));
    };
    /* The JS implementation of numbits shifts one bit at a time.
       Keep it on small mantissas even for a near tie at a huge limit. */
    let rec decide = precision =>
      if (precision > 1024 || precision + 1 > limit / 3) {
        exact();
      } else {
        exceeds(precision, ~up=false)
        || exceeds(precision, ~up=true)
        && decide(precision * 2);
      };
    decide(32);
  };
};

/* Division and power have two spellings, an operator and a function. */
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
  | (Int(Power), Int(x), Int(n))
  | (Nat(Power), Nat(x), Nat(n)) when oversized_power(x, n) =>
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

/* The empty branches inspect only the list. The other argument has
   finished, but need not supply a value of its declared type. */
let exhausted = (name, arg: Exp.t): option(InvalidOperationError.t) =>
  switch (name, arg.term) {
  | ("head" | "tail", ListLit(([], _))) => Some(EmptyList)
  | (
      "nth",
      Tuple([Unlabeled({ term: ListLit(([], _)), _ }), Unlabeled(_)]),
    ) =>
    Some(ListIndexOutOfBounds)
  | (
      "find",
      Tuple([Unlabeled({ term: ListLit(([], _)), _ }), Unlabeled(_)]),
    ) =>
    Some(NoMatchingElement)
  | (
      "assoc",
      Tuple([Unlabeled({ term: ListLit(([], _)), _ }), Unlabeled(_)]),
    ) =>
    Some(MissingKey)
  /* Only these list lookups fail on reaching the empty list. */
  | _ => None
  };

let color_builtin = name =>
  List.exists(BuiltinsColor.builtins, ~f=(fn: BuiltinsUtil.fn) =>
    String.equal(name, fn.name)
  );

/* An RGB channel must fit a machine integer, also under a fade. */
let rec wide_rgb = color =>
  switch (DHExp.strip_ascriptions(color).term) {
  | Tuple(args) => List.exists(args, ~f=e => wide_rgb(TupleEntry.value(e)))
  | Ap(
      _,
      { term: Constructor("Rgb", _), _ },
      { term: Tuple(channels), _ },
    ) =>
    List.exists(channels, ~f=channel =>
      switch (TupleEntry.value(channel).term) {
      | Atom(Int(n)) => Option.is_none(Bigint.to_int(n))
      | _ => false
      }
    )
  | Ap(
      _,
      { term: Constructor("Fade", _), _ },
      { term: Tuple([Unlabeled(inner), _]), _ },
    ) =>
    wide_rgb(inner)
  | _ => false
  };

/* Why a primitive has no result on data it can unbox. */
let outside_domain = (name, arg: Exp.t): option(InvalidOperationError.t) => {
  let error = (undefined, err) =>
    Option.some_if(undefined, err: InvalidOperationError.t);
  switch (name, arg.term) {
  | _ when color_builtin(name) => error(wide_rgb(arg), IntegerTooBig)
  | ("string_unescaped", Atom(String(s))) =>
    /* The whole input must be readable as the contents of a string. */
    error(
      Option.is_none(Scanf.sscanf_opt("\"" ++ s ++ "\"", "%S%!", _ => ())),
      InvalidEscape,
    )
  | (
      "string_match" | "string_replace",
      Tuple([Unlabeled({ term: Atom(String(re)), _ }), ..._]),
    )
  | (
      "string_search",
      Tuple([
        Unlabeled({ term: Atom(String(re)), _ }),
        _,
        Unlabeled({ term: Atom(Int(_)), _ }),
      ]),
    ) =>
    error(bad_pattern(re), InvalidPattern)
  | (
      "string_sub",
      Tuple([
        Unlabeled({ term: Atom(String(s)), _ }),
        Unlabeled({ term: Atom(Int(start)), _ }),
        Unlabeled({ term: Atom(Int(len)), _ }),
      ]),
    ) =>
    let size = Bigint.of_int(Util.HazelString.length(s));
    error(
      Bigint.(start < zero || len < zero || start + len > size),
      IndexOutOfBounds,
    );
  | ("int_of_string" | "nat_of_string", Atom(String(s))) =>
    switch (Bigint.of_string_opt(s)) {
    | None => Some(InvalidOfString)
    | Some(n) =>
      /* Zarith accepts bare signs and prefixes as zero. The machine
         parser can check these short spellings without overflow. */
      let sign = c => Char.equal(c, '+') || Char.equal(c, '-');
      if (String.exists(String.drop_prefix(s, 1), ~f=sign)
          || String.length(s) <= 3
          && Option.is_none(int_of_string_opt(s))) {
        Some(InvalidOfString);
      } else {
        error(
          String.equal(name, "nat_of_string") && Bigint.(n < zero),
          NegativeNat,
        );
      };
    }
  | ("sint_of_string", Atom(String(s))) =>
    error(Option.is_none(int_of_string_opt(s)), InvalidOfString)
  | ("bool_of_string", Atom(String(s))) =>
    error(Option.is_none(bool_of_string_opt(s)), InvalidBoolOfString)
  | ("float_of_string", Atom(String(s))) =>
    error(Option.is_none(float_of_string_opt(s)), InvalidOfString)
  | ("nat_of_int", Atom(Int(n))) => error(Bigint.(n < zero), NegativeNat)
  | ("nat_of_sint", Atom(SInt(n))) => error(n < 0, NegativeNat)
  | ("int_of_float" | "sint_of_float" | "nat_of_float", Atom(Float(n)))
      when !Float.is_finite(n) =>
    Some(NonFiniteFloat)
  | ("nat_of_float", Atom(Float(n))) => error(Float.(n < 0.), NegativeNat)
  | ("sint_of_float", Atom(Float(n))) =>
    let z = Stdlib.Float.trunc(n);
    error(
      Float.(z < of_int(Int.min_value) || z > of_int(Int.max_value)),
      IntegerTooBig,
    );
  | ("sint_of_int", Atom(Int(n)))
  | ("sint_of_nat", Atom(Nat(n))) =>
    error(Option.is_none(Bigint.to_int(n)), IntegerTooBig)
  | (
      _,
      Tuple([
        Unlabeled({ term: Atom(x), _ }),
        Unlabeled({ term: Atom(y), _ }),
      ]),
    ) =>
    switch (name, x, y) {
    | ("int_mod", Int(_), Int(n))
    | ("nat_mod", Nat(_), Nat(n)) =>
      error(Bigint.equal(n, Bigint.zero), DivideByZero)
    | ("sint_mod", SInt(_), SInt(n)) => error(n == 0, DivideByZero)
    | ("float_mod", Float(_), Float(n)) =>
      error(Float.equal(n, 0.), DivideByZero)
    | ("int_divide", _, _) => arithmetic(Int(Divide), x, y)
    | ("sint_divide", _, _) => arithmetic(SInt(Divide), x, y)
    | ("nat_divide", _, _) => arithmetic(Nat(Divide), x, y)
    | ("int_power", _, _) => arithmetic(Int(Power), x, y)
    | ("nat_power", _, _) => arithmetic(Nat(Power), x, y)
    | ("sint_power", _, _) => arithmetic(SInt(Power), x, y)
    /* Other binary calls have no such domain restriction. */
    | _ => None
    }
  /* An argument of the wrong shape is an unboxing failure instead. */
  | _ => None
  };
};

/* The type of the observable data used by equality. An empty list still
   supplies its stored type. Collect the evidence across *both* lists,
   including lists inside a tuple. A function is never comparable. */
module Types = Test_Statics_ElabTypes;

let rec data = (~labels_known, v: Exp.t): option(Typ.t) => {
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
          let+ t = data(~labels_known, TupleEntry.value(entry));
          TupleEntry.map(_ => t, entry);
        },
        es,
      );
    Typ.temp(Prod(fields));
  | Module(items) =>
    let* values = Mod.value_bindings(items);
    let+ fields =
      Util.OptUtil.traverse(
        ((name, v)) => {
          let+ t = data(~labels_known, v);
          Sig.val_item(name, t);
        },
        values,
      );
    let types =
      Mod.type_bindings(items)
      |> Map.to_alist
      |> List.map(~f=((name, (_, ty))) =>
           Sig.item_of_member(TypeManifest(name, ty))
         );
    Typ.temp(Sig(Closed(ClosedSig.of_items(types @ fields))));
  | ListLit((vs, stored)) =>
    let* _ = Option.some_if(!Typ.has_fun(stored), ());
    let* elements = common(~labels_known, vs);
    let+ t =
      Typ.meet(~labels_known, Ctx.empty_post_elaboration, stored, elements);
    Typ.temp(List(t));
  | Constructor(_, Some(Some(t))) => Option.some_if(!Typ.has_fun(t), t)
  | Ap(_, { term: Constructor(_, Some(Some(schema))), _ }, _) =>
    switch (Typ.written_term(schema)) {
    | Arrow(_, t) => Option.some_if(!Typ.has_fun(t), t)
    /* Only a constructor arrow can type this application. */
    | _ => None
    }
  /* Nothing else is data for equality. */
  | _ => None
  };
}
and common = (~labels_known, values) => {
  let merge = Typ.meet(~labels_known, Ctx.empty_post_elaboration);
  Util.OptUtil.fold_left_opt(
    (t, v) => Option.bind(data(~labels_known, v), ~f=merge(t)),
    values,
    Types.unknown,
  );
};

/* A constructor argument can carry evidence even at ?. Check the
   arguments at the same position together. In a list the position is
   shared by every element, including occurrences of a tag at different
   indices. Only the data of that tag are compared here. */
let rec evidence_agrees = (~labels_known, ~payload=false, values) => {
  let payloads = Hashtbl.Poly.create();
  let rec collect = (path, v: Exp.t) =>
    switch (v.term) {
    | Module(items) =>
      Option.iter(
        Mod.value_bindings(items),
        ~f=
          List.iter(~f=((x, v)) =>
            ignore(collect([`Member(x), ...path], v))
          ),
      );
      true;
    | Tuple(es) =>
      List.mapi(es, ~f=(i, e) =>
        collect([`Field(i), ...path], TupleEntry.value(e))
      )
      |> List.exists(~f=Fn.id)
    | ListLit((xs, _)) =>
      List.iter(xs, ~f=x => ignore(collect([`Element, ...path], x)));
      true;
    | Ap(_, { term: Constructor(c, _), _ }, arg) =>
      let key = [`Tag(c), ...path];
      /* Wait until we know whether this tag has a peer. */
      Hashtbl.add_multi(payloads, ~key, ~data=arg);
      true;
    | Asc(_)
    | Constructor(_) => true
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | DynamicErrorHole(_)
    | Deferral(_)
    | Undefined
    | Atom(_)
    | DrvQuote(_)
    | Fun(_)
    | TypFun(_)
    | LabelLit(_)
    | Dot(_)
    | LivelitName(_)
    | Var(_)
    | Let(_)
    | Theorem(_)
    | Forall(_)
    | FixF(_)
    | TyAlias(_)
    | Use(_)
    | Ap(_)
    | TypAp(_)
    | DeferredAp(_)
    | If(_)
    | Seq(_)
    | Test(_)
    | HintedTest(_)
    | Filter(_)
    | Closure(_)
    | Parens(_)
    | Projector(_)
    | Cons(_)
    | ListConcat(_)
    | UnOp(_)
    | BinOp(_)
    | BuiltinFun(_)
    | Match(_)
    | TupleExtension(_)
    | ModuleExp(_) => false
    };
  let evidence = List.map(values, ~f=collect([]));
  payload
  && !List.exists(evidence, ~f=Fn.id)
  || Option.is_some(common(~labels_known, values))
  && Hashtbl.for_all(payloads, ~f=args =>
       List.length(args) == 1
       || evidence_agrees(~labels_known, ~payload=true, args)
     );
};

/* The data determine equality if any sibling differs or all agree.
   In particular, a difference can follow an incomparable payload. */
type observation =
  | Same
  | Different
  | Undecided;

let together = answers =>
  if (List.mem(answers, Different, ~equal=Poly.equal)) {
    Different;
  } else if (List.for_all(answers, ~f=Poly.equal(Same))) {
    Same;
  } else {
    Undecided;
  };

/* A constructor can hide data at ?. Look only under matching tags. */
let rec observable = (a: Exp.t, b: Exp.t): observation => {
  let verdict = equal => equal ? Same : Different;
  switch (a.term, b.term) {
  | (Atom(x), Atom(y))
      when Atom.equal_cls(Atom.cls_of_t(x), Atom.cls_of_t(y)) =>
    verdict(Atom.equal(x, y))
  | (LabelLit(x), LabelLit(y)) when String.equal(x, y) => Same
  | (DrvQuote(_), DrvQuote(_)) => verdict(Equality.semantic.exp(a, b))
  | (ListLit((xs, _)), ListLit((ys, _))) =>
    List.length(xs) != List.length(ys)
      ? Different : together(List.map2_exn(xs, ys, ~f=observable))
  | (Module(xs), Module(ys)) =>
    switch (Mod.paired_bindings(xs, ys)) {
    | Some(pairs) =>
      together(List.map(pairs, ~f=((_, (x, y))) => observable(x, y)))
    | None => Undecided
    }
  | (Tuple(xs), Tuple(ys))
      when
        List.equal(
          (x, y) =>
            Poly.equal(
              TupleEntry.label_status(x),
              TupleEntry.label_status(y),
            ),
          xs,
          ys,
        ) =>
    together(
      List.map2_exn(xs, ys, ~f=(x, y) =>
        observable(TupleEntry.value(x), TupleEntry.value(y))
      ),
    )
  | (
      Ap(_, { term: Constructor(c, _), _ }, x),
      Ap(_, { term: Constructor(d, _), _ }, y),
    ) =>
    String.equal(c, d) ? observable(x, y) : Different
  | (Constructor(c, _), Constructor(d, _)) => verdict(String.equal(c, d))
  | (Constructor(_), Ap(_, { term: Constructor(_), _ }, _))
  | (Ap(_, { term: Constructor(_), _ }, _), Constructor(_)) => Different
  /* The data disagree in shape, or one of them is a function. */
  | _ => Undecided
  };
};

let comparable = (~labels_known=true, a, b) =>
  evidence_agrees(~labels_known, [a, b])
  && !Poly.equal(observable(a, b), Undecided);

/* Labels in the types of lists, constructors and module members count for
   equality, including when the module has no value members. */
let rec open_label = (v: Exp.t) => {
  let hole = Typ.has_label_hole;
  switch (v.term) {
  | Constructor(_, Some(Some(t))) =>
    switch (Typ.written_term(t)) {
    | Arrow(_) => false
    | _ => hole(t)
    }
  | Ap(_, { term: Constructor(_, Some(Some(t))), _ }, payload) =>
    hole(t) || open_label(payload)
  | Tuple(es) => List.exists(es, ~f=e => open_label(TupleEntry.value(e)))
  | ListLit((vs, t)) => hole(t) || List.exists(vs, ~f=open_label)
  | Module(items) =>
    Map.exists(Mod.type_bindings(items), ~f=((_, t)) => hole(t))
    || Option.exists(
         Mod.value_bindings(items),
         ~f=List.exists(~f=((_, v)) => open_label(v)),
       )
  /* No other data contributes a type with labels to the comparison. */
  | _ => false
  };
};

/* A completion must make all positions comparable at once. */
let labels_matter = (a, b) =>
  (open_label(a) || open_label(b)) && comparable(~labels_known=false, a, b);

type demand =
  | Ready
  | Wrong_shape
  /* The type has no such operator, as Nat has no minus. */
  | No_operator
  | Open_label;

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
  | Nat(Minus) => No_operator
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
  | Nat(Minus) => No_operator
  | Nat(_) => needs(Nat)
  /* If the two cannot be compared it steps to an error hole, unless a label
     in a type of theirs is open, which could still settle it. */
  | Poly(_) => comparable(a, b) || !labels_matter(a, b) ? Ready : Open_label
  };
};

let rec string_field = (~allow_hole=false, v: Exp.t) =>
  switch (v.term) {
  | Asc(v, _) => string_field(~allow_hole, v)
  | Atom(String(_)) => true
  | EmptyHole => allow_hole
  /* Only string literals name fields. Only from_lvs also accepts a hole. */
  | _ => false
  };

/* For an ordinary builtin its declaration tells us what data the
   argument must supply. A bare ? accepts a label too, as in fst. */
let rec supplies = (~from_lvs=false, v: Exp.t, t) =>
  switch (v.term, Types.head(t)) {
  | (_, Unknown(_)) => true
  | (_, Atom(cls)) => atom(cls, v)
  | (ListLit((vs, _)), List(t)) =>
    List.for_all(vs, ~f=supplies(~from_lvs, _, t))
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
         /* from_lvs builds an unknown label from a hole, even under
            a cast to String. Keep checking the row against its declaration. */
         && (
           switch (TupleEntry.label_status(t)) {
           | Named("label") when from_lvs =>
             string_field(~allow_hole=true, TupleEntry.value(e))
           | Named(_)
           | NoLabel
           | UnknownLabel =>
             supplies(TupleEntry.value(e), TupleEntry.value(t))
           }
         )
       )
  | (Constructor(_, Some(Some(s))), Sum(_)) =>
    Typ.is_consistent(Ctx.empty, s, t)
  | (Ap(_, { term: Constructor(_, Some(Some(schema))), _ }, _), Sum(_)) =>
    switch (Typ.written_term(schema)) {
    | Arrow(_, s) => Typ.is_consistent(Ctx.empty, s, t)
    | _ => false
    }
  /* These demands are on the outer constructor. */
  | (_, List(_) | Prod(_) | Sum(_)) => false
  /* No other type witnesses a failed primitive demand. */
  | _ => true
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
      Tuple([Unlabeled({ term: Tuple(es), _ }), lab, ...labs]),
    ) =>
    List.for_all(
      [lab, ...labs],
      ~f=
        fun
        | Unlabeled({ term: LabelLit(name), _ }) =>
          /* All three operations need a tuple, even if a module would
             support the same dots. Only omission needs the other names. */
          switch (kind) {
          | OmitLabels => !may_hide(es, name)
          | _ => true
          }
        /* Every requested label must be a bare label literal. */
        | _ => false,
    )
  /* All other shapes fail these demands. */
  | _ => false
  };

let accepts_input = (name, arg) =>
  switch (Ctx.lookup_var(Builtins.ctx_init(None), name)) {
  | Some({ custom_statics: Some(kind), _ }) => tuple_input(kind, arg)
  | Some({ typ, _ }) =>
    switch (Types.head(Typ.normalize(Builtins.ctx_init(None), typ))) {
    | Arrow(input, _) =>
      supplies(~from_lvs=String.equal(name, "from_lvs"), arg, input)
    /* No declaration of a demand cannot justify a stop. */
    | _ => true
    }
  | None => true
  };

/* Color operations inspect every channel, even under Fade. The
   constructor alone cannot supply a color with a hole in it. */
let builtin = (~complete, name, arg) =>
  Option.is_some(exhausted(name, arg))
  || (complete || !color_builtin(name))
  && accepts_input(name, arg);

/* A reported name must occur in at least two different pairs. */
let repeated = (name, pairs) =>
  List.count(pairs, ~f=(pair: Exp.t) =>
    switch (pair.term) {
    | Tuple(fields) =>
      Option.exists(TupleEntry.find("label", fields), ~f=label =>
        switch (DHExp.strip_ascriptions(label).term) {
        | Atom(String(s)) => String.equal(name, s)
        | _ => false
        }
      )
    | _ => false
    }
  )
  >= 2;

/* The operation and its operands must explain this particular error. */
let domain_error = (op: Exp.t, err: InvalidOperationError.t) => {
  let explained =
    switch (op.term) {
    | BinOp(op, { term: Atom(x), _ }, { term: Atom(y), _ }) =>
      arithmetic(op, x, y)
    | Ap(_, { term: BuiltinFun(name), _ }, arg) =>
      switch (name, arg.term, err) {
      | ("from_lvs", ListLit((pairs, _)), RepeatedLabel(label)) =>
        Option.some_if(repeated(label, pairs), err)
      | _ =>
        switch (exhausted(name, arg)) {
        | Some(_) as reason => reason
        | None => accepts_input(name, arg) ? outside_domain(name, arg) : None
        }
      }
    /* Nothing else is an operation on data. */
    | _ => None
    };
  Option.exists(explained, ~f=InvalidOperationError.equal(err));
};
