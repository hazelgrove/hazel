/* Progress and preservation for all programs. As in POPL 2019, final
   means boxed value or indeterminate. In an evaluation context follow
   the indeterminate operand to its reason. Check ALL strict siblings,
   even after finding one. Branches and function bodies are not strict.
   No appeal to whether a step was offered. */
open Language;
module Types = Test_Statics_ElabTypes;

type reason =
  | Hole
  | Failed_cast
  | Marked
  | Unbound
  | Undefined_operation;

exception Unexplained(Exp.t);

let both = Option.first_some;
let failed = Some(Failed_cast);

let typ = v =>
  Types.type_of(
    ~gradual=true,
    ~at=(_, _) => (),
    Lazy.force(Types.builtins),
    v,
  );
let incompatible = (d, target) =>
  Option.exists(typ(d), ~f=t => !Typ.is_consistent(Ctx.empty, t, target));

/* A conversion such as int_of_string("a") has no value exactly where
   the primitive's domain excludes its argument. */
let outside_domain = (name, arg: Exp.t) =>
  switch (
    List.Assoc.find(
      Atom.converter_builtins @ Operators.builtins,
      name,
      ~equal=String.equal,
    ),
    arg.term,
  ) {
  | (Some(OneFun(k, _, f)), Atom(x)) =>
    Option.exists(Atom.unbox(k, x), ~f=x => Result.is_error(f(x)))
  | (
      Some(TwoFun(k, l, _, f)),
      Tuple([
        Unlabeled({ term: Atom(x), _ }),
        Unlabeled({ term: Atom(y), _ }),
      ]),
    ) =>
    Option.exists(Atom.unbox(k, x), ~f=x =>
      Option.exists(Atom.unbox(l, y), ~f=y => Result.is_error(f(x, y)))
    )
  | _ => false
  };

/* A returned term has fresh ids. A coverage mark belongs to these
   patterns, in this order, even after substitution into the bodies. */
let marked = (info: Statics.Map.t, ps) =>
  List.exists(Statics.Map.error_ids(info), ~f=id =>
    switch (Statics.Map.lookup_exp(id, info)) {
    | Some({ elab_term, _ }) =>
      let same = List.equal(Equality.ignoring_ascriptions.pat, ps);
      switch (elab_term.term) {
      | Let(p, _, _)
      | Fun(p, _, _, _)
      | Theorem(p, _, _) => same([p])
      | Match(_, rs) => same(List.map(rs, ~f=fst))
      | _ => false
      };
    | None =>
      Option.exists(Statics.Map.lookup_pat(id, info), ~f=pat =>
        List.mem(ps, pat.elab_term, ~equal=Equality.ignoring_ascriptions.pat)
      )
    }
  );

let rec callable = (d: Exp.t) =>
  switch (d.term) {
  | Fun(_)
  | BuiltinFun(_)
  | DeferredAp(_) => true
  | Constructor(_) =>
    Option.exists(DHExp.constructor_type(d), ~f=t => Typ.is_arrow(t))
  | Asc(v, t) => Typ.is_arrow(t) && callable(v)
  | _ => false
  };

/* A cast on a primitive, a partial application or a constructor can
   wait for the argument. A lambda's cast goes into its body. */
let cast = (e, v: Exp.t, t, reason) =>
  switch (v.term, Types.head(t)) {
  | (_, Unknown(_)) => raise(Unexplained(e))
  | (BuiltinFun(_) | DeferredAp(_) | Constructor(_) | Asc(_), Arrow(_))
      when callable(v) => reason
  | (Constructor(_) | Asc(_), Poly(_))
      when Option.is_some(Ascriptions.cast_constructor(e)) => reason
  | (ListLit(_) | Cons(_), List(_)) => raise(Unexplained(e))
  | _ when Option.is_some(reason) => reason
  | (Tuple(_), Prod(fields))
      when List.exists(fields, ~f=TupleEntry.label_unknown) =>
    Some(Hole)
  | _ when incompatible(v, t) => failed
  | _ => raise(Unexplained(e))
  };

/* Check the operation recorded inside an error hole. It was run
   already, so its arguments must witness this very domain error. */
let domain_error = (op: Exp.t, err) => {
  let gives =
    fun
    | Error(why) => InvalidOperationError.equal(why, err)
    | Ok(_) => false;
  switch (op.term) {
  | BinOp(op, { term: Atom(x), _ }, { term: Atom(y), _ }) =>
    switch (Operators.semantics_of_bin_op(op)) {
    | Defined(k, l, _, f) =>
      Option.exists(Atom.unbox(k, x), ~f=x =>
        Option.exists(Atom.unbox(l, y), ~f=y => gives(f(x, y)))
      )
    | DefinedPoly(_)
    | Undefined(_) => false
    }
  | UnOp(op, { term: Atom(x), _ }) =>
    switch (Operators.semantics_of_un_op(op)) {
    | Defined(k, _, f) =>
      Option.exists(Atom.unbox(k, x), ~f=x => gives(f(x)))
    | Undefined(_) => false
    }
  | Ap(_, { term: BuiltinFun(name), _ }, v) =>
    Option.exists(Util.VarMap.lookup(Builtins.forms_init, name), ~f=f =>
      switch (f(v)) {
      | Some({ term: DynamicErrorHole(_, why), _ }) =>
        InvalidOperationError.equal(why, err)
      | _ => false
      }
    )
  | _ => false
  };
};

let rec check = (info, e: Exp.t): option(reason) => {
  let go = check(info);
  let stuck = () => raise(Unexplained(e));
  let needs =
    fun
    | None => stuck()
    | Some(_) as reason => reason;
  let all = List.fold(~init=None, ~f=(why, x) => both(why, go(x)));
  let fields = entries => {
    let values = List.map(entries, ~f=TupleEntry.value);
    let why = all(List.filter(values, ~f=v => !Exp.is_deferral(v)));
    List.exists(entries, ~f=TupleEntry.label_unknown) ? Some(Hole) : why;
  };
  let patterns = (ps, v, why) =>
    switch (
      List.find_map(ps, ~f=p =>
        switch (PatternMatch.matches(Sample.no_targets, p, v).matches) {
        | Matches(_) => Some(true)
        | IndetMatch => Some(false)
        | DoesNotMatch => None
        }
      )
    ) {
    | Some(true) => stuck()
    | Some(false) => both(why, failed)
    | None => marked(info, ps) ? Some(Marked) : needs(why)
    };
  let bool = (v: Exp.t) =>
    switch (go(v), v.term) {
    | (None, Atom(Bool(_))) => stuck()
    | (None, _) => failed
    | (Some(_) as why, _) => why
    };
  switch (e.term) {
  | EmptyHole
  | MultiHole(_)
  | Invalid(_)
  | Undefined => Some(Hole)
  | Var(x) =>
    Option.is_none(Environment.lookup(Builtins.env_init, x))
      ? Some(Unbound) : stuck()
  | Constructor(_, None | Some(None)) => Some(Unbound)
  | DynamicErrorHole(op, err) =>
    if (domain_error(op, err)) {
      Some(Undefined_operation);
    } else {
      stuck();
    }
  /* A universal proposition has no computational interpretation.
     It is a proof obligation, not a finite loop. */
  | Forall(_) => Some(Undefined_operation)
  | DrvQuote(drv, _) =>
    Drv.Any.contains_hole(drv)
      ? Some(Hole) : Types.check_quotes(drv) ? None : stuck()
  | Atom(_)
  | Constructor(_, Some(Some(_)))
  | Fun(_)
  | TypFun(_)
  | BuiltinFun(_)
  | LabelLit(_)
  | LivelitName(_)
  | ProofObject(_) => None
  | ListLit((vs, _)) => all(vs)
  | Tuple(es) => fields(es)
  | DeferredAp(f, es) =>
    let why = both(go(f), fields(es));
    callable(f) ? why : both(why, failed);
  | Asc(v, t) => cast(e, v, t, go(v))
  | If(v, _, _)
  | BinOp(Bool(And | Or), v, _) => bool(v)
  | UnOp(op, v) =>
    switch (go(v), Operators.semantics_of_un_op(op), v.term) {
    | (Some(_) as why, _, _) => why
    | (None, Defined(k, _, _), Atom(x))
        when Option.is_some(Atom.unbox(k, x)) =>
      stuck()
    | (None, Defined(_), _) => failed
    | (None, Undefined(_), _) => Some(Undefined_operation)
    }
  | BinOp(op, a, b) =>
    switch (
      both(go(a), go(b)),
      Operators.semantics_of_bin_op(op),
      a.term,
      b.term,
    ) {
    | (Some(_) as why, _, _, _) => why
    | (None, Defined(k, l, _, _), Atom(x), Atom(y))
        when
          Option.is_some(Atom.unbox(k, x))
          && Option.is_some(Atom.unbox(l, y)) =>
      stuck()
    | (None, Defined(_), _, _) => failed
    | (None, DefinedPoly(_), _, _) =>
      DHExp.ty_comparable(a, b) ? stuck() : Some(Undefined_operation)
    | (None, Undefined(_), _, _) => Some(Undefined_operation)
    }
  | Let(p, v, _) => patterns([p], v, go(v))
  | Match(v, rs) => patterns(List.map(rs, ~f=fst), v, go(v))
  | Ap(_, f, v) =>
    let why = both(go(f), go(v));
    switch (f.term) {
    | Constructor(_) => callable(f) ? why : both(why, failed)
    | Fun(p, _, _, _) => patterns([p], v, why)
    | BuiltinFun(name) when outside_domain(name, v) =>
      Some(Undefined_operation)
    | BuiltinFun(_)
    | DeferredAp(_)
    | Asc(_) when callable(f) =>
      switch (Option.map(typ(f), ~f=Types.head)) {
      | Some(Arrow(input, _)) when incompatible(v, input) => failed
      | _ => needs(why)
      }
    | _ => both(why, failed)
    };
  | TypAp(f, _) =>
    let why = go(f);
    switch (Option.map(typ(f), ~f=Types.head)) {
    | Some(Poly(_)) => needs(why)
    | _ => both(why, failed)
    };
  | Dot(v, l) =>
    let why = go(v);
    switch (l.term, v.term) {
    | (EmptyHole | MultiHole(_) | Invalid(_), _) => Some(Hole)
    | (ExplicitNonlabel, _) => Some(Marked)
    | (Label(name), Tuple(es)) =>
      switch (
        List.count(es, ~f=entry =>
          Option.equal(
            String.equal,
            TupleEntry.known_label_name(entry),
            Some(name),
          )
        )
      ) {
      | 1 => stuck()
      | 0 => both(why, failed)
      | _ => Some(Marked)
      }
    | (Label(_), ListLit(_)) => stuck()
    | (Label(_), _) => both(why, failed)
    };
  | Cons(a, b, _) =>
    let why = go(b);
    ignore(go(a));
    switch (b.term) {
    | ListLit(_) => stuck()
    | _ => both(why, failed)
    };
  | ListConcat(a, b, _)
  | TupleExtension(a, b) =>
    let why = both(go(a), go(b));
    switch (e.term, a.term, b.term) {
    | (ListConcat(_), ListLit(_), ListLit(_)) => stuck()
    | (TupleExtension(_), Tuple(_), Tuple(_)) => needs(why)
    | _ => both(why, failed)
    };
  | Theorem(p, _, _) => marked(info, [p]) ? Some(Marked) : stuck()
  | Parens(_)
  | Projector(_)
  | Closure(_)
  | Filter(_)
  | FixF(_)
  | Seq(_)
  | Use(_)
  | TyAlias(_)
  | Test(_)
  | HintedTest(_)
  | Module(_)
  | ModuleExp(_)
  | Deferral(_) => stuck()
  };
};

let unexplained = (info, e) =>
  try(
    {
      ignore(check(info, e));
      None;
    }
  ) {
  | Unexplained(v) => Some(v)
  };
