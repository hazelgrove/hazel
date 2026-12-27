/* Progress and preservation for all programs. As in POPL 2019, final
   means boxed value or indeterminate. In an evaluation context follow
   the indeterminate operand to its reason. Check ALL strict siblings,
   even after finding one. Branches and function bodies are not strict.
   No appeal to whether a step was offered. */
open Language;
module Types = Test_Statics_ElabTypes;

type reason =
  | Hole
  | Failed_cast(option((Exp.t, Typ.t)))
  | Marked
  | Unbound
  | Undefined_operation;

exception Not_final(Exp.t);

/* The arguments are evaluated eagerly. Either explanation suffices for
   the parent only once both children have been checked. */
let both = (left, right) =>
  switch (left) {
  /* A partial operation must never hide a failed cast in a sibling. */
  | Some(Undefined_operation) => Option.first_some(right, left)
  | Some(Hole | Failed_cast(_) | Marked | Unbound)
  | None => Option.first_some(left, right)
  };
let failed = Some(Failed_cast(None));

let typ = v =>
  Types.type_of(
    ~stage=Residual,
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

/* The arrow of a tuple builtin can ask for ? and still require a
   tuple or particular labels at run time. Check the unboxing demand. */
let missing_field = (name, v: Exp.t) =>
  Option.exists(Types.custom_builtin(name), ~f=((kind, _)) =>
    switch (kind, v.term) {
    | (ToLvs, Tuple(es)) =>
      List.exists(es, ~f=e => Option.is_none(TupleEntry.known_label_name(e)))
    | (OmitAllLabels, Tuple(_)) => false
    | (
        GroupByLabel,
        Tuple([
          Unlabeled({ term: ListLit((rows, _)), _ }),
          Unlabeled({ term: LabelLit(label), _ }),
        ]),
      ) =>
      List.exists(rows, ~f=row =>
        switch (Unboxing.unbox(TupleElementPivot(label), row)) {
        | Matches(_) => false
        | DoesNotMatch
        | IndetMatch => true
        }
      )
    | (
        SelectLabels | ProjectLabels | OmitLabels,
        Tuple([Unlabeled(t), lab, ...labs]),
      ) =>
      Poly.equal(kind, OmitLabels)
      && (
        switch (t.term) {
        | Tuple(_) => false
        | _ => true
        }
      )
      || List.exists(
           [lab, ...labs],
           ~f=
             fun
             | Unlabeled({ term: LabelLit(_), _ }) => false
             | _ => true,
         )
    | (
        ToLvs | OmitAllLabels | GroupByLabel | SelectLabels | ProjectLabels |
        OmitLabels,
        _,
      ) =>
      true
    }
  );

let has_mark = (info, f) =>
  List.exists(Statics.Map.error_ids(info), ~f=id =>
    List.exists(Info.marks_of(Id.Map.find_exn(info, id)), ~f)
  );

/* Substitution freshens ids and changes the bodies. Match a coverage
   error by the sequence of patterns, and a pattern error by its enclosing
   pattern (an erroneous label can have a mark of its own). */
let marked = (info: Statics.Map.t, ps) =>
  List.exists(
    Statics.Map.error_ids(info),
    ~f=id => {
      let same = List.equal(Equality.ignoring_ascriptions.pat, ps);
      let item = Id.Map.find_exn(info, id);
      let on_pattern = id =>
        Option.exists(Statics.Map.lookup_pat(id, info), ~f=pat =>
          List.mem(
            ps,
            pat.elab_term,
            ~equal=Equality.ignoring_ascriptions.pat,
          )
        );
      switch (Statics.Map.lookup_exp(id, info)) {
      | Some({ elab_term, _ }) =>
        switch (elab_term.term) {
        | Let(p, _, _)
        | Fun(p, _, _, _)
        | Theorem(p, _, _) => same([p])
        | Match(_, rs) => same(List.map(rs, ~f=fst))
        | _ => false
        }
      | None => List.exists([id, ...Info.ancestors_of(item)], ~f=on_pattern)
      };
    },
  );

let marked_projection = (info, name) =>
  List.exists(Statics.Map.error_ids(info), ~f=id =>
    switch (Statics.Map.lookup_exp(id, info)) {
    | Some({ user_term: { term: Dot(_, { term: Label(l), _ }), _ }, _ })
        when String.equal(name, l) =>
      List.exists(
        Info.marks_of(Id.Map.find_exn(info, id)),
        ~f=
          fun
          | DotOperatorRequiresTuple => true
          | _ => false,
      )
    | _ => false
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
  | (_, Unknown(_)) => raise(Not_final(e))
  | (BuiltinFun(_) | DeferredAp(_) | Constructor(_) | Asc(_), Arrow(_))
      when callable(v) => reason
  | (Constructor(_) | Asc(_), Poly(_))
      when Option.is_some(Ascriptions.cast_constructor(e)) => reason
  | (ListLit(_) | Cons(_), List(_)) => raise(Not_final(e))
  /* Even with a hole inside, a tuple cast must reach the fields
     whenever the labels settle their positions. */
  | (Tuple(es), Prod(ts)) =>
    switch (
      TupleEntry.line_up_all(
        List.map(es, ~f=TupleEntry.value_claim),
        List.map(ts, ~f=Typ.label_claim),
      )
    ) {
    | Fit(_) => raise(Not_final(e))
    | MayFit(_) => Some(Hole)
    | Misfit =>
      Option.is_some(
        TupleEntry.in_order_of_names(
          ~place=Typ.label_claim,
          ~entry=TupleEntry.value_claim,
          ts,
          es,
        ),
      )
        ? raise(Not_final(e)) : failed
    }
  | _ when Option.is_some(reason) => reason
  | _ when incompatible(v, t) => Some(Failed_cast(Some((v, t))))
  | _ => raise(Not_final(e))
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

let rec check = (~probe=false, info, e: Exp.t): option(reason) => {
  let go = check(~probe=false, info);
  let stuck = () => raise(Not_final(e));
  let needs =
    fun
    | None => stuck()
    | Some(_) as reason => reason;
  let all = List.fold(~init=None, ~f=(why, x) => both(why, go(x)));
  let fields = (~vacancies, entries) => {
    let values = List.map(entries, ~f=TupleEntry.value);
    let why =
      all(
        vacancies ? List.filter(values, ~f=v => !Exp.is_deferral(v)) : values,
      );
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
    /* A pattern tests the shape of the scrutinee. IndetMatch on
       a value is a failed unboxing, including a cast on the pattern. */
    | Some(false) => Option.first_some(why, failed)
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
    has_mark(
      info,
      fun
      | Free(y) => String.equal(x, y)
      | _ => false,
    )
      ? Some(Unbound) : stuck()
  | Constructor(c, None | Some(None)) =>
    has_mark(
      info,
      fun
      | FreeConstructor(d) => String.equal(c, d)
      | _ => false,
    )
      ? Some(Unbound) : stuck()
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
  /* A vacant slot is sampled on its own and in the argument tuple. */
  | Deferral(_) when probe => None
  | Tuple(es) => fields(~vacancies=probe, es)
  | DeferredAp(f, es) =>
    let why = both(go(f), fields(~vacancies=true, es));
    callable(f) ? why : Option.first_some(why, failed);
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
    | Constructor(_) => callable(f) ? why : Option.first_some(why, failed)
    | Fun(p, _, _, _) => patterns([p], v, why)
    | BuiltinFun(name) when missing_field(name, v) =>
      Option.first_some(why, failed)
    | BuiltinFun(name) when outside_domain(name, v) =>
      Some(Undefined_operation)
    | BuiltinFun(_)
    | DeferredAp(_)
    | Asc(_) when callable(f) =>
      switch (Option.map(typ(f), ~f=Types.head)) {
      | Some(Arrow(input, _)) when incompatible(v, input) => failed
      | _ => needs(why)
      }
    | _ => Option.first_some(why, failed)
    };
  | TypAp(f, _) =>
    let why = go(f);
    switch (Option.map(typ(f), ~f=Types.head)) {
    | Some(Poly(_)) => needs(why)
    | _ => Option.first_some(why, failed)
    };
  | Dot(v, l) =>
    let why = go(v);
    switch (l.term, v.term) {
    | (EmptyHole | MultiHole(_) | Invalid(_), _) => Some(Hole)
    | (ExplicitNonlabel, _) =>
      has_mark(
        info,
        fun
        | BadLabel(Label({ term: ExplicitNonlabel, _ })) => true
        | _ => false,
      )
        ? Some(Marked) : stuck()
    | (Label(name), Tuple(es)) =>
      let names = List.filter_map(es, ~f=TupleEntry.known_label_name);
      if (List.count(names, ~f=String.equal(name)) == 1) {
        stuck();
      } else if (has_mark(
                   info,
                   fun
                   | DuplicateLabel(l, _)
                   | LabelNotFound(_, l, _) => String.equal(l, name)
                   | _ => false,
                 )) {
        Some(Marked);
      } else {
        Option.first_some(why, failed);
      };
    | (Label(_), ListLit(_)) => stuck()
    | (Label(name), _) =>
      marked_projection(info, name)
        ? Some(Marked) : Option.first_some(why, failed)
    };
  | Cons(a, b, _) =>
    let why = go(b);
    ignore(go(a));
    switch (b.term) {
    | ListLit(_) => stuck()
    | _ => Option.first_some(why, failed)
    };
  | ListConcat(a, b, _)
  | TupleExtension(a, b) =>
    let why = both(go(a), go(b));
    switch (e.term, a.term, b.term) {
    | (ListConcat(_), ListLit(_), ListLit(_)) => stuck()
    | (TupleExtension(_), Tuple(left), Tuple(right)) =>
      TupleEntry.extension_may_collide(
        ~label_unknown=TupleEntry.label_unknown,
        left,
        right,
      )
        ? Some(Hole) : stuck()
    | _ => Option.first_some(why, failed)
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

type status =
  | Value
  | Indeterminate(reason)
  | Unexplained(Exp.t);

let classify = (~probe=false, info, e) =>
  try(
    switch (check(~probe, info, e)) {
    | None => Value
    | Some(why) => Indeterminate(why)
    }
  ) {
  | Not_final(stuck) => Unexplained(stuck)
  };
