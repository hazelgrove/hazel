/* Start at [check] below. Its match on e.term gives the rule for each
   form. None means a value, Some gives the reason, and Not_final points
   to the first unexplained stop. [classify] reports these three cases.

   As in Live Functional Programming with Typed Holes (POPL 2019), final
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
  | Undefined_operation
  | Proposition;

type evidence =
  | Rejected(Id.t, Exp.t)
  | Failed_ascription(Typ.t)
  | No_operator
  | No_result(InvalidOperationError.t);

exception Not_final(Exp.t);

/* The arguments are evaluated eagerly. Either explanation suffices for
   the parent only once both children have been checked. */
let both = (left, right) =>
  switch (left) {
  /* An undefined operation must never hide a failed demand in a
     strict sibling. */
  | Some(Undefined_operation | Proposition) => Option.first_some(right, left)
  | Some(Hole | Failed_cast | Marked | Unbound)
  | None => Option.first_some(left, right)
  };
let failed = Some(Failed_cast);

let has_mark = (info, f) =>
  List.exists(Statics.Map.error_ids(info), ~f=id =>
    List.exists(Info.marks_of(Id.Map.find_exn(info, id)), ~f)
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
          /* Only this mark explains projection on a non-tuple. */
          | _ => false,
      )
    /* The mark must be on a projection of this name. */
    | _ => false
    }
  );

/* A result has ids of its own, so the error is found by the name it is on, as
   it is in the program: any two holes are the same to the other comparisons. */
let marked_theorem = (info, name: Hyp.t) => {
  let written =
    Equality.equality({
      ...Equality.semantic_settings,
      exp_alpha: false,
      ignore_ascriptions: true,
      ignore_constructor_types: true,
      ignore_unknown_provenance: false,
    });
  Id.Map.exists(info, ~f=(i: Info.t) =>
    switch (i) {
    | InfoExp({
        program: { program_term: { term: Theorem(h, _, _), _ }, _ },
        _,
      }) =>
      Option.exists(Id.Map.find(info, Hyp.rep_id(h)), ~f=Info.is_error)
      && written.any(Hyp(h), Hyp(name))
    /* The mark must be on a theorem's name. */
    | _ => false
    }
  );
};

let arrow = t =>
  switch (Types.head(t)) {
  | Arrow(_) => true
  /* Only an arrow takes a value argument. */
  | _ => false
  };

let rec callable = (v: Exp.t) =>
  switch (v.term) {
  | Fun(_)
  | BuiltinFun(_)
  | DeferredAp(_) => true
  | Constructor(_, Some(Some(t))) => arrow(t)
  | Asc(v, t) => arrow(t) && callable(v)
  /* No other value can take an argument. */
  | _ => false
  };

let accepts_binders = (p, q) =>
  TPat.binds_any_number(p)
  || TPat.binds_any_number(q)
  || List.length(TPat.binders_of(p)) == List.length(TPat.binders_of(q));

let rec parameters = (v: Exp.t) =>
  switch (v.term) {
  | TypFun(p, _, _) => Some(p)
  | Constructor(_, Some(Some(schema))) =>
    switch (Typ.written_term(schema)) {
    | Poly(p, _) => Some(p)
    | _ => None
    }
  | Asc(v, t) =>
    switch (Types.head(t), parameters(v)) {
    | (Poly(q, _), Some(p)) when accepts_binders(p, q) =>
      Some(TPat.binds_any_number(p) ? q : p)
    /* A cast with incompatible arity stays stuck. */
    | _ => None
    }
  /* No other value takes types. */
  | _ => None
  };

/* Sealing checks names and type evidence, then casts the value members.
   A retained guard remembers which members a hole may have supplied. */
let signature = ty =>
  switch (Typ.written_term(ty)) {
  | Sig(s) => Some(s)
  | _ => None
  };
let guard = (t: Typ.t) =>
  switch (Typ.written_term(t)) {
  | Sig(Closed(s)) =>
    Option.first_some(
      ClosedSig.guard(s),
      Option.some_if(Typ.written_any_module(t), []),
    )
  /* Both an explicit guard and the unknown module view are encoded
     only by a closed signature. No other type can carry that evidence. */
  | _ => None
  };

/* A cast can put a value into one named field. An existing singleton
   with the wrong label can only be the field when that field may itself
   be a tuple. A recursive chain of labels with no end cannot be built. */
let lifts = (v: Exp.t, ~singleton, inner) => {
  /* T(T(Int)) visits the same family twice with different arguments.
     Count the allowed 16 unfoldings per family inside the outer label.
     Looking only for a repeated application would miss R(a) = (x=R([a])). */
  let rec finite = (seen, t) =>
    switch (Types.head(t)) {
    | Prod([Labeled(_, { term: Label(_), _ }, child)]) =>
      switch (Typ.recursive_site(Ctx.empty, t)) {
      | Some(h) =>
        List.count(seen, ~f=Id.equal(h)) < 16
        && finite([h, ...seen], child)
      | None => finite(seen, child)
      }
    /* Only one named field continues the chain. */
    | _ => true
    };
  let possible =
    switch (v.term) {
    | _ when singleton =>
      switch (Types.head(inner)) {
      | Prod(_)
      | Unknown(_) => true
      /* A tuple cannot provide this field. */
      | _ => false
      }
    | Module(items) => Option.is_some(Mod.value_bindings(items))
    | Atom(_)
    | DrvQuote(_)
    | LabelLit(_)
    | Fun(_)
    | BuiltinFun(_)
    | DeferredAp(_)
    | TypFun(_)
    | Tuple(_)
    | ListLit(_)
    | Cons(_)
    | Constructor(_, Some(Some(_))) => true
    | Ap(_, { term: Constructor(_, Some(Some(t))), _ }, _) => arrow(t)
    | Asc({ term: Module(_), _ }, ty) when Option.is_some(guard(ty)) =>
      true
    | Asc(_) => callable(v) || Option.is_some(parameters(v))
    /* An indeterminate term may still turn out to have the label. */
    | _ => false
    };
  possible && finite([], inner);
};

/* A cast that reveals the same outer form. Its parts may still have
   casts of their own, even when the outer form is visible. */
let reveals = (v: Exp.t, t: Typ.t, ty: Typ.term) =>
  switch (v.term, ty) {
  | (_, Unknown(_))
  | (Fun(_), Arrow(_))
  | (ListLit(_) | Cons(_) | ListConcat(_), List(_)) => true
  | (BuiltinFun(_) | DeferredAp(_), Arrow(a, b)) =>
    Typ.written_unknown(a) && Typ.written_unknown(b)
  | (TypFun(p, _, _), Poly(q, _)) => accepts_binders(p, q)
  | (Atom(a), Atom(cls)) => Atom.equal_cls(cls, Atom.cls_of_t(a))
  | (LabelLit(a), Label(b)) => String.equal(a, b)
  | (DrvQuote(_, a), DrvQuoteTy(b)) => DrvSort.equal(a, b)
  | (Constructor(_, Some(Some(s))), Sum(_)) =>
    Typ.is_consistent(Ctx.empty, s, t)
  | (Ap(_, { term: Constructor(_, Some(Some(schema))), _ }, _), Sum(_)) =>
    switch (Typ.written_term(schema)) {
    | Arrow(_, s) => Typ.is_consistent(Ctx.empty, s, t)
    | _ => false
    }
  | _ => false
  };

/* A function may keep a cast until it gets its argument. It is still
   a value, so another annotation can put it in a field. */
let waits = (v, ty: Typ.term) =>
  switch (ty) {
  | Arrow(_) => callable(v)
  | Poly(q, _) =>
    Option.exists(parameters(v), ~f=p => accepts_binders(p, q))
  | _ => false
  };

let pattern = {
  let passes = (v, t, ty) => reveals(v, t, ty) || waits(v, ty);
  let tuple_fields = FinalPattern.tuple_fields(~lifts, ~passes);
  FinalPattern.observe(~tuple_fields);
};

/* Free type variables must stand for themselves when deciding whether
   one cast can do the work of two. */
let variables = (a, b) =>
  List.fold(
    Typ.free_vars(a) @ Typ.free_vars(b), ~init=Ctx.empty, ~f=(ctx, x) =>
    Typ.bind_apart(ctx, Var(x) |> TPat.temp)
  );

/* A list remembers the last element type it was given. Combining casts
   is sound only if that type still says all the first one did. Check
   inputs in reverse order, since a function takes its argument through
   the outer cast first. A sum retains its combined constructor type. */
let keeps_lists = (ctx, first, last) => {
  let lists =
    Typ.somewhere(ty =>
      switch (Typ.written_term(ty)) {
      | List(_) => true
      | _ => false
      }
    );
  let rec keeps = (a: Typ.t, b: Typ.t) =>
    Typ.fast_equal(a, b)
    || !(lists(a) || lists(b))
    || (
      switch (Typ.written_term(a), Typ.written_term(b)) {
      | (Unknown(_), _)
      | (_, Unknown(_)) => true
      | (List(x), List(y)) => Typ.is_more_precise(ctx, y, x) && keeps(x, y)
      | (Arrow(x, u), Arrow(y, v)) => keeps(y, x) && keeps(u, v)
      | (Prod(xs), Prod(ys)) =>
        List.for_all2_exn(xs, ys, ~f=(x, y) =>
          !TupleEntry.label_unknown(x)
          && !TupleEntry.label_unknown(y)
          && keeps(TupleEntry.value(x), TupleEntry.value(y))
        )
      | (Poly(_, x), Poly(_, y)) => keeps(x, y)
      /* Do not chase two different recursive families through their lists. */
      | _ =>
        switch (Types.head(a), Types.head(b)) {
        | (Sum(_), Sum(_)) => true
        | _ => false
        }
      }
    );
  keeps(first, last);
};

/* Once a cast is known to have failed there will be no list to store
   an element type. A hole or a suspended check can still receive one. */
let rec settled = (v: Exp.t) => {
  let known = t =>
    !
      Typ.somewhere(
        ty =>
          switch (Typ.written_term(ty)) {
          | Prod(es) => List.exists(es, ~f=TupleEntry.label_unknown)
          | _ => false
          },
        t,
      );
  switch (v.term) {
  | Asc(x, t) => known(t) && settled(x)
  | Tuple(es) => !List.exists(es, ~f=TupleEntry.label_unknown)
  | Atom(_)
  | LabelLit(_)
  | ListLit(_)
  | Cons(_)
  | ListConcat(_)
  | Fun(_)
  | TypFun(_) => true
  | Constructor(_, Some(Some(t))) =>
    known(t) && !arrow(t) && Option.is_none(parameters(v))
  | Ap(_, { term: Constructor(_, Some(Some(t))), _ }, _) => known(t)
  | _ => false
  };
};

let composes = (v, first, last) => {
  let ctx = variables(first, last);
  let rec earlier = (e: Exp.t) =>
    switch (e.term) {
    | Asc(x, t) => Typ.fast_equal(t, last) || earlier(x)
    | _ => false
    };
  switch (Typ.meet(~labels_known=true, ctx, last, first)) {
  | Some(_) => settled(v) || keeps_lists(ctx, first, last)
  /* A return to an earlier failed demand drops the intervening casts. */
  | None => settled(v) && earlier(v)
  };
};

/* A member is available when the last item of that name has run. A
   hole can conceal a binding when we have gone through an unknown type. */
let available = (~through_unknown=false, items, name) =>
  List.find(List.rev(items), ~f=item =>
    through_unknown
    && Mod.is_value_hole(item)
    || List.mem(Mod.labels(item), name, ~equal=String.equal)
  )
  |> Option.exists(~f=Mod.has_run);

let missing = (items, s) => {
  let holes = Mod.holes(items);
  let names = List.concat_map(items, ~f=Mod.labels);
  let types = Mod.type_bindings(items);
  List.filter(Typ.sig_members(s), ~f=(m: Sig.member) =>
    !Sig.covers_member(holes, m)
    && (
      switch (m) {
      | Val(x, _) => !List.mem(names, x, ~equal=String.equal)
      | TypeAbstract(x, _)
      | TypeManifest(x, _) => !Map.mem(types, x)
      }
    )
  );
};

let fits_signature = (~known=?, ~assumed=[], items, s) => {
  let types = Mod.type_bindings(items);
  let after = (is_hole, binds) =>
    List.rev(items)
    |> List.take_while(~f=item => !is_hole(item))
    |> List.exists(~f=binds);
  let available_type = (known, x) =>
    known
    || after(Mod.is_type_hole, item =>
         Option.exists(Mod.type_name(item), ~f=String.equal(x))
       );
  /* A signature equation can use an abstract member. Recover the
     implementation from the actual items, including nested modules. */
  let rec definition = (items, path) =>
    switch (path) {
    | [] => None
    | [name] =>
      Option.map(Map.find(Mod.type_bindings(items), name), ~f=snd)
    | [first, ...rest] =>
      Option.bind(Mod.member(items, first), ~f=v =>
        switch (v.term) {
        | Module(inner)
        | Closure(_, { term: Module(inner), _ }) => definition(inner, rest)
        | _ => None
        }
      )
    };
  /* A seal erases the representation, but the signature retained on the
     erased member still gives the kind a later seal must respect. */
  let member_kind = (name, own: Typ.t) =>
    switch (Typ.written_term(own)) {
    | Unknown(Erased(ty)) =>
      switch (signature(ty)) {
      | Some(view) =>
        switch (Sig.lookup(Typ.sig_members(view), TypeRoot(name))) {
        | Abstract(_, _, params) => Sig.hidden_kind(params)
        | Missing
        | Manifest(_) => TypKind.Unknown
        }
      | None => Kinding.kind_of_typ(Ctx.empty, own)
      }
    | _ => Kinding.kind_of_typ(Ctx.empty, own)
    };
  let instance = Types.instance(definition(items));
  List.is_empty(missing(items, s))
  && List.for_all(
       Typ.sig_members(s),
       ~f=(m: Sig.member) => {
         let known =
           Option.for_all(known, ~f=List.exists(~f=Sig.same_kind(m)));
         switch (m) {
         | Val(x, _) =>
           known
           || after(Mod.is_value_hole, item =>
                List.mem(Mod.labels(item), x, ~equal=String.equal)
              )
         | TypeAbstract(x, params) =>
           available_type(known, x)
           && Option.for_all(Map.find(types, x), ~f=((_, own)) =>
                TypKind.consistent(
                  member_kind(x, own),
                  Sig.hidden_kind(params),
                )
              )
         | TypeManifest(x, ty) =>
           let ty = instance(ty);
           available_type(known, x)
           && Option.for_all(
                Map.find(types, x),
                ~f=((_, own)) => {
                  let ctx = variables(own, ty);
                  TypKind.consistent(
                    member_kind(x, own),
                    Kinding.kind_of_typ(ctx, ty),
                  )
                  && Option.is_some(
                       Typ.meet(~labels_known=true, ctx, own, ty),
                     )
                  && (
                    !List.mem(assumed, x, ~equal=String.equal)
                    || Typ.is_more_precise(ctx, own, ty)
                  );
                },
              );
         };
       },
     );
};

/* A cast on a primitive, a partial application or a constructor can
   wait for the argument. On data of the requested shape it must step,
   including when it has work to do inside the fields of a tuple. */
let cast = (~require_mark, e, v: Exp.t, t, reason) => {
  let steps = () => raise(Not_final(e));
  let blocked = () => {
    /* An indeterminate operand can keep a cast waiting. A tuple already
       has its shape, even when a field has stopped for another reason. */
    switch (reason, v.term) {
    | (None, _)
    | (_, Tuple(_)) =>
      /* The operand can itself be a function under casts. The mark
         must be on the value that is shown when those are hidden. */
      require_mark(List.last_exn(Exp.value_path(v)), Failed_ascription(t))
    | (Some(_), _) => ()
    };
    Option.first_some(reason, failed);
  };
  switch (v.term, Types.head(t)) {
  | (Module(items), Sig(s)) =>
    switch (guard(t)) {
    | Some([]) when !Mod.has_hole_item(items) => steps()
    | Some(_) => Some(Hole)
    | None
        when
          Option.is_some(Mod.value_bindings(items))
          && fits_signature(items, s) =>
      steps()
    | None => blocked()
    }
  | (Asc({ term: Module(items), _ }, ty), Sig(s))
      when Option.is_some(guard(ty)) =>
    let assumed = Option.value_exn(guard(ty));
    let known = Typ.sig_members(Option.value_exn(signature(ty)));
    Typ.written_any_module(t) || fits_signature(~known, ~assumed, items, s)
      ? steps() : blocked();
  | (Asc(_, first), _)
      when !Typ.has_hole_item(first) && composes(v, first, t) =>
    steps()
  | (Match(_) | Let(_), _) => steps()
  | (_, Prod(ts)) =>
    switch (
      FinalPattern.product(~lifts=lifts(v), ts, FinalPattern.entries(v), v)
    ) {
    | Ordered(_) => steps()
    | Undecided => Some(Hole)
    | Different => blocked()
    }
  | (_, ty) when reveals(v, t, ty) => steps()
  | (_, ty) when waits(v, ty) => reason
  /* The outer shapes disagree, or the operand itself is indeterminate. */
  | _ => blocked()
  };
};

/* One bare slot takes an argument on its own. Otherwise the argument
   must supply one field per slot, including the named ones. */
let supplies_slots = (es, arg: Exp.t) => {
  let vacant = List.filter(es, ~f=e => Exp.is_deferral(TupleEntry.value(e)));
  switch (vacant, arg.term) {
  | ([Unlabeled(_)], _) => true
  | (_, Tuple(vs)) => List.length(vacant) == List.length(vs)
  /* A tuple was required. */
  | _ => false
  };
};

/* A label hole on this side could change the extension only by
   acquiring a label on the other side that this side lacks. */
let may_hide = (here, there) =>
  List.exists(there, ~f=e =>
    switch (TupleEntry.label_status(e)) {
    | UnknownLabel => List.exists(here, ~f=TupleEntry.label_unknown)
    | Named(name) => FinalOps.may_hide(here, name)
    | NoLabel => false
    }
  );

let rec check = (~probe=false, ~require_mark, info, e: Exp.t): option(reason) => {
  let go = check(~require_mark, info);
  let stuck = () => raise(Not_final(e));
  let all = List.fold(~init=None, ~f=(why, x) => both(why, go(x)));
  let fields = (~vacancies, ~captured=false, entries) => {
    let values = List.map(entries, ~f=TupleEntry.value);
    let why =
      all(
        vacancies ? List.filter(values, ~f=v => !Exp.is_deferral(v)) : values,
      );
    if (List.exists(entries, ~f=TupleEntry.label_unknown)) {
      Some(Hole);
    } else {
      captured ? None : why;
    };
  };
  let rec patterns = (~site=Exp.rep_id(e), ps, v, why) =>
    switch (ps) {
    | [p, ...rest] =>
      switch (pattern(p, v)) {
      | Next => patterns(~site, rest, v, why)
      | Select => stuck()
      | Blocked => Option.first_some(why, failed)
      | ThroughHole =>
        /* Filling the hole can hand the value to a later alternative. */
        let possible = p =>
          switch (pattern(p, v)) {
          | Next => false
          | ThroughHole
          | Select
          | Blocked => true
          };
        List.exists(rest, ~f=possible) ? Some(Hole) : stuck();
      }
    | [] =>
      switch (why) {
      | Some(_) => why
      | None =>
        /* Every alternative was positively ruled out on a value.
           The displayed result must identify this very failure. */
        require_mark(e, Rejected(site, v));
        Some(Marked);
      }
    };
  let operation = (why, demand: FinalOps.demand) =>
    switch (why, demand) {
    | (Some(_), _) => why
    | (None, Ready) => stuck()
    | (None, Wrong_shape) => failed
    | (None, No_operator) =>
      require_mark(e, No_operator);
      Some(Marked);
    | (None, Open_label) => Some(Hole)
    };
  let bool = (v: Exp.t) =>
    switch (go(v), v.term) {
    | (None, Atom(Bool(_))) => stuck()
    /* Every other value fails the Boolean demand. */
    | (None, _) => failed
    | (Some(_) as why, _) => why
    };
  switch (e.term) {
  /* A livelit name has no value until it has a model and expands.
     An unexpanded name cannot supply e.g. a String to a cast. */
  | LivelitName(_)
  | EmptyHole
  | MultiHole(_)
  | Invalid(_) => Some(Hole)
  | Undefined =>
    /* Only a hole written in this program can explain undefined. */
    switch (
      Option.bind(IdTagged.place(e), ~f=id =>
        Statics.Map.lookup_exp(id, info)
      )
    ) {
    | Some({ user_term: { term: Undefined, _ }, _ }) => Some(Hole)
    | Some(_)
    | None => stuck()
    }
  /* A residual name needs a free-name mark for this very name.
     Other marks cannot explain a missing binding. */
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
  /* An operation without a result must have become an error hole. The
     error must be the one that its operands explain. [observe] asks for
     the marks of all error holes. */
  | DynamicErrorHole({ term: BinOp(Poly(_), a, b), _ }, Incomparable) =>
    /* A hole in either side could still settle it. */
    switch (both(go(a), go(b))) {
    | None when !FinalOps.comparable(a, b) && !FinalOps.labels_matter(a, b) =>
      Some(Undefined_operation)
    | None
    | Some(_) => stuck()
    }
  | DynamicErrorHole(op, err) =>
    /* A builtin can fail with an indeterminate argument, but only
       after all strict work in that argument has finished. */
    switch (op.term) {
    | Ap(_, { term: BuiltinFun(_), _ }, arg) => ignore(go(arg))
    /* The only other evidence accepted below is literal operands. */
    | _ => ()
    };
    if (FinalOps.domain_error(op, err)) {
      Some(Undefined_operation);
    } else {
      stuck();
    };
  /* A universal proposition has no computational interpretation.
     It is a proof obligation. */
  | Forall(_) => Some(Proposition)
  /* Every abbreviation must have been replaced, even beside a hole.
     A missing or ill-sorted abbreviation leaves a hole of its own. */
  | DrvQuote(drv, _) =>
    if (!List.is_empty(Drv.Any.quoted_names(drv))) {
      stuck();
    } else {
      Drv.Any.contains_hole(drv) ? Some(Hole) : None;
    }
  /* These values have no strict subterms. */
  | Atom(_)
  | Constructor(_, Some(Some(_)))
  | Fun(_)
  | TypFun(_)
  | BuiltinFun(_)
  | LabelLit(_) => None
  /* All elements and fields must be final. A hole in a label
     can also keep a tuple indeterminate. */
  | ListLit((vs, _)) => all(vs)
  /* A vacant slot is sampled on its own and in the argument tuple. */
  | Deferral(_) when probe => None
  | Tuple([_, _, ..._] as es)
      when
        !List.exists(es, ~f=TupleEntry.label_unknown)
        && List.exists(es, ~f=TupleEntry.is_explicit_nonlabel) =>
    /* Only a singleton needs the explicit _ to remain a tuple. */
    stuck()
  | Tuple(es) => fields(~vacancies=probe, es)
  /* A partial application waits for its slots even when the callee
     is a hole. Only filling the slots will demand a callable. */
  | DeferredAp(f, es) =>
    ignore(go(f));
    fields(~vacancies=true, ~captured=true, es);
  /* Check the operand first, then the cast rules above. */
  | Asc(v, t) => cast(~require_mark, e, v, t, go(v))
  /* A module runs in order. All the values already bound, and the
     first pending definition, must be final. A later definition still
     waits for the pattern, even if it could step on its own. */
  | Module(items) =>
    let rec check_items = (items: list(Mod.t)) =>
      switch (items) {
      | [] => None
      | [item, ...rest] =>
        switch (item.term) {
        | ModVal(_, v) => both(go(v), check_items(rest))
        | ModType(_) when !Mod.is_type_hole(item) => check_items(rest)
        | ModType(_)
        | EmptyHole
        | MultiHole(_) => both(Some(Hole), check_items(rest))
        | ModLet(p, v)
        | ModRenamed(_, p, v) =>
          let why = go(v);
          Pat.has_hole_binder(p)
            ? Some(Hole) : patterns(~site=Mod.rep_id(item), [p], v, why);
        /* An expression or an invalid item can be discarded. A
           submodule binding should have elaborated to ModLet. */
        | ModExp(_)
        | Invalid(_)
        | ModuleMod(_) => stuck()
        }
      };
    check_items(items);
  /* Only the guard or left operand is strict. A Bool selects
     the next step. Any other value fails the Boolean demand. */
  | If(v, _, _)
  | BinOp(Bool(And | Or), v, _) => bool(v)
  /* Other operators need all operands. On values they must step
     unless unboxing fails or the type has no such operator. */
  | UnOp(op, v) => operation(go(v), FinalOps.unary(op, v))
  | BinOp(op, a, b) =>
    operation(both(go(a), go(b)), FinalOps.binary(op, a, b))
  /* Only the scrutinee is strict. A matching pattern steps.
     Otherwise [patterns] checks unboxing, coverage and marks. */
  | Let(p, v, _) => patterns([p], v, go(v))
  | Match(v, rs) => patterns(List.map(rs, ~f=fst), v, go(v))
  /* Both parts must be final. A constructor can form a value.
     A function must accept the argument or have a reason to stop. */
  | Ap(_, f, v) =>
    let why = both(go(f), go(v));
    switch (f.term) {
    | Constructor(_) => callable(f) ? why : Option.first_some(why, failed)
    | Fun(p, _, _, _) => patterns(~site=Exp.rep_id(f), [p], v, why)
    | BuiltinFun(name) =>
      if (!FinalOps.builtin(name, v)) {
        Option.first_some(why, failed);
      } else {
        /* Outside its domain it must step too, to an error hole. */
        stuck();
      }
    | DeferredAp(_, es) =>
      if (List.exists(es, ~f=TupleEntry.label_unknown)) {
        Some(Hole);
      } else if (supplies_slots(es, v)) {
        stuck();
      } else {
        Option.first_some(why, failed);
      }
    | Asc(_) when callable(f) => stuck()
    /* All remaining values fail the function demand. */
    | _ => Option.first_some(why, failed)
    };
  /* Only a polymorphic value takes a type. It must then step. */
  | TypAp(f, _) =>
    let why = go(f);
    Option.is_some(parameters(f))
      ? stuck() : Option.first_some(why, failed);
  /* Check the receiver. A unique field or a list projection must
     step. Otherwise look for this label's hole, its specific mark
     or failure of the receiver to provide the field. */
  | Dot(v, l) =>
    let why = go(v);
    switch (l.term, v.term) {
    | (EmptyHole | MultiHole(_) | Invalid(_), _) => Some(Hole)
    | (ExplicitNonlabel, _) =>
      has_mark(
        info,
        fun
        | BadLabel(Label({ term: ExplicitNonlabel, _ })) => true
        /* This mark must refer to the explicit nonlabel. */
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
                   | LabelNotFound(l, _) => String.equal(l, name)
                   /* Only these marks explain a missing or repeated field. */
                   | _ => false,
                 )) {
        Some(Marked);
      } else {
        Option.first_some(why, failed);
      };
    | (Label(name), Module(items)) =>
      if (available(items, name)) {
        stuck();
      } else if (has_mark(
                   info,
                   fun
                   | ModuleMemberNotFound({ name: x, _ })
                   | ModuleMemberIsType(x) => String.equal(name, x)
                   | _ => false,
                 )) {
        Some(Marked);
      } else {
        Option.first_some(why, failed);
      }
    | (Label(name), Asc({ term: Module(items), _ }, t))
        when Typ.written_sig(t) =>
      let s = Option.value_exn(signature(t));
      let declared =
        Option.is_some(Sig.find_value(Typ.sig_members(s), name));
      let selects =
        switch (guard(t)) {
        | Some(_) => available(~through_unknown=!declared, items, name)
        | None =>
          declared && fits_signature(items, s) && available(items, name)
        };
      selects ? stuck() : Option.first_some(why, failed);
    | (Label(_), ListLit(_)) => stuck()
    /* No other value supports projection. */
    | (Label(name), _) =>
      marked_projection(info, name)
        ? Some(Marked) : Option.first_some(why, failed)
    };
  /* Check both parts of each collection operation. A cons needs
     a list tail, a concatenation two lists, an extension two tuples
     whose labels are settled. Other values fail these demands. */
  | Cons(a, b, _) =>
    let why = both(go(a), go(b));
    switch (b.term) {
    | ListLit(_) => stuck()
    /* Any non-list tail fails the list demand of cons. */
    | _ => Option.first_some(why, failed)
    };
  | ListConcat(a, b, _)
  | TupleExtension(a, b) =>
    let why = both(go(a), go(b));
    switch (e.term, a.term, b.term) {
    | (ListConcat(_), ListLit(_), ListLit(_)) => stuck()
    | (TupleExtension(_), Tuple(left), Tuple(right)) =>
      may_hide(left, right) || may_hide(right, left) ? Some(Hole) : stuck()
    | _ => Option.first_some(why, failed)
    };
  /* With a name the theorem must step. What is written in its place has an
     error of its own, or is a hole. */
  | Theorem(h, _, _) =>
    switch (h.term) {
    | Var(_) => stuck()
    | EmptyHole => Some(Hole)
    | MultiHole(_)
    | Invalid(_) =>
      if (marked_theorem(info, h)) {
        Some(Marked);
      } else if (Hyp.is_unfinished(h)) {
        Some(Hole);
      } else {
        stuck();
      }
    }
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
  | ModuleExp(_)
  | Deferral(_) => stuck()
  };
};

type status =
  | Value
  | Indeterminate(reason)
  | Unexplained(Exp.t);

/* First decide from the term alone which matches and casts failed.
   Even a mark on the exact node cannot justify a missed step. */
type observation = {
  status,
  required: list((Exp.t, evidence)),
};

/* Every error hole of a term, also in the body of a function, which is a
   value whatever is in it. A user sees none of them but by their marks. */
let error_holes = (e: Exp.t) => {
  let found = ref([]);
  let f_exp = (continue, e: Exp.t) => {
    switch (e.term) {
    | DynamicErrorHole(op, err) => found := [(e, op, err), ...found^]
    /* No other form is an error of the evaluation. */
    | _ => ()
    };
    continue(e);
  };
  ignore(Exp.map_term(~f_exp, e));
  found^;
};

let observe = (~probe=false, info, e): observation => {
  let holes = error_holes(e);
  let required = ref([]);
  let require_mark = (site, evidence) =>
    required := [(site, evidence), ...required^];
  let status =
    try({
      let why = check(~probe, ~require_mark, info, e);
      /* [check] does not go into functions. The operands must explain the
         error of a hole in one too. */
      List.iter(holes, ~f=((hole, _, _)) =>
        ignore(check(~require_mark, info, hole))
      );
      switch (why) {
      | None => Value
      | Some(why) => Indeterminate(why)
      };
    }) {
    | Not_final(stuck) => Unexplained(stuck)
    };
  {
    status,
    required:
      required^
      @ List.map(holes, ~f=((_, op, err)) => (op, No_result(err))),
  };
};

/* A failed cast marks the operand or the offending label itself. A
   missing case marks the match, with a pattern or the rejected value. An
   operation without a result is marked itself, with the error that it had.
   A mark on another field or a different failure cannot explain either. */
let classify = (~shown=Statics.Map.empty, { status, required }) => {
  let at = (id, f) =>
    Option.exists(Statics.Map.lookup(id, shown), ~f=i =>
      List.exists(Info.marks_of(i), ~f)
    );
  let wrong_label = (v: Exp.t) =>
    switch (v.term) {
    | Tuple(es) =>
      List.exists(
        es,
        ~f=
          fun
          | Labeled(_, { term: Label(name), _ } as l, _) =>
            at(
              Label.rep_id(l),
              fun
              | InvalidLabel(n, _) => String.equal(n, name)
              | _ => false,
            )
          | _ => false,
      )
    | _ => false
    };
  let covered = ((site, evidence)) => {
    switch (evidence) {
    | Rejected(id, v) =>
      at(
        id,
        fun
        | InexhaustiveMatch(_, Exp(w)) => Exp.fast_equal(v, w)
        | InexhaustiveMatch(_, Pat(_)) => true
        | _ => false,
      )
    | Failed_ascription(t) =>
      at(
        Exp.rep_id(site),
        fun
        | ExpectationMismatch(_) => true
        | ModuleMissingMembers(names) =>
          switch (site.term, Types.head(t)) {
          | (Module(items), Sig(s)) =>
            let ms = missing(items, s);
            !List.is_empty(ms)
            && List.equal(
                 String.equal,
                 names,
                 Sig.value_names(ms) @ Sig.type_names(ms),
               );
          | _ => false
          }
        | _ => false,
      )
      || wrong_label(site)
    | No_operator =>
      at(
        Exp.rep_id(site),
        fun
        | BadOperator(_) => true
        | _ => false,
      )
    | No_result(err) =>
      at(
        Exp.rep_id(site),
        fun
        | DynamicError(shown) => InvalidOperationError.equal(shown, err)
        | _ => false,
      )
    };
  };
  switch (List.find(required, ~f=x => !covered(x))) {
  | Some((site, _)) => Unexplained(site)
  | None => status
  };
};
