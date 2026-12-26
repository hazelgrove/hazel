/* Ascription Transitions */
open Util.OptUtil.Syntax;

/*
 Handles the transition of type ascriptions.
 In the case of a stuck ascription, it will return None.

 Ascriptions should be propagated inside of expressions when consistent.
 e.g. [1, 2] : [Int] -> [1 : Int, 2 : Int]

 ID PRESERVATION FOR PROBES:
 When an ascription transition transforms an expression, we preserve the original
 expression's ID. This is critical for the probe system, which tracks expressions
 by ID in probe_map.

 The general principle: any case that returns Some(...) should preserve the ID of
 the expression being ascribed (`e` from the outer `Asc(e, t)` pattern). We do this
 either by returning `Some(e)` directly, or by using `IdTagged.fast_copy(DHExp.rep_id(e), ...)`
 when constructing a new expression structure.
 */
/* What two types say together, which has to hold however the label holes of the
   program are filled: a cast that goes through must still go through then. So
   types that differ in a label hole do not meet yet, and a cast between them
   waits. The same hole on both sides is no difference. */
let meet_for_good = (ty1: Typ.t, ty2: Typ.t): option(Typ.t) =>
  Typ.meet(~labels_known=true, Ctx.empty, ty1, ty2);

/* Whether pushing an ascription through a list's or tuple's parts gave
   back the very same parts. Then the value already had the type -- plain
   data, well typed, no function to wrap -- and the push gives the value
   itself rather than a copy of it: no new nodes, and the same objects for
   anything downstream that keeps values by identity. Only a recursive
   push (transition_multiple) can give a part back unchanged; a stepwise
   one wraps each part in a new ascription. */
let unchanged = (ds: list('a), ds': list('a)): bool =>
  List.for_all2_exn(ds, ds', ~f=(d, d') => phys_equal(d, d'));

/* Unroll [ty] and unfold a higher-kinded recursive family applied at
   arguments (`(rec L -> abs a -> …)(Int)`) until the head is neither, so
   a value of a parameterized recursive type exposes its sum like any
   other recursive type. As many unfoldings as statics takes to find the
   sum (`Typ.get_sum_constructors`, through the same
   `Typ.unfold_recursive`): `type T = F(T(Int), _)` with `F` recursive
   unfolds at `Bool` to `F(T(Int), Bool)`, which unfolds again, so a match
   statics accepts on a `T(Bool)` is not stuck. */
let unroll = (ty: Typ.t): option(Typ.t) =>
  Typ.unfold_recursive(Ctx.empty, ty);

/* Whether [ty_rec], unrolled, meets [ty] for good. A self-loop has no
   unrolling and meets nothing. */
let unrolled_consistent = (ty_rec: Typ.t, ty: Typ.t): bool =>
  Option.exists(unroll(ty_rec), ~f=ty_rec =>
    Option.is_some(meet_for_good(ty_rec, ty))
  );

/* What a constructor's own type becomes where it is ascribed another: it is the
   same if it says all that the other does, and what the two say together if
   not. The value then has the type it was ascribed: `None` of type `Option(?)`
   at `Option(Int -> Int)` holds functions from there on, which `==` looks at.
   So the two have to meet for good, also in a part that the constructor does not
   use: `None` has the labels of its type, as `Some` has. */
type refinement =
  | Same
  | To(Typ.t);

/* The refinement of a constructor's own type [ty_con] by [ty], the type it is
   ascribed; None if the two, unrolled, do not meet for good: the question the
   constructor arms of [transition] ask. Every constructor application the
   evaluator ascribes asks it of two copies of the same sum type, a full meet
   each time; the copies are fresh objects, so only their Merkle hashes
   (TypHash) recognize them, and the answer is remembered by the two hashes.
   The context is always Ctx.empty, and whether types meet, and the meet but
   for how a `?` in it came about, ignore an Unknown's provenance, as the hash
   does, so the answer depends only on the two hashes. The memo holds answers
   to this one question, so the question is fixed here rather than passed in.
   Past 4096 pairs the table is dropped whole and refilled.

   VALID for good: in the empty context a name means nothing but itself, and
   embedded types have no aliases in them (StaticsBase.embedded_typ). The type of
   a refinement has the ids of the first pair, which are temporary ones. */
let refinement_memo: Hashtbl.t((TypHash.t, TypHash.t), option(refinement)) =
  Hashtbl.Poly.create(~size=64, ());
let refinement = (ty_con: Typ.t, ty: Typ.t): option(refinement) => {
  let compute = () => {
    let* _ = unroll(ty);
    let* _ = unroll(ty_con);
    let+ met = meet_for_good(ty_con, ty);
    Typ.is_more_precise(Ctx.empty, ty_con, ty) ? Same : To(met);
  };
  switch (TypHash.hash(ty_con), TypHash.hash(ty)) {
  | (Some(ha), Some(hb)) =>
    if (Hashtbl.length(refinement_memo) > 4096) {
      Hashtbl.clear(refinement_memo);
    };
    Hashtbl.find_or_add(refinement_memo, (ha, hb), ~default=compute);
  | (None, _)
  | (_, None) => compute()
  };
};
let consistent_by_hash = (ty_con: Typ.t, ty: Typ.t): bool =>
  Option.is_some(refinement(ty_con, ty));

/* Whether [d] is a constructor that takes no argument. */
let is_nullary = (d: DHExp.t): bool =>
  switch (DHExp.term_of(d)) {
  | Constructor(_, Some(Some(ty))) =>
    switch (Option.map(unroll(ty), ~f=Typ.term_of)) {
    | Some(Arrow(_) | Poly(_)) => false
    /* Its own type is that of the value. */
    | _ => true
    }
  /* A free one is not known to take none. */
  | _ => false
  };

/* A function under a cast that stays on it, with the argument and result type it
   is cast to: a builtin, a partial application or a constructor, which have no
   body to put the cast in. The type can be a recursive one that unrolls to a
   function type, as `F` is in `type F = Int -> F`. */
let cast_function = (d: DHExp.t): option((DHExp.t, Typ.t, Typ.t)) =>
  switch (DHExp.term_of(d)) {
  /* No function: its cast has failed, and stays. */
  | Asc(d, _) when is_nullary(d) => None
  | Asc(d, ty) =>
    switch (Option.map(unroll(ty), ~f=Typ.term_of)) {
    | Some(Arrow(t1, t2)) => Some((d, t1, t2))
    /* A cast to a type of any other form is no function's. */
    | Some(_)
    | None => None
    }
  /* Nothing else is a cast. */
  | _ => None
  };

/* What `typfun tp -> e` binds where it is cast to `poly tp' -> ty'`, and the type
   [e] is cast to there. As in Typ.shared_binders, what matches is element-wise,
   and binders of which one side does not say the number are the other's. A
   binder that the `typfun` does not name is the `poly`'s, so that the cast says
   of its argument what the type says. None if the numbers differ. */
let binders_for_cast =
    (tp: TPat.t, tp': TPat.t, ty': Typ.t): option((TPat.t, Typ.t)) => {
  let (binders, binders') = (TPat.binders_of(tp), TPat.binders_of(tp'));
  if (List.length(binders) == List.length(binders')) {
    let names = TPat.tyvars_of(tp);
    let (_, binders) =
      List.fold_map(
        List.zip_exn(binders, binders'),
        ~init=names @ TPat.tyvars_of(tp'),
        ~f=(taken, (b, b')) =>
        switch (TPat.tyvar_of_utpat(b), TPat.tyvar_of_utpat(b')) {
        | (None, Some(x)) when List.mem(names, x, ~equal=TyVar.equal) =>
          let x = TyVar.fresh(~taken=List.mem(taken, ~equal=TyVar.equal), x);
          ([x, ...taken], TPat.rename(x, b'));
        | (None, Some(_)) => (taken, b')
        | (Some(_), _)
        | (None, None) => (taken, b)
        }
      );
    let args =
      List.map(binders, ~f=b =>
        switch (TPat.tyvar_of_utpat(b)) {
        | Some(x) => Var(x) |> Typ.temp
        | None => Unknown(Internal) |> Typ.temp
        }
      );
    let tp =
      switch (binders) {
      | [b] => b
      | binders => Tuple(binders) |> TPat.fresh
      };
    Some((tp, Typ.subst_many(args, binders', ty')));
  } else if (TPat.binds_any_number(tp)) {
    Some((tp', ty'));
  } else if (TPat.binds_any_number(tp')) {
    Some((tp, ty'));
  } else {
    None;
  };
};

/* As cast_function, for a constructor that takes types: their binders, and the
   type that it is cast to under them. */
let rec cast_constructor = (d: DHExp.t): option((DHExp.t, TPat.t, Typ.t)) =>
  switch (DHExp.term_of(d)) {
  | Asc(d, ty) =>
    let* tp =
      switch (DHExp.constructor_type(d)) {
      | Some({ term: Poly(tp, _), _ }) => Some(tp)
      /* It may be under another cast. */
      | _ => Option.map(cast_constructor(d), ~f=((_, tp, _)) => tp)
      };
    let* ty = unroll(ty);
    switch (Typ.term_of(ty)) {
    | Poly(tp', body) =>
      let+ (tp, body) = binders_for_cast(tp, tp', body);
      (d, tp, body);
    /* A cast to a type of any other form has failed, and stays. */
    | _ => None
    };
  /* Nothing else is a cast. */
  | _ => None
  };

/* Whether [d] is a constructor or a builtin under casts to types of functions,
   which stay on it: a value, unlike any other term under a cast. */
let rec is_cast_callable = (d: DHExp.t): bool =>
  (Option.is_some(cast_function(d)) || Option.is_some(cast_constructor(d)))
  && (
    switch (DHExp.term_of(d)) {
    | Asc({ term: BuiltinFun(_), _ }, _) => true
    | Asc(d, _) =>
      Option.is_some(DHExp.constructor_type(d)) || is_cast_callable(d)
    /* Nothing else is a cast. */
    | _ => false
    }
  );

/* The values that a value is made of, or None for a term that is no value yet,
   such as a call or a hole */
let rec parts_of_value = (d: DHExp.t): option(list(DHExp.t)) =>
  switch (DHExp.term_of(d)) {
  | Tuple(es) => Some(List.map(es, ~f=TupleEntry.value))
  | ListLit(ds) => Some(ds)
  | Cons(d1, d2) => Some([d1, d2])
  | Atom(_)
  | Fun(_)
  | TypFun(_)
  | BuiltinFun(_)
  | LabelLit(_)
  | DrvQuote(_)
  | ProofObject(_)
  | DeferredAp(_) => Some([])
  /* A meta constructor stands for any term (Equality) */
  | Constructor(name, _) =>
    String.is_prefix(name, ~prefix="$") ? None : Some([])
  | Ap(_, { term: Constructor(name, _), _ }, d) =>
    String.is_prefix(name, ~prefix="$") ? None : Some([d])
  | Closure(_, d) => parts_of_value(d)
  /* A function may have its own type with it, as a constructor and a partial
     application have. Any other cast has failed. */
  | Asc(_) => is_function(d) ? Some([]) : None
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | DynamicErrorHole(_)
  | Deferral(_)
  | Undefined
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
  | If(_)
  | Seq(_)
  | Test(_)
  | HintedTest(_)
  | Filter(_)
  | Parens(_)
  | Projector(_)
  | ListConcat(_)
  | UnOp(_)
  | BinOp(_)
  | Match(_)
  | TupleExtension(_)
  | Module(_)
  | ModuleExp(_) => None
  }
and is_function = (d: DHExp.t): bool =>
  switch (DHExp.term_of(d)) {
  | Closure(_, d) => is_function(d)
  | Asc(fn, _) =>
    is_cast_callable(d)
    || Option.is_some(cast_function(d))
    && is_function(fn)
  | Fun(_)
  | BuiltinFun(_)
  | DeferredAp(_)
  | Constructor(_) => true
  /* None of these is called as it is. */
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | DynamicErrorHole(_)
  | Deferral(_)
  | Undefined
  | Atom(_)
  | DrvQuote(_)
  | ListLit(_)
  | TypFun(_)
  | Tuple(_)
  | LabelLit(_)
  | Dot(_)
  | LivelitName(_)
  | Var(_)
  | Let(_)
  | Theorem(_)
  | ProofObject(_)
  | Forall(_)
  | FixF(_)
  | TyAlias(_)
  | Use(_)
  | Ap(_)
  | TypAp(_)
  | If(_)
  | Seq(_)
  | Test(_)
  | HintedTest(_)
  | Filter(_)
  | Parens(_)
  | Projector(_)
  | Cons(_)
  | ListConcat(_)
  | UnOp(_)
  | BinOp(_)
  | Match(_)
  | TupleExtension(_)
  | Module(_)
  | ModuleExp(_) => false
  };

/* Whether [ty] is a recursive type, or a recursive family at its arguments. */
let is_recursive = (ty: Typ.t): bool =>
  Typ.weak_head_normalize(Ctx.empty, ty)
  |> Typ.recursive_head
  |> Option.is_some;

/* Whether a cast of the constructor [d], which takes an argument or a type, to
   [ty] says nothing that it does not: it is then neither shown nor kept beside
   the one to its own type. */
let says_nothing_new = (d: DHExp.t, ty: Typ.t): bool =>
  switch (DHExp.constructor_type(d)) {
  | Some({ term: Arrow(_) | Poly(_), _ } as own) =>
    Option.is_some(meet_for_good(own, ty))
    && Typ.is_more_precise(Ctx.empty, own, ty)
  | Some(_)
  | None => false
  };

/* Whether a value cast to a tuple type of one labeled entry, `field`, is that
   entry's value: 1 at (a=Int) is (a=1). Statics lifts a value by its type; one
   whose type it did not know is lifted here, by the same rule
   (Statics.uexp_to_info_map): any value but a tuple of one entry that is, or
   may yet be, the field itself, or that only has the wrong label for it. A
   term that is no value yet may still turn out to be the tuple, so it waits. A
   function goes into the tuple with its closure and its type. */
let is_value_of_field = (field: TupleEntry.t(Typ.t), d: DHExp.t): bool =>
  switch (DHExp.term_of(d)) {
  | Tuple([entry]) =>
    !
      TupleEntry.may_line_up(
        Typ.label_claim(field),
        TupleEntry.value_claim(entry),
      )
    && !
         LabeledTupleStaticsHelpers.is_no_tuple(
           Ctx.empty,
           TupleEntry.value(field),
         )
  /* any other form */
  | _ => Option.is_some(parts_of_value(d))
  };

/* Whether nothing in `d` is still to run or to be filled in, nor is a cast that
   failed. What a function does when it is called is not looked at. */
let rec is_finished = (d: DHExp.t): bool =>
  switch (DHExp.term_of(d)) {
  | Tuple(es) when List.exists(es, ~f=TupleEntry.label_unknown) => false
  /* any other form */
  | _ => Option.exists(parts_of_value(d), ~f=List.for_all(~f=is_finished))
  };

/* Values already found to have a type, by the type's hash. A push
   through a value that already has the type gives the value back, but it
   still walks all of it. A value is pushed through at every call of a
   function whose parameter is annotated (`fun x : T -> ...`), so one value
   given to several such functions is walked at each, and a recursive one
   over a list is given the list's tail each time, so the walks over one
   list add up to the square of its length. (A function annotated at its
   let, `let f : A -> B = fun x -> ...`, is not pushed through on its
   recursive calls.) Values are immutable, so once a walk gives a value
   back, that value has the type for good, and the next push through it is
   one lookup.

   Mostly these are data values, but any term a push gives back unchanged
   is remembered: anything at `?`, and a BinOp, UnOp or Test whose
   ascription step drops. Terms are immutable too, so that is as sound.

   Keyed by the value's term, which a variable lookup keeps when it copies
   the value's outer record (fast_copy). A list's tail is a new ListLit
   (Unboxing) around the same OCaml list cells, so a list is keyed by its
   cells, and when a list has the type, so has every tail of it. The
   context is always Ctx.empty, as for refinement_memo, so the answer
   depends only on the value and the type's hash. Like refinement_memo, it
   assumes two different types never share a hash (TypHash): a collision
   would let a value remembered at one type pass unchanged at the other.

   The table lives for the whole session, across evaluations and editors;
   entries die with their keys. forget_known_types empties it. */
let has_type: Util.IdentityTable.t(Obj.t, list(TypHash.t)) =
  Util.IdentityTable.create();
let forget_known_types = (): unit => Util.IdentityTable.clear(has_type);
/* Only values with parts are remembered: an atom, a label or a bare
   constructor is checked in one match, cheaper than a lookup, and
   remembering every number in a picture's points cost more than it saved
   in Firefox (the livelits branch's woods picture). */
let type_key = (d: DHExp.t): option(Obj.t) => {
  let term = DHExp.term_of(d);
  switch (term) {
  | ListLit([_, ..._] as ds) => Some(Obj.repr(ds))
  | ListLit([])
  | Atom(_)
  | LabelLit(_)
  | Constructor(_) => None
  /* Immediates: a WeakMap cannot key them. */
  | EmptyHole
  | Undefined => None
  | Invalid(_)
  | MultiHole(_)
  | DynamicErrorHole(_)
  | Deferral(_)
  | DrvQuote(_)
  | Fun(_)
  | TypFun(_)
  | Tuple(_)
  | Dot(_)
  | LivelitName(_)
  | Var(_)
  | Let(_)
  | Theorem(_)
  | ProofObject(_)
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
  | Asc(_)
  | Module(_)
  | ModuleExp(_) => Some(Obj.repr(term))
  };
};
let same_hash = ((a, b, c): TypHash.t, (x, y, z): TypHash.t): bool =>
  Int.equal(a, x) && Int.equal(b, y) && Int.equal(c, z);
let known = (k: Obj.t, h: TypHash.t): bool =>
  switch (Util.IdentityTable.find_opt(has_type, k)) {
  | Some(hs) => List.exists(hs, ~f=same_hash(h))
  | None => false
  };
let known_to_have = (d: DHExp.t, t: Typ.t): bool =>
  switch (type_key(d)) {
  | None => false
  | Some(k) =>
    switch (TypHash.hash(t)) {
    | Some(h) => known(k, h)
    | None => false
    }
  };
let remember_has = (key: Obj.t, h: TypHash.t): unit => {
  let hs =
    Util.IdentityTable.find_opt(has_type, key) |> Option.value(~default=[]);
  if (!List.exists(hs, ~f=same_hash(h))) {
    Util.IdentityTable.replace(has_type, key, [h, ...hs]);
  };
};
/* The cells of the list [ds] before its first tail known to have the type
   hashed [h], first cell first: each with its element and the hashes the
   cell is already known at. And that tail, [] if no tail is known. A tail
   is only ever remembered together with every tail after it (here, in the
   ListLit arm of step, and in noted), so a known tail's own tails need no
   look. */
let unknown_front =
    (ds: list(DHExp.t), h: TypHash.t)
    : (list((DHExp.t, list(DHExp.t), list(TypHash.t))), list(DHExp.t)) => {
  let rec go = (front, l: list(DHExp.t)) =>
    switch (l) {
    | [] => (List.rev(front), l)
    | [d, ...tl] =>
      let hs =
        Util.IdentityTable.find_opt(has_type, Obj.repr(l))
        |> Option.value(~default=[]);
      List.exists(hs, ~f=same_hash(h))
        ? (List.rev(front), l) : go([(d, l, hs), ...front], tl);
    };
  go([], ds);
};
/* After a recursive push of Asc(e, t), e keyed by k and t hashed to h: if
   the push gave e back, e has t. A list's tails are remembered up to the
   first one already known: every tail after that one is known too (see
   unknown_front), so a list built by consing onto a known list costs one
   write, not one per element. */
let noted =
    (e: DHExp.t, k: Obj.t, h: TypHash.t, r: option(DHExp.t))
    : option(DHExp.t) => {
  switch (r) {
  | Some(r') when phys_equal(r', e) =>
    switch (DHExp.term_of(e)) {
    | ListLit([_, ..._] as ds) =>
      let rec tails = (l: list(DHExp.t)) =>
        switch (l) {
        | [] => ()
        | [_, ...tl] =>
          let key = Obj.repr(l);
          let hs =
            Util.IdentityTable.find_opt(has_type, key)
            |> Option.value(~default=[]);
          if (!List.exists(hs, ~f=same_hash(h))) {
            Util.IdentityTable.replace(has_type, key, [h, ...hs]);
            tails(tl);
          };
        };
      tails(ds);
    | _ => remember_has(k, h)
    }
  | Some(_)
  | None => ()
  };
  r;
};

/* How deep in a pushed value has_type is asked and told: the value itself
   (0) and its parts (1), as in `find(rest, c, r)` against
   `([Cell], Int, Int)`, where the list is a part of a tuple that is new at
   every call. Deeper parts are walked without it. A function's argument is
   often new on every call (a JS argument converted by the library, a
   record built for the call), so remembering all of it, down to every
   field and every tail of every inner list, costs a lookup and a write per
   part that no later push asks about, and the hash of each part's type
   besides. A record's label and a list's tail are no deeper than the
   record or the list. */
let memo_depth = 1;

/* A recursive push through a value known to have the type gives it back
   without walking it (has_type). The value's key is looked at first, as
   it is cheaper than the type's hash, and the hash is taken only once:
   step is handed it (known_as) for the list arm, which stops at the first
   tail known to have the type. */
let rec transition_at =
        (~recursive=false, ~depth=0, d: DHExp.t): option(DHExp.t) =>
  switch (DHExp.term_of(d)) {
  | Asc(e, t) when recursive && depth <= memo_depth =>
    switch (type_key(e)) {
    | None => step(~recursive, ~depth, ~known_as=None, d)
    | Some(k) =>
      switch (TypHash.hash(t)) {
      | None => step(~recursive, ~depth, ~known_as=None, d)
      | Some(h) when known(k, h) => Some(e)
      | Some(h) =>
        noted(e, k, h, step(~recursive, ~depth, ~known_as=Some(h), d))
      }
    }
  | _ => step(~recursive, ~depth, ~known_as=None, d)
  }
and step =
    (~recursive: bool, ~depth: int, ~known_as: option(TypHash.t), d: DHExp.t)
    : option(DHExp.t) => {
  let recur_at = (depth: int, d: DHExp.t): DHExp.t =>
    if (recursive) {
      transition_at(~recursive, ~depth, d) |> Option.value(~default=d);
    } else {
      d;
    };
  /* a part of the value, one level down */
  let recur = recur_at(depth + 1);
  /* the same value, seen through a label or as a list's tail */
  let recur_same = recur_at(depth);
  switch (DHExp.term_of(d)) {
  | Asc(e, t) =>
    /* A self-loop ascribes nothing, so the ascription is stuck. */
    let* t_unrolled = unroll(t);
    switch (DHExp.term_of(e), Typ.term_of(t_unrolled)) {
    /* At the type as written, as in statics: a recursive type that unrolls to
       such a tuple would lift without end. The tuple is new, and the value
       keeps its id as the entry's. */
    | (_, Prod([Labeled(_, { term: Label(name), _ }, ty) as field]))
        when
          Option.is_some(
            LabeledTupleStaticsHelpers.sole_labeled_field(Ctx.empty, t),
          )
          && is_value_of_field(field, e) =>
      Some(
        Tuple([
          TupleEntry.labeled(name, recur_same(Asc(e, ty) |> DHExp.fresh)),
        ])
        |> DHExp.fresh,
      )
    // This is only necessary because sometimes we add two ascriptions and aren't marking it as a non-value
    | (Asc(e', _), _) when says_nothing_new(e', t) => Some(e)
    | (Asc(e', t'), _) =>
      let* _ = unroll(t');
      /* The inner one may be stuck on a label hole, and the outer one must not
         undo that. The types meet as they are written, as two recursive ones
         meet at a recursive one. */
      let* met = meet_for_good(t, t');
      /* Nor may it undo that no value is lifted at a recursive type (below).
         At what the two meet at, one would be, so the inner one goes first:
         the outer one is for the tuple it gives, or waits as long as it is
         stuck. */
      let is_lifted_at = ty =>
        Option.is_some(
          LabeledTupleStaticsHelpers.sole_labeled_field(Ctx.empty, ty),
        );
      is_recursive(t') && is_lifted_at(met)
        ? transition_at(~recursive, ~depth, e)
          |> Option.map(~f=e => recur_same(Asc(e, t) |> DHExp.fresh))
        : Some(
            recur_same(
              IdTagged.fast_copy(
                DHExp.rep_id(e),
                Asc(e', met) |> DHExp.fresh,
              ),
            ),
          );
    | (_, Parens(t)) =>
      /* Of a normalized type only an entry's `(?)` has parentheses. e as it
         is, not a fresh copy: its id is kept, as everywhere here, and an e
         that already has the type comes back as itself. */
      transition_at(~recursive, ~depth, Asc(e, t) |> DHExp.fresh)
    /* At the type as written too: unrolled, the function would be put into a
       tuple here, inside the closure, where nothing finds the tuple. */
    | (Closure(ce, d), _) =>
      transition_at(~recursive, ~depth, Asc(d, t) |> DHExp.fresh)
      |> Option.map(~f=d => Closure(ce, d) |> DHExp.fresh)
    | (Fun(p, body, closure_ty, name), Arrow(t1, t2)) =>
      if (Typ.is_unknown(t1) && Typ.is_unknown(t2)) {
        Some(e);
      } else {
        let p =
          Typ.is_unknown(t1) ? p : IdTagged.FreshGrammar.Pat.asc(p, t1);
        let body =
          Typ.is_unknown(t2)
            ? body : IdTagged.FreshGrammar.Exp.asc(body, t2);
        Some(
          IdTagged.fast_copy(
            DHExp.rep_id(e),
            IdTagged.FreshGrammar.Exp.fn(p, body, closure_ty, name),
          ),
        );
      }
    | (BuiltinFun(_) | DeferredAp(_), Arrow(t1, t2))
        when Typ.is_unknown(t1) && Typ.is_unknown(t2) =>
      Some(e)
    | (Tuple(es), Prod(tys)) when List.length(es) == List.length(tys) =>
      /* Labels that do not fit leave the ascription stuck, as a size mismatch
         does. So does a label not known yet: filling it in could make them
         differ, and a cast that goes through must still go through once its
         holes are filled. An entry without a label gets none here: the type
         gives its labels only to a tuple that is written out, in statics.
         Entries whose names are those of the type in another order are put
         in its order. */
      let* arranged =
        switch (
          TupleEntry.line_up_all(
            List.map(es, ~f=TupleEntry.value_claim),
            List.map(tys, ~f=Typ.label_claim),
          )
        ) {
        | Fit(_) => Some(es)
        | MayFit(_) => None
        | Misfit =>
          TupleEntry.in_order_of_names(
            ~place=Typ.label_claim,
            ~entry=TupleEntry.value_claim,
            tys,
            es,
          )
        };
      let es' =
        List.map2_exn(arranged, tys, ~f=(entry, ty) =>
          TupleEntry.map(
            v => recur(Asc(v, TupleEntry.value(ty)) |> DHExp.fresh),
            entry,
          )
        );
      Some(
        unchanged(arranged, es)
        && unchanged(
             List.map(~f=TupleEntry.value, es),
             List.map(~f=TupleEntry.value, es'),
           )
          ? e
          : IdTagged.fast_copy(DHExp.rep_id(e), Tuple(es') |> DHExp.fresh),
      );
    | (_, Unknown(_)) => Some(e)
    | (Atom(value), Atom(typ)) =>
      switch (value, typ) {
      | (Int(_), Int)
      | (String(_), String)
      | (Nat(_), Nat)
      | (Float(_), Float)
      | (SInt(_), SInt)
      | (Bool(_), Bool) => Some(e)
      | (Int(_), _)
      | (String(_), _)
      | (Nat(_), _)
      | (Float(_), _)
      | (SInt(_), _)
      | (Bool(_), _) => None
      }
    | (LabelLit(l), Label(l')) when String.equal(l, l') => Some(e)
    | (ListLit(ds), List(ty)) =>
      let push = (d: DHExp.t): DHExp.t => recur(Asc(d, ty) |> DHExp.fresh);
      switch (known_as) {
      | Some(h) =>
        /* Only the elements before the first tail known to have the type
           are pushed through: a list built by consing onto a known list
           (an accumulator given to an annotated parameter at every call)
           costs its new elements, not its length. If they come back
           unchanged, their cells are remembered here, with the hashes
           found on the way, and the list is given back. */
        let (front, rest) = unknown_front(ds, h);
        let heads = List.map(front, ~f=((d, _, _)) => d);
        let heads' = List.map(heads, ~f=push);
        if (unchanged(heads, heads')) {
          List.iter(front, ~f=((_, cell, hs)) =>
            Util.IdentityTable.replace(has_type, Obj.repr(cell), [h, ...hs])
          );
          Some(e);
        } else {
          Some(
            IdTagged.fast_copy(
              DHExp.rep_id(e),
              ListLit(heads' @ rest) |> DHExp.fresh,
            ),
          );
        };
      | None =>
        let ds' = List.map(~f=push, ds);
        unchanged(ds, ds')
          ? Some(e)
          : Some(
              IdTagged.fast_copy(
                DHExp.rep_id(e),
                ListLit(ds') |> DHExp.fresh,
              ),
            );
      };
    | (Cons(d1, d2), List(ty)) =>
      let d1' = recur(Asc(d1, ty) |> DHExp.fresh);
      let d2' = recur_same(Asc(d2, t) |> DHExp.fresh);
      phys_equal(d1', d1) && phys_equal(d2', d2)
        ? Some(e)
        : Some(
            IdTagged.fast_copy(
              DHExp.rep_id(e),
              Cons(d1', d2') |> DHExp.fresh,
            ),
          );
    | (TypFun(tp, body, name), Poly(tp', t')) =>
      /* Push the ascription into the body, with the `poly`'s binders renamed
         to the `typfun`'s. The ascription stays in the body, even in a recursive
         push, as in a function's body: until the `typfun` is applied its type
         has variables, which in the empty context fit anything, and judged now
         it would be dropped.

         Arities that differ are a type error, and the ascription is stuck, as on
         a tuple of another size: to drop it would leave a value of another
         type. */
      let+ (tp, body_ty) = binders_for_cast(tp, tp', t');
      IdTagged.fast_copy(
        DHExp.rep_id(e),
        TypFun(tp, Asc(body, body_ty) |> DHExp.fresh, name) |> DHExp.fresh,
      );
    | (If(cond, e1, e2), _) =>
      Some(
        IdTagged.fast_copy(
          DHExp.rep_id(e),
          If(
            recur(cond),
            recur(Asc(e1, t) |> DHExp.fresh),
            recur(Asc(e2, t) |> DHExp.fresh),
          )
          |> DHExp.fresh,
        ),
      )
    | (Match(scrut, rules), _) =>
      Some(
        IdTagged.fast_copy(
          DHExp.rep_id(e),
          Match(
            scrut,
            List.map(
              ~f=((p, body)) => (p, Asc(body, t) |> DHExp.fresh),
              rules,
            ),
          )
          |> DHExp.fresh,
        ),
      )
    | (
        Ap(
          dir,
          {
            term: Constructor(c, Some(Some({ term: Arrow(_, sumt), _ }))),
            _,
          } as con,
          payload,
        ),
        Sum(m),
      )
        when consistent_by_hash(sumt, t) =>
      let refined =
        switch (refinement(sumt, t)) {
        | Some(To(ty)) =>
          let+ m = Typ.get_sum_constructors(Ctx.empty, ty);
          (ty, m);
        | Some(Same)
        | None => None
        };
      let m = Option.value_map(refined, ~default=m, ~f=snd);
      switch (ConstructorMap.get_entry(c, m)) {
      | Some(Some(t')) =>
        let payload' = recur(Asc(payload, t') |> DHExp.fresh);
        let con' =
          switch (refined) {
          | None => con
          | Some((ty, _)) =>
            let (_, rewrap) = DHExp.unwrap(con);
            Constructor(c, Some(Some(Arrow(t', ty) |> Typ.temp))) |> rewrap;
          };
        phys_equal(payload', payload) && phys_equal(con', con)
          ? Some(e)
          : Some(
              IdTagged.fast_copy(
                DHExp.rep_id(e),
                Ap(dir, con', payload') |> DHExp.fresh,
              ),
            );
      | Some(None) => None
      /* One of those that a hole in the sum stands for: the type says nothing of
         its argument. */
      | None when ConstructorMap.has_bad_entry(m) => Some(e)
      | None => None
      };
    | (Constructor(c, Some(Some(ty_con))), _) =>
      switch (Option.map(unroll(ty_con), ~f=Typ.term_of)) {
      /* The cast stays, and looks at the argument (cast_function), which the
         constructor does not. It is the constructor's own, or says more. */
      | Some(Arrow(_) | Poly(_)) => None
      /* A constructor without an argument is a value of the sum: it has what the
         two types say from here on. */
      | _ =>
        let+ refinement = refinement(ty_con, t);
        switch (refinement) {
        | Same => e
        | To(ty) =>
          let (_, rewrap) = DHExp.unwrap(e);
          Constructor(c, Some(Some(ty))) |> rewrap;
        };
      }
    | (ProofObject(e1), ProofOf(e2)) when Exp.fast_equal(e1, e2) =>
      Some(
        IdTagged.fast_copy(DHExp.rep_id(e), ProofObject(e1) |> DHExp.fresh),
      )
    | (Test(_), Prod([])) => Some(e)
    // These are non-value cases we're handling to process ascriptions as early as possible
    | (BinOp(bin_op, _, _), _) =>
      switch (Operators.semantics_of_bin_op(bin_op)) {
      | DefinedPoly(Equals | NotEquals)
          when Typ.is_consistent(Ctx.empty, t, Atom(Bool) |> Typ.temp) =>
        Some(e)
      | Defined(_, _, ty_out, _)
          when
            Typ.is_consistent(
              Ctx.empty,
              t,
              Atom(Atom.cls_of_kind(ty_out)) |> Typ.temp,
            ) =>
        Some(e)
      | Undefined(_)
      | DefinedPoly(_)
      | Defined(_) => None
      }
    | (UnOp(un_op, _), _) =>
      switch (Operators.semantics_of_un_op(un_op)) {
      | Defined(_, ty_out, _)
          when
            Typ.is_consistent(
              Ctx.empty,
              t,
              Atom(Atom.cls_of_kind(ty_out)) |> Typ.temp,
            ) =>
        Some(e)
      | Undefined(_)
      | Defined(_) => None
      }
    | (ListConcat(d1, d2), List(_)) =>
      Some(
        IdTagged.fast_copy(
          DHExp.rep_id(e),
          ListConcat(
            recur(Asc(d1, t) |> DHExp.fresh),
            recur(Asc(d2, t) |> DHExp.fresh),
          )
          |> DHExp.fresh,
        ),
      )
    | (Let(p, e1, e2), _) =>
      Some(
        IdTagged.fast_copy(
          DHExp.rep_id(e),
          Let(p, e1, Asc(e2, t) |> DHExp.fresh) |> DHExp.fresh,
        ),
      )
    | (Seq(e1, e2), _) =>
      Some(
        IdTagged.fast_copy(
          DHExp.rep_id(e),
          Seq(e1, Asc(e2, t) |> DHExp.fresh) |> DHExp.fresh,
        ),
      )
    | (Parens(pe), _) =>
      Some(
        IdTagged.fast_copy(
          DHExp.rep_id(e),
          Parens(Asc(pe, t) |> DHExp.fresh) |> DHExp.fresh,
        ),
      )
    | (Projector(data, pe), _) =>
      Some(
        IdTagged.fast_copy(
          DHExp.rep_id(e),
          Projector(data, Asc(pe, t) |> DHExp.fresh) |> DHExp.fresh,
        ),
      )
    // We _could_ do this, but it would be a bit weird
    | (Use(_), _) // I'm scaredto do Use because the type-directed literals might make this look weird in the stepper
    | (BuiltinFun(_), _)
    | (FixF(_), _)
    | (TypAp(_), _)
    | (Filter(_), _)
    | (TyAlias(_), _)
    | (Theorem(_), _)
    | (Forall(_), _) => None
    // These are non-value cases we don't want to handle
    | (EmptyHole, _)
    | (DynamicErrorHole(_), _)
    | (Dot(_), _)
    | (Undefined, _)
    | (Invalid(_), _)
    | (MultiHole(_), _)
    | (Var(_), _)
    | (Ap(_), _)
    | (DeferredAp(_), _)
    | (Deferral(_), _)
    | (LivelitName(_), _)
    | (TupleExtension(_, _), _)
    | (ListConcat(_), _) => None
    // These are handled above and must have the wrong type
    | (Atom(_), _)
    | (LabelLit(_), _)
    | (DrvQuote(_), _)
    | (ListLit(_), _)
    | (Tuple(_), _)
    | (Fun(_), _)
    | (TypFun(_), _)
    | (Test(_), _)
    | (HintedTest(_), _)
    | (Cons(_), _)
    | (ProofObject(_), _)
    | (Constructor(_), _)
    | (Module(_), _)
    | (ModuleExp(_), _) => None
    };
  | _ => None
  };
};

/* One step, as the evaluator takes it. The memo's knobs (~recursive,
   ~depth) stay in this module: a depth past memo_depth would turn the memo
   off without a sign. */
let transition = (d: DHExp.t): option(DHExp.t) => transition_at(d);

let rec transition_multiple = (d: DHExp.t): DHExp.t => {
  switch (transition_at(~recursive=true, d)) {
  | Some(d'') => transition_multiple(d'')
  | None => d
  };
};

let rec input_type = (fn: DHExp.t): option(Typ.t) =>
  switch (DHExp.term_of(fn)) {
  | Closure(_, fn) => input_type(fn)
  | Fun(_, _, ty, _) => ty
  /* Nothing else has its own type with it. */
  | _ => None
  };

/* The argument `d` of a call that is stuck, cast to the type that `fn` takes, if
   that asks for labels: the cast puts values into tuples of one label, or it
   fails and shows the labels asked for. d has to be finished: a cast goes into
   the branches of an `if`, which would be cast again, and the call waits for a
   label that is a hole. The call may also be stuck for another reason, and is
   then left as it is, or its argument would be cast without end. */
let cast_to_labels = (~fn: DHExp.t, d: DHExp.t): option(DHExp.t) => {
  let* ty = input_type(fn);
  if (LabeledTupleStaticsHelpers.asks_for_labels(Ctx.empty, ty)
      && is_finished(d)) {
    let cast = Asc(d, ty) |> DHExp.fresh;
    let d' = transition_multiple(cast);
    is_finished(d') && Equality.ignoring_ascriptions.exp(d, d')
      ? None : Some(cast);
  } else {
    None;
  };
};
