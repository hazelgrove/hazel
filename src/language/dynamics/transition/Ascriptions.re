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

/* A refinement as it is remembered: by hash, so for all types equal to the two,
   which can have been written by other names. The one it was ascribed is the one
   at hand, and one made of both has no names. */
type remembered =
  | Its_own
  | As_ascribed
  | Made(Typ.t);

/* What a constructor's own type and the one it is ascribed say together. Two
   signatures of which one has a hole item never meet for good, as an item in its
   place could be a member that the other lacks. Of an argument that is a module its
   own cast finds out, and waits if it has to ([seal]); so here such signatures only
   have to meet, and the rest of the two types for good. */
let meet_with_payload = (ty_con: Typ.t, ty: Typ.t): option(Typ.t) =>
  if (Typ.has_hole_item(ty_con) || Typ.has_hole_item(ty)) {
    let* _ =
      meet_for_good(
        Typ.hole_signatures_to_unknown(ty_con),
        Typ.hole_signatures_to_unknown(ty),
      );
    Typ.meet(Ctx.empty, ty_con, ty);
  } else {
    meet_for_good(ty_con, ty);
  };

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
let refinement_memo: Hashtbl.t((TypHash.t, TypHash.t), option(remembered)) =
  Hashtbl.Poly.create(~size=64, ());
let refinement = (ty_con: Typ.t, ty: Typ.t): option(refinement) => {
  let compute = () => {
    let* _ = unroll(ty);
    let* _ = unroll(ty_con);
    let+ met = meet_with_payload(ty_con, ty);
    Typ.is_more_precise(Ctx.empty, ty_con, ty)
      ? Its_own
      : Typ.fast_equal(met, ty) ? As_ascribed : Made(Typ.nameless(met));
  };
  let remembered =
    switch (TypHash.hash(ty_con), TypHash.hash(ty)) {
    | (Some(ha), Some(hb)) =>
      if (Hashtbl.length(refinement_memo) > 4096) {
        Hashtbl.clear(refinement_memo);
      };
      Hashtbl.find_or_add(refinement_memo, (ha, hb), ~default=compute);
    | (None, _)
    | (_, None) => compute()
    };
  Option.map(
    remembered,
    ~f=
      fun
      | Its_own => Same
      | As_ascribed => To(ty)
      | Made(met) => To(met),
  );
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
  /* With a hole item, it is not known what values it has. */
  | Module(items) =>
    Mod.has_hole_item(items)
      ? None : Mod.value_bindings(items) |> Option.map(~f=List.map(~f=snd))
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
    Option.is_some(meet_with_payload(own, ty))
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

let through_unknown = (d: DHExp.t): option(list(Mod.t)) =>
  switch (DHExp.term_of(d)) {
  | Asc(
      { term: Module(items) | Closure(_, { term: Module(items), _ }), _ },
      ty,
    )
      when Mod.has_hole_item(items) && Typ.is_any_module(ty) =>
    Some(items)
  /* No other cast is kept for that. */
  | _ => None
  };

/* The module of [items], which is [e], at the signature [s].

   Sealing: keep the signature's type members, then the module's other type items
   a hole item in the signature lets it keep, then the signature's value members,
   in signature order, ascribing each to its declared type, and, when a hole item
   in the signature could declare them, the module's other value members and its
   hole items as they are. If it keeps hole items, all are in the module's order,
   which says what an item in a hole's place could bind again.

   A cast says less of a value and makes it forget nothing: a type member is what
   the module's definition and the signature's say together, so `type T = Int` at
   `type T = ?` stays.

   None, which leaves the ascription stuck, for a module still evaluating, and for
   one that is no module of the signature, as for a tuple that does not fit its
   type: where a member is missing, or a type member is another type. A hole item
   in the module can be what is missing: a value is then `?` at its type, and a
   type is the signature's.

   None too as long as some filling of a hole would give another result. Where the
   module did not go through `?`, statics has said what its members are. If it did
   ([through_unknown]), a hole item can be an item of any name and type, so a
   member is known only if an item after all the hole items defines it. */
let seal =
    (
      ~recur: DHExp.t => DHExp.t,
      ~through_unknown: bool,
      e: DHExp.t,
      items: list(Mod.t),
      s: TermBase.signature,
    )
    : option(DHExp.t) => {
  let members =
    Typ.sig_members(s)
    |> List.filter_map(~f=(m: Sig.member) =>
         switch (m) {
         | Val(x, ty) => Some((x, ty))
         | TypeManifest(_) => None
         }
       );
  let has_hole = Mod.has_hole_item(items);
  let sig_has_hole = Sig.has_hole_item(Sig.items(s));
  let last_hole =
    List.foldi(items, ~init=-1, ~f=(i, last, item) =>
      Mod.is_hole_item(item) ? i : last
    );
  /* A type item sealing drops, one shadowed by a later item of its name
     or one the signature neither declares nor lets a hole item keep, is
     replaced in later items by its definition, so the sealed module
     mentions no type it does not bind, and a member of the same name
     placed first cannot capture a mention. */
  let is_type_member = name =>
    List.exists(Typ.sig_members(s), ~f=(m: Sig.member) =>
      switch (m) {
      | TypeManifest(member, _) => String.equal(member, name)
      | Val(_) => false
      }
    );
  let type_name = (item: Mod.t) =>
    switch (item.term) {
    | ModType({ term: Var(n), _ }, _) => Some(TyVar.written(n))
    | ModType(_)
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | ModLet(_)
    | ModRenamed(_)
    | ModExp(_)
    | ModuleMod(_)
    | ModVal(_) => None
    };
  let is_last_of_name = (i, name) =>
    !
      List.existsi(items, ~f=(j, later) =>
        j > i && Option.equal(String.equal, type_name(later), Some(name))
      );
  let is_declared = x =>
    List.exists(members, ~f=((y, _)) => String.equal(x, y));
  /* A member that the signature does not declare but keeps, and that a hole
     item after it may bind again. The module then stays in a cast to `{ ? }`,
     where such a member is not taken to be known, and the declared ones before
     the last hole go after it, as those are. */
  let has_undecided =
    sig_has_hole
    && List.existsi(items, ~f=(i, item) =>
         i < last_hole
         && (
           switch (type_name(item)) {
           | Some(name) => is_last_of_name(i, name) && !is_type_member(name)
           | None => List.exists(Mod.labels(item), ~f=x => !is_declared(x))
           }
         )
       );
  let kept_type = (i, name) =>
    is_last_of_name(i, name)
    && (is_type_member(name) ? !has_undecided : sig_has_hole);
  let substituted = () =>
    List.foldi(
      items,
      ~init=([], []),
      ~f=(i, (items, dropped), item: Mod.t) => {
        let in_typ = ty =>
          List.fold(dropped, ~init=ty, ~f=(ty, (tp, def)) =>
            Typ.subst(def, tp, ty)
          );
        let in_exp = d =>
          List.fold(dropped, ~init=d, ~f=(d, (tp, def)) =>
            DHExp.ty_subst(~into_closures=true, def, tp, d)
          );
        switch (item.term) {
        | ModType(tp, ty) =>
          let def = in_typ(ty);
          let dropped =
            List.filter(dropped, ~f=((tp', _)) =>
              !
                Option.equal(
                  TyVar.equal,
                  TPat.tyvar_of_utpat(tp'),
                  TPat.tyvar_of_utpat(tp),
                )
            );
          let dropped =
            switch (type_name(item)) {
            | Some(name) when !kept_type(i, name) => [
                /* Mentions name the item by its site. */
                (
                  TPat.rename(
                    TyVar.named_at(TyVar.of_written(name), TPat.rep_id(tp)),
                    tp,
                  ),
                  def,
                ),
                ...dropped,
              ]
            | Some(_)
            | None => dropped
            };
          (
            [
              {
                ...item,
                term: (ModType(tp, def): TermBase.mod_term),
              },
              ...items,
            ],
            dropped,
          );
        | ModVal(x, d) => (
            [
              {
                ...item,
                term: (ModVal(x, in_exp(d)): TermBase.mod_term),
              },
              ...items,
            ],
            dropped,
          )
        | Invalid(_)
        | EmptyHole
        | MultiHole(_)
        | ModLet(_)
        | ModRenamed(_)
        | ModExp(_)
        | ModuleMod(_) => ([item, ...items], dropped)
        };
      },
    )
    |> fst
    |> List.rev;
  /* The definition of each type member, by its last item. */
  let own_types =
    List.foldi(items, ~init=String.Map.empty, ~f=(i, types, item) =>
      switch (item.term, type_name(item)) {
      | (ModType(_, ty), Some(name)) =>
        Map.set(types, ~key=name, ~data=(i, ty))
      | (ModType(_), None)
      | (
          Invalid(_) | EmptyHole | MultiHole(_) | ModLet(_) | ModVal(_) |
          ModRenamed(_) |
          ModExp(_) |
          ModuleMod(_),
          _,
        ) => types
      }
    );
  let type_member = (name, ty) =>
    switch (Map.find(own_types, name)) {
    | Some((_, own)) => meet_for_good(own, ty)
    | None => has_hole ? Some(ty) : None
    };
  /* The last item of a name is the member. */
  let fits = bindings => {
    let names = String.Set.of_list(List.map(bindings, ~f=fst));
    let after_holes =
      lazy(
        List.drop(items, last_hole + 1)
        |> List.concat_map(~f=Mod.labels)
        |> String.Set.of_list
      );
    let is_known = in_items =>
      through_unknown && has_hole ? Lazy.force(in_items) : true;
    List.for_all(Typ.sig_members(s), ~f=(m: Sig.member) =>
      switch (m) {
      | Val(x, _) =>
        (has_hole || Set.mem(names, x))
        && is_known(lazy(Set.mem(Lazy.force(after_holes), x)))
      | TypeManifest(name, ty) =>
        Option.is_some(type_member(name, ty))
        && is_known(
             lazy(
               Option.exists(Map.find(own_types, name), ~f=((i, _)) =>
                 i > last_hole
               )
             ),
           )
      }
    );
  };
  /* Substitution keeps each item's kind, so whether the module is a
     value is read before it: a module still evaluating is not walked. */
  let picked =
    switch (Mod.value_bindings(items)) {
    | None => None
    | Some(bindings) when !fits(bindings) => None
    | Some(_) =>
      let items = substituted();
      Mod.value_bindings(items)
      |> Option.map(~f=bindings => {
           let declared =
             members
             |> List.map(~f=((x, ty: Typ.t)) => {
                  let d =
                    switch (
                      Util.ListUtil.assoc_opt_by(String.equal, x, bindings)
                    ) {
                    /* A cast that only leaves out other members
                       (ModuleHelpers.leave_out). */
                    | Some(v) when Typ.is_syn_switch(ty) => v
                    | Some(v) => recur(Asc(v, ty) |> DHExp.fresh)
                    | None =>
                      recur(Asc(DHExp.fresh(EmptyHole), ty) |> DHExp.fresh)
                    };
                  Mod.fresh(ModVal(x, d));
                });
           let undeclared =
             sig_has_hole
               ? List.filter(bindings, ~f=((x, _)) => !is_declared(x))
                 |> List.map(~f=((x, v)) => Mod.fresh(ModVal(x, v)))
               : [];
           let type_members =
             Typ.sig_members(s)
             |> List.filter_map(~f=(m: Sig.member) =>
                  switch (m) {
                  | TypeManifest(name, ty) =>
                    type_member(name, ty)
                    |> Option.map(~f=ty =>
                         Mod.fresh(
                           ModType(
                             TPat.fresh(Var(TyVar.of_written(name))),
                             ty,
                           ),
                         )
                       )
                  | Val(_) => None
                  }
                );
           let extra_types =
             List.filteri(items, ~f=(i, item) =>
               switch (type_name(item)) {
               | Some(name) => kept_type(i, name) && !is_type_member(name)
               | None => false
               }
             );
           /* Where the signature has all that there can be, a hole can
              be no more of it. */
           let holes =
             sig_has_hole ? List.filter(items, ~f=Mod.is_hole_item) : [];
           if (sig_has_hole && has_hole) {
             /* Each stays at its place, before a hole item or after it. */
             let member = (item: Mod.t): option((bool, string)) =>
               switch (type_name(item)) {
               | Some(name) => Some((true, name))
               | None =>
                 List.hd(Mod.labels(item))
                 |> Option.map(~f=label => (false, label))
               };
             let same = (item, other) =>
               Option.equal(Poly.equal, member(item), member(other));
             let cast = type_members @ extra_types @ declared @ undeclared;
             let is_moved = item =>
               has_undecided
               && (
                 switch (member(item)) {
                 | Some((true, name)) => is_type_member(name)
                 | Some((false, label)) => is_declared(label)
                 | None => false
                 }
               );
             let place = (i, item) =>
               if (Mod.is_hole_item(item)) {
                 Some(item);
               } else if (List.exists(
                            List.drop(items, i + 1),
                            ~f=same(item),
                          )) {
                 None;
               } else {
                 List.find(cast, ~f=same(item));
               };
             let (until_last_hole, after) =
               List.split_n(List.mapi(items, ~f=place), last_hole + 1);
             let (moved, until_last_hole) =
               List.partition_tf(
                 List.filter_opt(until_last_hole),
                 ~f=is_moved,
               );
             let placed = until_last_hole @ moved @ List.filter_opt(after);
             let is_missing = item =>
               !List.exists(placed, ~f=other => phys_equal(other, item));
             placed @ List.filter(cast, ~f=is_missing);
           } else {
             type_members @ extra_types @ declared @ undeclared @ holes;
           };
         });
    };
  Option.map(
    picked,
    ~f=items => {
      let sealed =
        IdTagged.fast_copy(DHExp.rep_id(e), Module(items) |> DHExp.fresh);
      has_undecided ? Asc(sealed, Typ.any_module) |> DHExp.fresh : sealed;
    },
  );
};

let rec transition = (~recursive=false, d: DHExp.t): option(DHExp.t) => {
  let recur = (d: DHExp.t): DHExp.t =>
    if (recursive) {
      transition(~recursive, d) |> Option.value(~default=d);
    } else {
      d;
    };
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
        Tuple([TupleEntry.labeled(name, recur(Asc(e, ty) |> DHExp.fresh))])
        |> DHExp.fresh,
      )
    | (Asc(_), _) when Option.is_some(through_unknown(e)) =>
      let* items = through_unknown(e);
      switch (Typ.term_of(t_unrolled)) {
      | Unknown(_) => Some(e)
      | Sig(_) when Typ.is_any_module(t_unrolled) => Some(e)
      | Sig(s) => seal(~recur, ~through_unknown=true, e, items, s)
      | Parens(t) => transition(~recursive, Asc(e, t) |> DHExp.fresh)
      /* A module has no other type. */
      | _ => None
      };
    /* What goes through a signature with a hole item forgets members there, and
       the two together would not say so: the inner one runs first. */
    | (Asc(_, t'), _) when Typ.has_hole_item(t') =>
      switch (Typ.term_of(t_unrolled)) {
      | Unknown(_) => Some(e)
      /* Any other type says something of what the inner one gives. */
      | _ => None
      }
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
        ? transition(~recursive, e)
          |> Option.map(~f=e => recur(Asc(e, t) |> DHExp.fresh))
        : Some(
            recur(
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
      transition(~recursive, Asc(e, t) |> DHExp.fresh)
    /* At the type as written too: unrolled, the function would be put into a
       tuple here, inside the closure, where nothing finds the tuple. */
    | (Closure(ce, d), _) =>
      transition(~recursive, Asc(d, t) |> DHExp.fresh)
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
    /* It stays in the cast to `{ ? }`, by which it is known that it went through
       `?`. */
    | (Module(items), Unknown(_)) when Mod.has_hole_item(items) =>
      Some(Asc(e, Typ.any_module) |> DHExp.fresh)
    | (Module(items), Sig(_)) when Typ.is_any_module(t_unrolled) =>
      Mod.has_hole_item(items) ? None : Some(e)
    | (Module(items), Sig(s)) =>
      seal(~recur, ~through_unknown=false, e, items, s)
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
      let ds' = List.map(~f=d => recur(Asc(d, ty) |> DHExp.fresh), ds);
      unchanged(ds, ds')
        ? Some(e)
        : Some(
            IdTagged.fast_copy(
              DHExp.rep_id(e),
              ListLit(ds') |> DHExp.fresh,
            ),
          );
    | (Cons(d1, d2), List(ty)) =>
      let d1' = recur(Asc(d1, ty) |> DHExp.fresh);
      let d2' = recur(Asc(d2, t) |> DHExp.fresh);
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
      let ascribed = m;
      let m = Option.value_map(refined, ~default=m, ~f=snd);
      switch (ConstructorMap.get_entry(c, m)) {
      | Some(Some(t')) =>
        /* A module that goes through a signature with a hole item is cast to that
           one: what it says together with the constructor's no longer has the
           hole. */
        let ty_payload =
          switch (ConstructorMap.get_entry(c, ascribed)) {
          | Some(Some(ty)) when Typ.has_hole_item(ty) => ty
          | Some(_)
          | None => t'
          };
        let payload' = recur(Asc(payload, ty_payload) |> DHExp.fresh);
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
  /* This is the step of an ascription; no other form is one. */
  | _ => None
  };
};

let rec transition_multiple = (d: DHExp.t): DHExp.t => {
  switch (transition(~recursive=true, d)) {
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
