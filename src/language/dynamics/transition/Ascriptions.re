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
/* What the free variables of the types of a cast are: types that nothing is known
   of, each its own. Under a `typfun` that is not applied yet, a cast can be to its
   variable. In the empty context that would be a `?`, which any type agrees with;
   a cast from `Int` to `b` fails where `b` is String. */
let with_variables = (tys: list(Typ.t)): Ctx.t =>
  List.fold(tys, ~init=Ctx.empty, ~f=(ctx, ty) =>
    List.fold(Typ.free_vars(ty), ~init=ctx, ~f=(ctx, x) =>
      Typ.bind_apart(ctx, Var(x) |> TPat.temp)
    )
  );

/* The private name of a cast belongs to its evidence. Keep it when
   two checks combine, even if the other check says the same thing. */
let private_name = (ty: Typ.t) =>
  List.find(IdTagged.called(ty), ~f=({ name, _ }) =>
    switch (Typ.written_term(name)) {
    | TypeMember(_) => true
    | Path(Select(_, TypeStep, _)) => Option.is_some(Typ.dependency(name))
    | _ => false
    }
  );
let keep_private_name = (from, ty) =>
  switch (private_name(from)) {
  | Some(name) => IdTagged.with_called([name], ty)
  | None => ty
  };

/* A manifest equation can itself mention an abstract type. Its
   private instance is evidence for checking the implementation,
   never a definition that can leave the seal. Erase applications
   as a whole, retaining the member's spelling where it is bound. */
let published = (declared, checked) =>
  Option.is_none(Typ.dependency(declared))
    ? checked
    : Typ.map_term(
        ~f_typ=
          TypWalk.once((continue, ty) => {
            let (head, args) = Typ.head_and_args(ty);
            switch (private_name(head)) {
            | None => continue(ty)
            | Some(called) =>
              switch (Typ.written_term(called.name)) {
              | TypeMember({ up: 0, _ }) =>
                IdTagged.with_called(
                  [
                    {
                      ...called,
                      args: called.args @ List.map(args, ~f=continue),
                    },
                  ],
                  Typ.temp(Unknown(Internal)),
                )
              /* Only a member of this seal can keep its spelling after erasure. */
              | _ => Typ.temp(Unknown(Internal))
              }
            };
          }),
        declared,
      );

/* What two types say together, which has to hold however the label holes of the
   program are filled, and whatever its type variables stand for: a cast that goes
   through must still go through then. So types that differ in a label hole do not
   meet yet, and a cast between them waits. The same hole on both sides is no
   difference. */
let meet_for_good = (ty1: Typ.t, ty2: Typ.t): option(Typ.t) => {
  let+ met =
    Typ.meet(~labels_known=true, with_variables([ty1, ty2]), ty1, ty2);
  met |> keep_private_name(ty1) |> keep_private_name(ty2);
};

/* Whether [ty1] says all that [ty2] does, whatever their variables stand for. */
let says_all = (ty1: Typ.t, ty2: Typ.t): bool =>
  Typ.is_more_precise(with_variables([ty1, ty2]), ty1, ty2);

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
    Typ.meet(with_variables([ty_con, ty]), ty_con, ty);
  } else {
    meet_for_good(ty_con, ty);
  };

/* Whether pushing an ascription through a list's or tuple's parts gave
   back the very same parts. Then the value already had the type -- plain
   data, well typed, no function to wrap -- and the push gives the value
   itself rather than a copy of it: no new nodes, and the same objects for
   anything downstream that keeps values by identity. A part that already
   carries the cast can come back unchanged even in a single step. */
let unchanged = (ds: list('a), ds': list('a)): bool =>
  List.for_all2_exn(ds, ds', ~f=(d, d') => phys_equal(d, d'));

/* What [ty] is, as statics finds it (Typ.head), so a match that statics accepts
   at a type is not stuck at it. */
let view_of = ty => Typ.view(with_variables([ty]), ty);
let head_of = (ty: Typ.t): Typ.t => Typ.head(with_variables([ty]), ty);

/* Direct counterpart to the constructor check in [refinement]. A
   signature in a payload can defer a check to that payload's cast. */
[@for_tests]
let unrolled_consistent = (ty_rec: Typ.t, ty: Typ.t): bool =>
  Option.is_some(meet_with_payload(head_of(ty_rec), ty));

/* The answer to a question about two types in the empty context, remembered by
   their hashes (TypHash). Past 4096 pairs all of a question's answers are
   dropped.

   VALID for good. Only the ids of signature holes matter to a cast,
   and the hash includes them. An embedded type has no aliases in it
   (StaticsBase.embedded_typ). */
let by_hashes = (answer: (Typ.t, Typ.t) => 'a): ((Typ.t, Typ.t) => 'a) => {
  let answers = Hashtbl.Poly.create(~size=64, ());
  (ty1, ty2) =>
    switch (Typ.hash_for_cast(ty1), Typ.hash_for_cast(ty2)) {
    | (Some(h1), Some(h2)) =>
      if (Hashtbl.length(answers) > 4096) {
        Hashtbl.clear(answers);
      };
      Hashtbl.find_or_add(answers, (h1, h2), ~default=() =>
        answer(ty1, ty2)
      );
    | (None, _)
    | (_, None) => answer(ty1, ty2)
    };
};

/* What a constructor's own type becomes where it is ascribed another: it is the
   same if it says all that the other does, and what the two say together if
   not. The value then has the type it was ascribed: `None` of type `Option(?)`
   at `Option(Int -> Int)` holds functions from there on, which `==` looks at.
   So the two have to meet for good, also in a part that the constructor does not
   use: `None` has the labels of its type, as `Some` has. An argument is cast to
   what the constructor then takes. Even at the same sum a module may
   have to pass through a guard. */
type refinement =
  | Same
  | To(Typ.t);

/* A polymorphic constructor must take its types before a value.
   An unbound constructor can still take a value. */
let constructor_arity = (d: DHExp.t) =>
  switch (DHExp.term_of(d)) {
  | Constructor(_, Some(Some(ty))) =>
    switch (view_of(ty)) {
    | Arrow(_) => `Value
    | Poly(_) => `Types
    /* The constructor already has its result type. */
    | _ => `Nullary
    }
  | Constructor(_, None | Some(None)) => `Value
  /* Only constructors have this calling convention. */
  | _ => `Not_constructor
  };

let is_nullary = d => Poly.equal(constructor_arity(d), `Nullary);
let takes_value_arg = d => Poly.equal(constructor_arity(d), `Value);

/* A hole or an unfinished computation could still give a function.
   A known data value or an incompatible inner cast cannot. */
let rec may_take_argument = (d: DHExp.t): bool => {
  let d = DHExp.strip_value_layers(~casts=false, d);
  switch (d.term) {
  | Constructor(_) => takes_value_arg(d)
  | Asc(inner, ty) =>
    switch (Typ.written_term(head_of(ty))) {
    | Arrow(_)
    | Unknown(_)
    /* Stuck on a variable or an abstract type, which can stand for an arrow. */
    | Var(_)
    | TypParamAp(_)
    | ProdProjection(_)
    | Path(_)
    | TypeMember(_) => may_take_argument(inner)
    | Atom(_)
    | DrvQuoteTy(_)
    | Label(_)
    | List(_)
    | Sum(_)
    | Prod(_)
    | ProdExtension(_)
    | Poly(_)
    | Sig(_)
    /* No value has one of these. */
    | TypAbs(_)
    | TypTuple(_)
    | Deferral => false
    /* No head is one of these; what is inside decides. */
    | Rec(_)
    | Parens(_)
    | Projector(_) => may_take_argument(inner)
    }
  | Ap(_, { term: Constructor(_), _ }, _)
  | Atom(_)
  | DrvQuote(_)
  | LabelLit(_)
  | ListLit(_)
  | Cons(_)
  | ListConcat(_)
  | Tuple(_)
  | TypFun(_)
  | Module(_) => false
  | Fun(_)
  | BuiltinFun(_)
  | DeferredAp(_)
  /* Nothing says yet what these give. */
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
  | Closure(_)
  | Ap(_)
  | TypAp(_)
  | If(_)
  | Seq(_)
  | Test(_)
  | HintedTest(_)
  | Filter(_)
  | Parens(_)
  | Projector(_)
  | UnOp(_)
  | BinOp(_)
  | Match(_)
  | TupleExtension(_)
  | ModuleExp(_) => true
  };
};

/* A function under a cast that stays on it, with the argument and result type it
   is cast to: a builtin, a partial application or a value-taking constructor,
   which have no body to put the cast in, or something not yet a value. The type
   can be a recursive one that unrolls to a function type, as `F` is in
   `type F = Int -> F`. None for a value that is no function (including a
   nullary or polymorphic constructor, or a cast to a non-function type): its
   cast has failed, and stays on the callee. */
let cast_function = (d: DHExp.t): option((DHExp.t, Typ.t, Typ.t)) =>
  switch (DHExp.term_of(d)) {
  | Asc(d, ty) =>
    switch (view_of(ty)) {
    | Arrow(t1, t2) when may_take_argument(d) => Some((d, t1, t2))
    /* A failed cast stays on its operand. */
    | _ => None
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
      switch (Option.map(DHExp.constructor_type(d), ~f=Typ.written_term)) {
      | Some(Poly(tp, _)) => Some(tp)
      /* It may be under another cast. */
      | _ => Option.map(cast_constructor(d), ~f=((_, tp, _)) => tp)
      };
    switch (view_of(ty)) {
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
  | ListLit((ds, _)) => Some(ds)
  | Cons(d1, d2, _) => Some([d1, d2])
  | Atom(_)
  | Fun(_)
  | TypFun(_)
  | BuiltinFun(_)
  | LabelLit(_)
  | DrvQuote(_)
  | DeferredAp(_) => Some([])
  /* A meta constructor stands for any term (Equality) */
  | Constructor(name, _) =>
    String.is_prefix(name, ~prefix="$") ? None : Some([])
  /* As in Transition, one that takes no argument cannot be applied. */
  | Ap(_, { term: Constructor(name, _), _ } as ctor, d) =>
    String.is_prefix(name, ~prefix="$") || !takes_value_arg(ctor)
      ? None : Some([d])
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

/* Whether a cast of the constructor [d], which takes an argument or a type, to
   [ty] says nothing that it does not: it is then neither shown nor kept beside
   the one to its own type. */
let says_nothing_new = (d: DHExp.t, ty: Typ.t): bool =>
  switch (DHExp.constructor_type(d)) {
  | Some(own) =>
    switch (Typ.written_term(own)) {
    | Arrow(_)
    | Poly(_) =>
      Option.is_some(meet_with_payload(own, ty)) && says_all(own, ty)
    /* Only constructors taking an argument or type have this implicit cast. */
    | _ => false
    }
  | None => false
  };

/* Whether nothing in `d` is still to run or to be filled in, nor is a cast that
   failed. What a function does when it is called is not looked at. */
let rec is_finished = (d: DHExp.t): bool =>
  switch (DHExp.term_of(d)) {
  /* A label that is a hole is still to be filled in. */
  | Tuple(es)
  | DeferredAp(_, es) when List.exists(es, ~f=TupleEntry.label_unknown) =>
    false
  /* parts_of_value names every form, and gives None for each that is no
     value yet. */
  | _ => Option.exists(parts_of_value(d), ~f=List.for_all(~f=is_finished))
  };

/* A cast may remain on a module to protect members a hole could
   replace. A cast to { ? } tells us nothing about the members. One
   left by [seal] still states their full types, even for members after
   the last hole, and does not cast them a second time. */
let guard = (ty: Typ.t) =>
  switch (Typ.written_term(ty)) {
  | Sig(Closed(s)) =>
    switch (ClosedSig.guard(s)) {
    | Some(_) as guard => guard
    | None => Typ.written_any_module(ty) ? Some([]) : None
    }
  | _ => None
  };

let guard_type = (~assumed, s) =>
  Sig(Closed(ClosedSig.sealed(~assumed, Sig.closed(s)))) |> Typ.temp;

let guarded = (d: DHExp.t) =>
  switch (DHExp.term_of(d)) {
  | Asc(
      { term: Module(items) | Closure(_, { term: Module(items), _ }), _ } as e,
      ty,
    ) =>
    switch (Typ.written_term(ty)) {
    | Sig(s) =>
      let+ assumed = guard(ty);
      (e, items, Sig.members(Sig.items(s)), assumed);
    /* Only a signature supplies members for the guard. */
    | _ => None
    }
  | _ => None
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
  /* A hole can change a module's members, never its outer shape.
     Lift the whole value with its guard, so the field cast still
     waits on any member the hole could replace. */
  | Module(items)
  | Closure(_, { term: Module(items), _ }) =>
    Option.is_some(Mod.value_bindings(items))
  | Asc(_) when Option.is_some(guarded(d)) => true
  /* any other form */
  | _ => Option.is_some(parts_of_value(d))
  };

/* A seal erases a definition, but its public signature still says
   how many parameters the member takes. Read that declaration when
   checking another view, including a cast through unknown. */
let hidden_kind = (name, ty: Typ.t) =>
  switch (Typ.written_term(ty)) {
  | Unknown(Erased(public)) =>
    switch (Typ.written_term(public)) {
    | Sig(s) =>
      switch (Sig.lookup(Sig.members(Sig.items(s)), TypeRoot(name))) {
      | Abstract(_, _, params) => Some(Sig.hidden_kind(params))
      | Manifest(_)
      | Missing => None
      }
    /* Only a public signature can declare the hidden member. */
    | _ => None
    }
  | _ => None
  };
let accepts_kind = (name, ty, kind) => {
  let actual =
    Option.value_or_thunk(hidden_kind(name, ty), ~default=() =>
      Kinding.kind_of_typ(Ctx.empty, ty)
    );
  TypKind.consistent(actual, kind);
};

let member_cast_type = (items, own_types) => {
  /* Check even a selection from an unfinished module at the module's
     own representation. What remains relative after reading each
     member on its own is exactly the abstract part of the signature. */
  let rec representation = (members, path) =>
    switch (path) {
    | [] => None
    | [name] =>
      let types =
        phys_equal(members, items) ? own_types : Mod.type_bindings(members);
      Option.map(Map.find(types, name), ~f=snd);
    | [first, ...rest] =>
      let* m = Mod.member(members, first);
      switch (DHExp.term_of(m)) {
      | Module(inner)
      | Closure(_, { term: Module(inner), _ }) =>
        representation(inner, rest)
      | _ => None
      };
    };
  Typ.map_dependencies(~f=(~out, ~call, path, reference) =>
    out != 0
      ? reference
      : (
        /* A call's result is not a field to look up. No application
           is evaluated for a cast at its abstract type. */
        switch (call ? None : representation(items, path)) {
        | Some(own) =>
          IdTagged.with_called(
            [
              {
                name: reference,
                args: [],
              },
            ],
            own,
          )
        | None => Typ.temp(Unknown(Internal))
        }
      )
  );
};

/* A cast that only leaves out other members (ModuleHelpers.leave_out). */
let cast_member = (~cast, s, x, ty, v) =>
  ClosedSig.keeps(Sig.closed(s), x) ? v : cast(v, ty);

/* The module of [items], which is [e], at the signature [s], or
   just its [select] member while a later item is still pending.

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
   ([guarded]), only a member already declared or one defined after all
   the holes is known. */
let seal =
    (
      ~cast: (DHExp.t, Typ.t) => DHExp.t,
      ~known: option(list(Sig.member)),
      ~assumed=[],
      ~select: option(string)=?,
      e: DHExp.t,
      items: list(Mod.t),
      s: TermBase.signature,
    )
    : option(DHExp.t) => {
  let declarations = Typ.sig_members(s);
  let members =
    declarations
    |> List.filter_map(~f=(m: Sig.member) =>
         switch (m) {
         | Val(x, ty) => Some((x, ty))
         | TypeAbstract(_)
         | TypeManifest(_) => None
         }
       );
  let holes = Mod.holes(items);
  let keeps = Sig.holes(Sig.items(s));
  let last_hole = is_hole =>
    List.foldi(items, ~init=-1, ~f=(i, last, item) =>
      is_hole(item) ? i : last
    );
  let last_type_hole = last_hole(Mod.is_type_hole);
  /* A type item sealing drops, one shadowed by a later item of its name
     or one the signature neither declares nor lets a hole item keep, is
     replaced in later items by its definition, so the sealed module
     mentions no type it does not bind, and a member of the same name
     placed first cannot capture a mention. */
  let is_type_member = name => Sig.has_type(declarations, name);
  let own_types = Mod.type_bindings(items);
  let private_cast = member_cast_type(items, own_types);
  let is_last_of_name = (i, name) =>
    Option.exists(Map.find(own_types, name), ~f=((j, _)) => i == j);
  let is_declared = x => Option.is_some(Sig.find_value(declarations, x));
  let keep_hole = item =>
    keeps.values
    && Mod.is_value_hole(item)
    || keeps.types
    && Mod.is_type_hole(item);
  let keeps_holes = List.exists(items, ~f=keep_hole);
  let kept_type = (i, name) =>
    is_last_of_name(i, name) && (is_type_member(name) || keeps.types);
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
            switch (Mod.type_name(item)) {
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
  /* The signature can say what a missing definition has to be,
     but not what fills the unknowns in it. A later cast demanding
     more has to wait for the missing definition. */
  let assumed_type = Set.mem(String.Set.of_list(assumed));
  let type_member = (name, declared) => {
    let ty = private_cast(declared);
    let+ checked =
      switch (Map.find(own_types, name)) {
      | Some((_, own)) when assumed_type(name) && !says_all(own, ty) => None
      | Some((_, own))
          when
            Option.exists(hidden_kind(name, own), ~f=kind =>
              !accepts_kind(name, ty, kind)
            ) =>
        None
      | Some((_, own)) => meet_for_good(own, ty)
      | None => holes.types ? Some(ty) : None
      };
    /* Only the references to abstract siblings are private. A ?
       alongside one retains what the implementation said there. */
    let view =
      Typ.has_unknown(declared) && Option.is_some(Typ.dependency(declared))
        ? private_cast(
            Typ.refine_member(
              with_variables([declared, checked]),
              declared,
              checked,
            ),
          )
        : ty;
    published(view, checked);
  };
  let after_holes =
    lazy(
      List.drop(items, last_hole(Mod.is_value_hole) + 1)
      |> List.concat_map(~f=Mod.labels)
      |> String.Set.of_list
    );
  let after = (m: Sig.member) =>
    switch (m) {
    | Val(x, _) => Set.mem(Lazy.force(after_holes), x)
    | TypeManifest(name, _)
    | TypeAbstract(name, _) =>
      Option.exists(Map.find(own_types, name), ~f=((i, _)) =>
        i > last_type_hole
      )
    };
  let fits = labels => {
    let names = String.Set.of_list(labels);
    List.for_all(declarations, ~f=(m: Sig.member) =>
      Option.for_all(known, ~f=known => after(m) || Sig.contains(known, m))
      && (
        switch (m) {
        | Val(x, _) => holes.values || Set.mem(names, x)
        | TypeAbstract(name, params) =>
          switch (Map.find(own_types, name)) {
          | None => holes.types
          | Some((_, own)) =>
            accepts_kind(name, own, Sig.hidden_kind(params))
          }
        | TypeManifest(name, ty) => Option.is_some(type_member(name, ty))
        }
      )
    );
  };
  let checked = (x, ty, term) => {
    let raw = Mod.fresh(term);
    Typ.has_projection(ty) && Option.is_some(Typ.dependency(ty))
      ? Mod.with_exports([(x, ty)], raw) : raw;
  };
  let cast_member = (x, ty, v) =>
    cast_member(~cast, s, x, private_cast(ty), v);
  /* Substitution keeps each item's kind. Only visit the contents of
     a pending module if a selection asks for an earlier binding. */
  let bindings = Mod.value_bindings(items);
  let picked =
    switch (bindings) {
    | None => None
    | Some(_) when Option.is_some(select) => None
    | Some(bindings) when !fits(List.map(bindings, ~f=fst)) => None
    | Some(_) =>
      let items = substituted();
      Mod.value_bindings(items)
      |> Option.map(~f=bindings => {
           let lookup = Mod.member(items);
           let declared =
             members
             |> List.map(~f=((x, ty: Typ.t)) => {
                  let d =
                    switch (lookup(x)) {
                    | Some(v) => cast_member(x, ty, v)
                    | None => cast(DHExp.fresh(EmptyHole), private_cast(ty))
                    };
                  checked(x, ty, ModVal(x, d));
                });
           let undeclared =
             keeps.values
               ? List.filter(bindings, ~f=((x, _)) => !is_declared(x))
                 |> List.map(~f=((x, v)) => Mod.fresh(ModVal(x, v)))
               : [];
           let type_members =
             declarations
             |> List.filter_map(~f=(m: Sig.member) =>
                  switch (m) {
                  | TypeManifest(name, ty) =>
                    type_member(name, ty)
                    |> Option.map(~f=def =>
                         checked(
                           name,
                           ty,
                           ModType(
                             TPat.fresh(Var(TyVar.of_written(name))),
                             def,
                           ),
                         )
                       )
                  | TypeAbstract(name, _) =>
                    Some(
                      Mod.fresh(
                        ModType(
                          TPat.fresh(Var(TyVar.of_written(name))),
                          /* No representation leaves the seal. A step
                             checked again must still give the module
                             its public signature, including equations
                             between this member and its siblings. */
                          Typ.temp(
                            Unknown(Erased(guard_type(~assumed, s))),
                          ),
                        ),
                      ),
                    )
                  | Val(_) => None
                  }
                );
           let extra_types =
             List.filteri(items, ~f=(i, item) =>
               switch (Mod.type_name(item)) {
               | Some(name) => kept_type(i, name) && !is_type_member(name)
               | None => false
               }
             );
           if (keeps_holes) {
             /* Each stays at its place, before a hole item or after it. */
             let member = (item: Mod.t): option((bool, string)) =>
               switch (Mod.type_name(item)) {
               | Some(name) => Some((true, name))
               | None =>
                 List.hd(Mod.labels(item))
                 |> Option.map(~f=label => (false, label))
               };
             /* The last occurrence in the source gets the first cast
                member of that name and sort. Any unplaced declarations
                still follow the written items, in signature order. */
             let cast = type_members @ extra_types @ declared @ undeclared;
             module Index = Stdlib.Hashtbl;
             let count = List.length(cast);
             let first = Index.create(count);
             List.iteri(
               cast,
               ~f=(i, item) => {
                 let key = member(item);
                 if (!Index.mem(first, key)) {
                   Index.add(first, key, (i, item));
                 };
               },
             );
             let taken = Array.create(~len=count, false);
             let placed =
               List.fold_right(items, ~init=[], ~f=(item, rest) =>
                 if (Mod.is_hole_item(item)) {
                   keep_hole(item) ? [item, ...rest] : rest;
                 } else {
                   switch (Index.find_opt(first, member(item))) {
                   | Some((i, out)) when !taken[i] =>
                     taken[i] = true;
                     [out, ...rest];
                   | _ => rest
                   };
                 }
               );
             placed @ List.filteri(cast, ~f=(i, _) => !taken[i]);
           } else {
             type_members @ extra_types @ declared @ undeclared;
           };
         });
    };
  let wrap = items => {
    let sealed =
      IdTagged.fast_copy(DHExp.rep_id(e), Module(items) |> DHExp.fresh);
    let assumed =
      !holes.types && List.is_empty(assumed)
        ? []
        : List.filter_map(items, ~f=(item: Mod.t) =>
            switch (item.term, Mod.type_name(item)) {
            | (ModType(_, def), Some(name))
                when
                  (assumed_type(name) || !Map.mem(own_types, name))
                  && Typ.has_unknown(def) =>
              Some(name)
            | _ => None
            }
          );
    if (keeps_holes || !List.is_empty(assumed)) {
      Asc(sealed, guard_type(~assumed, s)) |> DHExp.fresh;
    } else {
      sealed;
    };
  };
  switch (select, bindings) {
  | (Some(name), None) =>
    /* A binding may be ready even if a later pattern cannot match.
       Project only a declared member, with its usual cast and all the
       signature's checks. Mod.member rules out a later redefinition. */
    let* ty = List.Assoc.find(members, name, ~equal=String.equal);
    let* () =
      Option.some_if(fits(List.concat_map(items, ~f=Mod.labels)), ());
    let+ v = Mod.member(substituted(), name);
    cast_member(name, ty, v);
  | (Some(_), Some(_)) => None
  | (None, _) => Option.map(picked, ~f=wrap)
  };
};
/* Whether a value cast to [ty] would be lifted into a tuple of one label. */
let is_lifted_at = (ty: Typ.t): bool =>
  Option.is_some(
    LabeledTupleStaticsHelpers.sole_labeled_field(Ctx.empty, ty),
  );

/* Whether a cast to [ty] may lift a value, or a part of one, into a tuple of
   one label. Unlike a check, lifting allocates a new wrapper, so dropping a
   middle cast to or across such a type changes the result. */
let may_lift: Typ.t => bool = Typ.somewhere(is_lifted_at);

let has_label_hole: Typ.t => bool =
  Typ.somewhere(ty =>
    switch (Typ.written_term(ty)) {
    | Prod(entries) => List.exists(entries, ~f=TupleEntry.label_unknown)
    /* No other form has labels of its own. */
    | _ => false
    }
  );

/* Equality checks constructor types and retained module definitions.
   A label in either may still change which values can be compared. */
let rec contains_open_label = (d: DHExp.t): bool => {
  let own =
    switch (DHExp.term_of(d)) {
    | Constructor(_, Some(Some(ty))) =>
      switch (Typ.written_term(ty)) {
      | Arrow(_) => false
      | _ => has_label_hole(ty)
      }
    | Ap(_, { term: Constructor(_, Some(Some(ty))), _ }, _) =>
      has_label_hole(ty)
    | Module(items) =>
      Map.exists(Mod.type_bindings(items), ~f=((_, ty)) =>
        has_label_hole(ty)
      )
    /* No other data has a type that counts for [==]. */
    | _ => false
    };
  own
  || Option.exists(
       parts_of_value(d),
       ~f=List.exists(~f=contains_open_label),
     );
};

/* Filling a type label can settle the meet, but cannot change the data
   compared or repair an independent mismatch elsewhere in the operands. */
let awaits_label = (a: DHExp.t, b: DHExp.t) =>
  (contains_open_label(a) || contains_open_label(b))
  && DHExp.ty_comparable(~labels_known=false, a, b)
  && Option.is_some(DHExp.poly_equal(a, b));

let holds_list: Typ.t => bool =
  Typ.somewhere(ty =>
    switch (Typ.written_term(ty)) {
    | List(_) => true
    /* No other form is a list. */
    | _ => false
    }
  );

/* Whether a cast to `last` after a cast to `first` gives a list an element
   type that one cast to their meet would not. A list's element type is what
   its elements were last cast to, so it does where `last` has a list of less:
   `([] : [Int]) : [?]` is a list of `?`, and `[] : [Int]` is not. A `?` leaves
   a list as it is. A function's argument goes through the casts the other way
   round. The two types are consistent. Where the answer is not plain it is
   yes: casts taken one by one are always right.

   It is plain where the types are written out. Two that are not the same as
   written, one of them recursive, are looked into only to see that they are sums.
   To go on unrolling them need not end: an argument can grow with each, as in
   `type T(a) = (T([a]), [Int])`, so that no pair comes up again. Typ.meet has
   ways to decide such types, or to say that it cannot. */
let overrides = {
  let compare = (first: Typ.t, last: Typ.t): bool => {
    /* The pairs looked at so far. Each is looked at once, as one type can be in
       many places of another: had it answered yes, that would be the answer. */
    let seen = Hashtbl.Poly.create();
    let rec go = (~first: Typ.t, ~last: Typ.t): bool =>
      (holds_list(first) || holds_list(last))
      && (
        switch (TypHash.hash(first), TypHash.hash(last)) {
        | (Some(h1), Some(h2)) =>
          !Poly.equal(h1, h2)
          && (
            switch (Hashtbl.add(seen, ~key=(h1, h2), ~data=())) {
            | `Duplicate => false
            | `Ok => in_parts(~first, ~last)
            }
          )
        | (None, _)
        | (_, None) => !Typ.fast_equal(first, last)
        }
      )
    and in_parts = (~first, ~last) =>
      switch (Typ.written_term(first), Typ.written_term(last)) {
      | (Unknown(_), _)
      | (_, Unknown(_)) => false
      | (List(a), List(b)) => !says_all(b, a) || go(~first=a, ~last=b)
      | (Arrow(a1, r1), Arrow(a2, r2)) =>
        go(~first=a2, ~last=a1) || go(~first=r1, ~last=r2)
      | (Prod(tys1), Prod(tys2)) =>
        switch (
          TupleEntry.line_up_all(
            List.map(tys1, ~f=Typ.label_claim),
            List.map(tys2, ~f=Typ.label_claim),
          )
        ) {
        | Fit(_) =>
          List.exists2_exn(tys1, tys2, ~f=(first, last) =>
            go(~first=TupleEntry.value(first), ~last=TupleEntry.value(last))
          )
        | MayFit(_)
        | Misfit => true
        }
      | (Poly(_, first), Poly(_, last)) => go(~first, ~last)
      /* Another form, or one that is not written out */
      | _ =>
        switch (view_of(first), view_of(last)) {
        /* A constructor keeps what its types say together (refinement). */
        | (Sum(_), Sum(_)) => false
        | (_, _) => true
        }
      };
    go(~first, ~last);
  };
  let remembered = by_hashes(compare);
  (~first: Typ.t, ~last: Typ.t) => remembered(first, last);
};

/* A refinement as it is remembered: by hash, so for all types equal to the two,
   which can have been written by other names. The one it was ascribed is the one
   at hand, and one made of both has no names. */
type remembered =
  | Its_own
  | As_ascribed
  | Made(Typ.t);

/* The refinement of a constructor's own type [ty_con] by [ty], the type it is
   ascribed; None if the two, unrolled, do not meet for good: the question the
   constructor arms of [transition] ask. Every constructor application the
   evaluator ascribes asks it of two copies of the same sum type, a full meet
   each time; the copies are fresh objects, and [by_hashes] recognizes them.
   Whether types meet, and the meet but for how a `?` in it came about, ignore an
   Unknown's provenance, as the hash does. The type of a refinement has the ids of
   the first pair, which are temporary ones. */
let refinement = {
  let remembered =
    by_hashes((ty_con, ty) => {
      let+ met = meet_with_payload(ty_con, ty);
      says_all(ty_con, ty)
        ? Its_own
        : Typ.fast_equal(met, ty) ? As_ascribed : Made(Typ.nameless(met));
    });
  (ty_con: Typ.t, ty: Typ.t) => (
    Option.map(
      remembered(ty_con, ty),
      ~f=
        fun
        | Its_own => Same
        | As_ascribed => To(ty)
        | Made(met) => To(met),
    ):
      option(refinement)
  );
};
let consistent_by_hash = (ty_con: Typ.t, ty: Typ.t): bool =>
  Option.is_some(refinement(ty_con, ty));

/* The one type that a cast to `first` and then one to `last` are a cast to, or
   None if they have to stay two: where they do not meet for good, and where the
   second overrides an element type of the first. */
let as_one_cast = (~first: Typ.t, ~last: Typ.t): option(Typ.t) => {
  let* met = meet_for_good(last, first);
  overrides(~first, ~last) ? None : Some(met);
};

/* Two equal-looking signatures can contain independently fillable
   holes. Omit a cast only when they also agree at the hole sites and
   the arguments visible there, as for an explicit sequence of casts. */
let same_cast = (a, b) =>
  phys_equal(a, b)
  || Typ.fast_equal(a, b)
  && (!Typ.has_hole_item(a) || Option.is_some(meet_for_good(a, b)));

/* Whether a cast to `ty` leaves every value as it is that a cast to `from` has
   left as it is: the elements of a list that carries `from`, for which nobody
   then has to go through them. `from` says all that `ty` does, whatever fills
   the label holes, and no list in an element would carry less from there on.
   A cast at a label hole can stick even at the same type. A module is
   asked itself: one with a hole item goes into a cast to `{ ? }`, and its
   type does not say that it has one. */
let leaves_as_is = {
  let compare =
    by_hashes((from, ty) =>
      Option.is_some(meet_for_good(from, ty))
      && says_all(from, ty)
      && !overrides(~first=from, ~last=ty)
    );
  (~joining=false, ~from: Typ.t, ty: Typ.t) =>
    if (has_label_hole(ty)) {
      false;
    } else if (same_cast(from, ty)) {
      /* Cons and append can keep a list's own elements. A cast
         explicitly to the same type can still seal a pending item. */
      joining || !Typ.knows_a_module(from);
    } else {
      !Typ.knows_a_module(from)
      && (Typ.written_unknown(ty) || compare(from, ty));
    };
};

/* `d` under one more cast, where `d` is not evaluated yet and may be never:
   the body and the parameter of a function that is cast. Casts that are one
   become one; of others in a row, a type is kept only where it is first and
   where it is last, since what it checks between the two is checked, and
   what it says of a list's elements is said again. So however often a
   function is cast, it holds no more than two casts to each type.
   `split` takes the outermost cast off; `recast(d, d', t)` is `d`, a cast,
   with another operand and type, and `d`'s id, which a probe may be on.
   `inner_first` is the order in which the casts apply: a parameter's go from
   the outside in. The law "casts in a row are the casts one by one"
   (Test_Evaluator_ListTypes) holds this to what the casts give by themselves. */
let add_cast =
    (
      ~split: 'd => option(('d, Typ.t)),
      ~cast: ('d, Typ.t) => 'd,
      ~recast: ('d, 'd, Typ.t) => 'd,
      ~inner_first: bool,
      d: 'd,
      t: Typ.t,
    )
    : 'd => {
  let rec has = (t, d) =>
    switch (split(d)) {
    | Some((d, t')) => same_cast(t', t) || !may_lift(t') && has(t, d)
    | None => false
    };
  let rec without_middle = (t, d) =>
    if (may_lift(t)) {
      d;
    } else {
      switch (split(d)) {
      | Some((_, t')) when may_lift(t') => d
      | Some((d', t')) when has(t, d') =>
        let rest = without_middle(t, d');
        if (same_cast(t', t)) {
          rest;
        } else if (phys_equal(rest, d')) {
          d;
        } else {
          recast(d, rest, t');
        };
      | Some(_)
      | None => d
      };
    };
  let apart = () => cast(without_middle(t, d), t);
  switch (split(d)) {
  /* What is cast to `?` stays as it is. */
  | _ when Typ.written_unknown(t) => d
  | Some((d', t')) =>
    let (first, last) = inner_first ? (t', t) : (t, t');
    switch (
      same_cast(first, last)
        ? Some(keep_private_name(t, t')) : as_one_cast(~first, ~last)
    ) {
    | Some(one) =>
      let rec without_repeats = d =>
        switch (split(d)) {
        | Some((d, t')) when same_cast(t', one) => without_repeats(d)
        | Some(_)
        | None => d
        };
      let rest = without_middle(one, without_repeats(d'));
      /* Even a cast at the same type can hide its name at a
         signature boundary, for instance on a function parameter. */
      phys_equal(rest, d')
      && (
        phys_equal(one, t')
        || same_cast(one, t')
        && Option.is_none(private_name(one))
      )
        ? d : recast(d, rest, one);
    | None => apart()
    };
  | None => apart()
  };
};

let add_cast_exp: (DHExp.t, Typ.t) => DHExp.t =
  add_cast(
    ~split=
      d =>
        switch (DHExp.term_of(d)) {
        | Asc(d, t) => Some((d, t))
        /* Nothing else is a cast. */
        | _ => None
        },
    ~cast=(d, t) => Asc(d, t) |> DHExp.fresh,
    ~recast=
      (d, d', t) =>
        IdTagged.fast_copy(DHExp.rep_id(d), Asc(d', t) |> DHExp.fresh),
    ~inner_first=true,
  );

let add_cast_pat: (DHPat.t, Typ.t) => DHPat.t =
  add_cast(
    ~split=
      p =>
        switch (DHPat.term_of(p)) {
        | Asc(p, t) => Some((p, t))
        /* Nothing else is a cast. */
        | _ => None
        },
    ~cast=IdTagged.FreshGrammar.Pat.asc,
    ~recast=
      (p, p', t) =>
        IdTagged.fast_copy(
          DHPat.rep_id(p),
          IdTagged.FreshGrammar.Pat.asc(p', t),
        ),
    ~inner_first=false,
  );

/* Whether `d`, stuck under casts, is a value, or a cons or append that is stuck
   on a hole, which is a list whatever fills it. The first of its casts has then
   failed, and fails whatever comes after it. Anything else, a hole for one,
   may still be filled with a value that passes some of its casts and fails at
   others, or with a list that has its type by the last, so all that they ask
   has to stay. So it has where a cast only waits for a label. */
let rec has_failed = (d: DHExp.t): bool =>
  switch (DHExp.term_of(d)) {
  | Asc(d, ty) => !has_label_hole(ty) && has_failed(d)
  | Atom(_)
  | LabelLit(_)
  | ListLit(_)
  | Cons(_)
  | ListConcat(_)
  | Fun(_)
  | TypFun(_)
  | Closure(_, { term: Fun(_) | TypFun(_), _ }) => true
  | Tuple(entries) => !List.exists(entries, ~f=TupleEntry.label_unknown)
  /* One that takes an argument is a function, on which casts stay. */
  | Constructor(_, Some(Some(ty))) => is_nullary(d) && !has_label_hole(ty)
  | Ap(_, { term: Constructor(_, Some(Some(ty))), _ }, _) =>
    !has_label_hole(ty)
  /* Not surely one. */
  | _ => false
  };

/* What `d`, stuck under casts, was before it was cast on from `t`. */
let rec back_to = (t: Typ.t, d: DHExp.t): option(DHExp.t) =>
  switch (DHExp.term_of(d)) {
  | Asc(_, t') when same_cast(t', t) => Some(d)
  | Asc(d, _) => back_to(t, d)
  /* Never cast to `t`. */
  | _ => None
  };

/* `d`, stuck under casts that may still go through, under one to `t` too, if a
   cast to `t` between the first and this one can go: see add_cast. None if there
   is none. So however often it is cast on, it holds no more than two casts to
   each type. */
let cast_on = (t: Typ.t, d: DHExp.t): option(DHExp.t) => {
  let cast = add_cast_exp(d, t);
  switch (DHExp.term_of(cast)) {
  | Asc(d', _) when phys_equal(d', d) => None
  /* It holds a cast less. */
  | _ => Some(cast)
  };
};

/* Whether `d` is plainly a value of type `t` already: a literal, or a list or an
   applied constructor that carries the type, whose elements or argument have
   been cast to it. */
let has_type = (d: DHExp.t, t: Typ.t): bool =>
  switch (DHExp.term_of(d), Typ.written_term(t)) {
  | (Atom(value), Atom(cls)) => Atom.equal_cls(Atom.cls_of_t(value), cls)
  | (ListLit((_, ty0)), List(ty)) =>
    same_cast(ty0, ty) && !has_label_hole(ty) && !Typ.knows_a_module(ty)
  | (Ap(_, { term: Constructor(_, Some(Some(schema))), _ }, _), _) =>
    switch (Typ.written_term(schema)) {
    | Arrow(_, sumt) => same_cast(sumt, t) && !Typ.knows_a_module(sumt)
    /* Only an arrow schema supplies a sum result to compare. */
    | _ => false
    }
  /* Not plain. */
  | _ => false
  };

/* A cast to [t] on [e], where [e] is a cast already and the two are one. One that
   may be stuck on a label hole stays stuck: as_one_cast sees to that. The inner
   cast keeps its id, which a probe may be on, and no cast below it is touched,
   for the same reason. A guard on a module says what a hole may still change, so
   a cast on it takes a step of its own, once the guard is a value. */
let join = (e: DHExp.t, t: Typ.t): option(DHExp.t) =>
  switch (DHExp.term_of(e), Typ.written_term(head_of(t))) {
  | (Asc(_), _) when Option.is_some(guarded(e)) => None
  | (Asc(_), Unknown(_)) => Some(e)
  /* What goes through a signature with a hole item forgets members there, and
     the two together would not say so: the inner one runs first. Repeating
     precisely the same view waits on the same filling. */
  | (Asc(_, t'), _) when Typ.has_hole_item(t') =>
    Option.some_if(same_cast(t', t), e)
  // This is only necessary because sometimes we add two ascriptions and aren't marking it as a non-value
  | (Asc(e', _), _) when says_nothing_new(e', t) => Some(e)
  | (Asc(e', t'), _) =>
    let+ one = as_one_cast(~first=t', ~last=t);
    IdTagged.fast_copy(DHExp.rep_id(e), Asc(e', one) |> DHExp.fresh);
  /* Only a cast joins one. */
  | _ => None
  };

/* A cast to [t] pushed into the part [d] of a value or an expression, which may
   never be evaluated. As add_cast_exp for the body of a function, but that also
   drops casts further in, and with them what a probe on one would show. */
let push_cast = (d: DHExp.t, t: Typ.t): DHExp.t =>
  switch (join(d, t)) {
  | Some(d) => d
  | None => Asc(d, t) |> DHExp.fresh
  };

let rec transition = (~recursive=false, d: DHExp.t): option(DHExp.t) => {
  let recur = (d: DHExp.t): DHExp.t =>
    if (recursive) {
      transition(~recursive, d) |> Option.value(~default=d);
    } else {
      d;
    };
  /* A part of a value under its part of the cast, as [cast] does it. */
  let cast_part = (d: DHExp.t, t: Typ.t): DHExp.t =>
    if (!recursive) {
      push_cast(d, t);
    } else if (has_type(d, t)) {
      d;
    } else {
      recur(Asc(d, t) |> DHExp.fresh);
    };
  switch (DHExp.term_of(d)) {
  /* A fixpoint can carry the marker for synthesis on its body.
     It requests no cast, even if substitution has already exposed a
     module. Only a real unknown can make the module forget members. */
  | Asc(e, ty) when Typ.is_syn_switch(ty) => Some(e)
  | Asc(e, t) =>
    let t_head = head_of(t);
    switch (DHExp.term_of(e), Typ.written_term(t_head)) {
    /* The tuple is new, and the value keeps its id as the entry's. */
    | (_, Prod([Labeled(_, { term: Label(name), _ }, ty) as field]))
        when is_lifted_at(t) && is_value_of_field(field, e) =>
      Some(
        Tuple([TupleEntry.labeled(name, cast_part(e, ty))]) |> DHExp.fresh,
      )
    | (Asc(_), _) when Option.is_some(guarded(e)) =>
      let* (raw, items, known, assumed) = guarded(e);
      let forget = () => {
        let ty =
          List.is_empty(assumed)
            ? Typ.any_module
            : guard_type(
                ~assumed,
                Closed(ClosedSig.of_items([Sig.temp(EmptyHole)])),
              );
        Some(Asc(raw, ty) |> DHExp.fresh);
      };
      switch (Typ.written_term(t_head)) {
      | Unknown(_) => forget()
      | Sig(_) when Typ.written_any_module(t_head) => forget()
      | Sig(s) =>
        seal(~cast=cast_part, ~known=Some(known), ~assumed, e, items, s)
      | Parens(t) => transition(~recursive, Asc(e, t) |> DHExp.fresh)
      /* A module has no other type. */
      | _ => None
      };
    /* It stays in the cast to `{ ? }`, by which it is known that it went through
       `?`. */
    | (Module(items), Unknown(_)) when Mod.has_hole_item(items) =>
      Some(Asc(e, Typ.any_module) |> DHExp.fresh)
    /* What else is cast to `?` stays as it is. */
    | (_, Unknown(_)) => Some(e)
    /* Two casts are one where they can be (join). Else the first has to be taken
       first. Unless ~recursive, that is for the evaluator to do, which
       evaluates the operand of a cast that is stuck here. A cast that has
       failed there has no elements left to cast, so it is one with the next
       after all; and if their types do not meet, casting it back to a type it
       was stuck at before gives it back as it was then. So a value whose cast
       failed holds no two casts to one type, and none in a row that agree. A
       hole can become a list, so it keeps such casts too, but no three to one
       type. */
    | (Asc(e', t'), _) =>
      switch (join(e, t)) {
      | Some(joined) => Some(phys_equal(joined, e) ? e : recur(joined))
      /* The hole in the inner signature has to be filled first. */
      | None when !recursive || Typ.has_hole_item(t') => None
      | None =>
        switch (transition(~recursive, e)) {
        | Some(e) => Some(recur(Asc(e, t) |> DHExp.fresh))
        | None when !has_failed(e) => cast_on(t, e) |> Option.map(~f=recur)
        | None =>
          switch (meet_for_good(t, t')) {
          | Some(met) =>
            Some(
              recur(
                IdTagged.fast_copy(
                  DHExp.rep_id(e),
                  Asc(e', met) |> DHExp.fresh,
                ),
              ),
            )
          | None => back_to(t, e')
          }
        }
      }
    | (_, Parens(t)) =>
      /* Of a normalized type only an entry's `(?)` has parentheses. e as it
         is, not a fresh copy: its id is kept, as everywhere here, and an e
         that already has the type comes back as itself. */
      transition(~recursive, Asc(e, t) |> DHExp.fresh)
    /* At the type as written too: unrolled, the function would be put into a
       tuple here, inside the closure, where nothing finds the tuple. */
    | (Closure(ce, d), _) =>
      transition(~recursive, Asc(d, t) |> DHExp.fresh)
      |> Option.map(~f=d' =>
           phys_equal(d', d) ? e : Closure(ce, d') |> DHExp.fresh
         )
    | (Fun(p, body, closure_ty, name), Arrow(t1, t2)) =>
      let p' = add_cast_pat(p, t1);
      let body' = add_cast_exp(body, t2);
      phys_equal(p', p) && phys_equal(body', body)
        ? Some(e)
        : Some(
            IdTagged.fast_copy(
              DHExp.rep_id(e),
              Fun(p', body', closure_ty, name) |> DHExp.fresh,
            ),
          );
    | (BuiltinFun(_) | DeferredAp(_), Arrow(t1, t2))
        when Typ.written_unknown(t1) && Typ.written_unknown(t2) =>
      Some(e)
    | (Module(items), Sig(s)) =>
      switch (guard(t_head)) {
      | Some([]) when !Mod.has_hole_item(items) => Some(e)
      | Some(_) => None
      | None => seal(~cast=cast_part, ~known=None, e, items, s)
      }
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
          TupleEntry.map(cast_part(_, TupleEntry.value(ty)), entry)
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
    | (Atom(_), Atom(_)) => has_type(e, t_head) ? Some(e) : None
    | (LabelLit(l), Label(l')) when String.equal(l, l') => Some(e)
    | (DrvQuote(_, s), DrvQuoteTy(s')) when DrvSort.equal(s, s') => Some(e)
    /* A list's elements have been cast to the type it carries. Without
       ~recursive this is a step the stepper shows, on each element. */
    | (ListLit(_), List(_)) when recursive && has_type(e, t_head) => Some(e)
    | (ListLit((ds, from)), List(ty))
        when recursive && leaves_as_is(~from, ty) =>
      Some(
        IdTagged.fast_copy(
          DHExp.rep_id(e),
          ListLit((ds, ty)) |> DHExp.fresh,
        ),
      )
    | (ListLit((ds, _)), List(ty)) =>
      let ds' = List.map(~f=cast_part(_, ty), ds);
      Some(
        IdTagged.fast_copy(
          DHExp.rep_id(e),
          ListLit((ds', ty)) |> DHExp.fresh,
        ),
      );
    | (Cons(d1, d2, ty0), List(ty)) =>
      let d1' = cast_part(d1, ty);
      let d2' = cast_part(d2, t);
      phys_equal(d1', d1) && phys_equal(d2', d2) && same_cast(ty0, ty)
        ? Some(e)
        : Some(
            IdTagged.fast_copy(
              DHExp.rep_id(e),
              Cons(d1', d2', ty) |> DHExp.fresh,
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
        TypFun(tp, add_cast_exp(body, body_ty), name) |> DHExp.fresh,
      );
    /* Wait for the condition to choose a branch. While it is stuck the
       evaluator still sees names where the stepper already sees values. */
    | (If(_), _) => None
    | (Match(scrut, rules), _) =>
      Some(
        IdTagged.fast_copy(
          DHExp.rep_id(e),
          Match(
            scrut,
            List.map(~f=((p, body)) => (p, push_cast(body, t)), rules),
          )
          |> DHExp.fresh,
        ),
      )
    | (
        Ap(
          dir,
          { term: Constructor(c, Some(Some(schema))), _ } as con,
          payload,
        ),
        Sum(_),
      ) =>
      let* (input, sumt) =
        switch (Typ.written_term(schema)) {
        | Arrow(input, sumt) when consistent_by_hash(sumt, t) =>
          Some((input, sumt))
        /* Require both an argument schema and a compatible sum result. */
        | _ => None
        };
      let* refinement = refinement(sumt, t);
      switch (refinement) {
      /* The type of a module does not say whether it has a hole item, and so has
         to be cast (leaves_as_is). */
      | Same when !Typ.knows_a_module(sumt) => Some(e)
      | Same
      | To(_) =>
        let* ascribed = Typ.get_sum_constructors(Ctx.empty, t);
        /* Even when the payload needs a cast, it is the sum's
           refinement that prescribes the type, including what each
           list in the argument carries. */
        let result =
          switch (refinement) {
          | Same => sumt
          | To(ty) => ty
          };
        let* m = Typ.get_sum_constructors(Ctx.empty, result);
        switch (ConstructorMap.get_entry(c, m)) {
        | Some(Some(t')) =>
          /* A module that goes through a signature with a hole item is cast to
             that one: what it says together with the constructor's no longer has
             the hole. */
          let ty_payload =
            switch (ConstructorMap.get_entry(c, ascribed)) {
            | Some(Some(ty)) when Typ.has_hole_item(ty) => ty
            | Some(_)
            | None => t'
            };
          /* The result keeps all the evidence from the two sums.
             The input records the cast the stored argument actually
             went through, including a guard that forgot a member. */
          let con' =
            if (phys_equal(result, sumt) && Typ.fast_equal(input, ty_payload)) {
              con;
            } else {
              let (_, rewrap) = DHExp.unwrap(con);
              Constructor(
                c,
                Some(Some(Arrow(ty_payload, result) |> Typ.temp)),
              )
              |> rewrap;
            };
          let payload' = cast_part(payload, ty_payload);
          phys_equal(payload', payload) && phys_equal(con', con)
            ? Some(e)
            : Some(
                IdTagged.fast_copy(
                  DHExp.rep_id(e),
                  Ap(dir, con', payload') |> DHExp.fresh,
                ),
              );
        | Some(None) => None
        /* One of those that a hole in the sum stands for: the type says nothing
           of its argument. */
        | None when ConstructorMap.has_bad_entry(m) => Some(e)
        | None => None
        };
      };
    | (Constructor(c, Some(Some(ty_con))), _) =>
      switch (view_of(ty_con)) {
      /* The cast stays, and looks at the argument (cast_function), which the
         constructor does not. It is the constructor's own, or says more. */
      | Arrow(_)
      | Poly(_) => None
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
    | (ListConcat(d1, d2, _), List(ty)) =>
      Some(
        IdTagged.fast_copy(
          DHExp.rep_id(e),
          ListConcat(cast_part(d1, t), cast_part(d2, t), ty) |> DHExp.fresh,
        ),
      )
    | (Let(p, e1, e2), _) =>
      Some(
        IdTagged.fast_copy(
          DHExp.rep_id(e),
          Let(p, e1, push_cast(e2, t)) |> DHExp.fresh,
        ),
      )
    | (Seq(e1, e2), _) =>
      Some(
        IdTagged.fast_copy(
          DHExp.rep_id(e),
          Seq(e1, push_cast(e2, t)) |> DHExp.fresh,
        ),
      )
    | (Parens(pe), _) =>
      Some(
        IdTagged.fast_copy(
          DHExp.rep_id(e),
          Parens(push_cast(pe, t)) |> DHExp.fresh,
        ),
      )
    | (Projector(data, pe), _) =>
      Some(
        IdTagged.fast_copy(
          DHExp.rep_id(e),
          Projector(data, push_cast(pe, t)) |> DHExp.fresh,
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

/* The value `d`, cast to `t`. */
let cast = (d: DHExp.t, t: Typ.t): DHExp.t =>
  has_type(d, t) ? d : transition_multiple(Asc(d, t) |> DHExp.fresh);

/* A guard already cast its declared values. A hole can still bind
   any of the others. An ordinary signature may be waiting on an item. */
let module_member = (d: DHExp.t, name) => {
  /* Read the binding at the first signature, then apply every narrower
     view in order. A view can drop members but cannot recover a name
     that an earlier one hid or strengthen an unchecked type member. */
  let rec select = (e, ty) => {
    let t = head_of(ty);
    switch (DHExp.term_of(e), Typ.written_term(t)) {
    | (Module(items) | Closure(_, { term: Module(items), _ }), Sig(s)) =>
      let members = Typ.sig_members(s);
      let+ v =
        if (Option.is_some(guard(t))) {
          Option.is_some(Sig.find_value(members, name))
            ? Mod.member(items, name)
            : Mod.member_through_unknown(items, name);
        } else {
          seal(~select=name, ~cast, ~known=None, e, items, s);
        };
      (members, items, v);
    /* Going through the unknown module guard forgets even the
       earlier declarations. They cannot justify an early projection. */
    | (Asc(inner, previous), Sig(s)) when !Typ.written_any_module(t) =>
      let* (visible, items, v) = select(inner, previous);
      let members = Typ.sig_members(s);
      let available = (item: Sig.member) =>
        switch (item) {
        | Val(x, _) => Option.is_some(Sig.find_value(visible, x))
        | TypeAbstract(x, params) =>
          switch (Sig.lookup(visible, TypeRoot(x))) {
          | Abstract(_, _, prior) =>
            List.length(prior) == List.length(params)
          | Manifest(ty) => accepts_kind(x, ty, Sig.hidden_kind(params))
          | Missing => false
          }
        | TypeManifest(x, ty) =>
          Option.exists(Sig.find_type_def(visible, x), ~f=from =>
            says_all(from, ty)
          )
        };
      let* () = Option.some_if(List.for_all(members, ~f=available), ());
      /* Project as if each seal had completed. A hole retains the
         undeclared members of the preceding view. The value already
         passed that check. Declared members get the same private
         instance of the cast as when sealing a completed module. */
      let keeps = Sig.holes(Sig.items(s));
      let+ v =
        switch (Sig.find_value(members, name)) {
        | None => Option.some_if(keeps.values, v)
        | Some(ty) =>
          let wanted = member_cast_type(items, Mod.type_bindings(items), ty);
          Some(cast_member(~cast, s, name, wanted, v));
        };
      let retained =
        if (keeps.types || keeps.values) {
          members
          @ List.filter(visible, ~f=m =>
              Sig.covers_member(keeps, m) && !Sig.contains(members, m)
            );
        } else {
          members;
        };
      (retained, items, v);
    | _ => None
    };
  };
  switch (DHExp.term_of(d)) {
  | Module(items)
  | Closure(_, { term: Module(items), _ }) => Mod.member(items, name)
  | Asc(e, ty) => Option.map(select(e, ty), ~f=((_, _, v)) => v)
  | _ => None
  };
};

/* The elements `ds` of a list that carries `from`, cast to `ty`. */
let cast_elements =
    (ds: list(DHExp.t), ~from: Typ.t, ty: Typ.t): list(DHExp.t) =>
  leaves_as_is(~joining=true, ~from, ty)
    ? ds : List.map(ds, ~f=cast(_, ty));

let rec input_type = (fn: DHExp.t): option(Typ.t) =>
  switch (DHExp.term_of(fn)) {
  | Closure(_, fn) => input_type(fn)
  | Fun(_, _, ty, _) => ty
  /* Nothing else has its own type with it. */
  | _ => None
  };

/* The argument `d` of a call that is stuck, cast to the type that `fn` takes, if
   that asks for labels: the cast puts values into tuples of one label, or it
   fails and shows the labels asked for. Wait for a finished argument so
   a stuck call cannot keep casting the same unfinished argument. */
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
