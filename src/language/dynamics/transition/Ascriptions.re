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
/* Whether pushing an ascription through a list's or tuple's parts gave
   back the very same parts. Then the value already had the type -- plain
   data, well typed, no function to wrap -- and the push gives the value
   itself rather than a copy of it: no new nodes, and the same objects for
   anything downstream that keeps values by identity. Only a recursive
   push (transition_multiple) can give a part back unchanged; a stepwise
   one wraps each part in a new ascription. */
let unchanged = (ds: list(DHExp.t), ds': list(DHExp.t)): bool =>
  List.for_all2_exn(ds, ds', ~f=(d, d') => phys_equal(d, d'));

/* Whether [ty_rec], unrolled, is consistent with [ty]. A self-loop has no
   unrolling and is consistent with nothing. */
let unrolled_consistent = (ty_rec: Typ.t, ty: Typ.t): bool =>
  switch (Typ.unroll(ty_rec)) {
  | Some(ty_rec) => Typ.is_consistent(Ctx.empty, ty_rec, ty)
  | None => false
  };

/* A labeled tuple's fields in its type's order, when the two have the
   same labels in other orders: every field labeled, on both sides, each
   label once. The statics put a program's own tuples in their types' order
   before it runs, so only a value made elsewhere meets its type in another
   order: a JS object from the library (HazelLibCore.of_js), its fields in
   the order of the object's keys (^ticket(703), Matthew, 2026-11-06). Pushed
   by position, such a tuple's fields each met another field's type, and a
   field whose type was not its own stayed stuck under it ((y = [1], x = 5)
   against (x = Int, y = [Int]) gave x = 5 : [Int]). None when there is
   nothing to put in order: the tuple is then pushed by position, as
   before. */
let in_type_order =
    (es: list(DHExp.t), tys: list(Typ.t)): option(list(DHExp.t)) => {
  let exp_label = (e: DHExp.t) =>
    switch (DHExp.term_of(e)) {
    | TupLabel(l, _) =>
      switch (DHExp.term_of(l)) {
      | Label(s) => Some(s)
      | _ => None
      }
    | _ => None
    };
  let typ_label = (t: Typ.t) =>
    switch (Typ.term_of(t)) {
    | TupLabel(l, _) =>
      switch (Typ.term_of(l)) {
      | Label(s) => Some(s)
      | _ => None
      }
    | _ => None
    };
  switch (
    Option.all(List.map(es, ~f=exp_label)),
    Option.all(List.map(tys, ~f=typ_label)),
  ) {
  | (Some(els), Some(tls))
      when
        !List.equal(String.equal, els, tls)
        && !List.contains_dup(els, ~compare=String.compare)
        && List.equal(
             String.equal,
             List.sort(els, ~compare=String.compare),
             List.sort(tls, ~compare=String.compare),
           ) =>
    let by_label = List.zip_exn(els, es);
    Some(
      List.map(tls, ~f=l =>
        List.Assoc.find_exn(by_label, ~equal=String.equal, l)
      ),
    );
  | _ => None
  };
};

/* (#2873's review, bug 6) Whether a value the action builtins made, by its
   internal constructor (BuiltinsAct), is one of the Named type [name]: a
   cell is a Cell or a CellIn, an action an Act or an ST, an object's handle
   an Obj, an array's a Floats32In. Any other pairing is a failed cast, as
   for any other value under the wrong type. */
let internal_fits = (c: string, name: string): bool =>
  switch (name) {
  | "Cell"
  | "CellIn" => String.equal(c, "%Cell")
  | "Act"
  | "ST" =>
    List.mem(
      ["%Pure", "%Bind", "%Get", "%Set", "%Each", "%Fields", "%New"],
      c,
      ~equal=String.equal,
    )
  | "Obj" => String.is_prefix(c, ~prefix="%obj:")
  | "Floats32In" => String.is_prefix(c, ~prefix="%arr:")
  | _ => false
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
    let* t_unrolled = Typ.unroll(t);
    switch (DHExp.term_of(e), Typ.term_of(t_unrolled)) {
    // This is only necessary because sometimes we add two ascriptions and aren't marking it as a non-value
    | (Asc(e', t'), _) =>
      let* t' = Typ.unroll(t');
      let+ t = Typ.meet(Ctx.empty, t_unrolled, t');
      recur(
        IdTagged.fast_copy(DHExp.rep_id(e), Asc(e', t) |> DHExp.fresh),
      );
    | (_, Parens(t)) =>
      /* An impossible case: types are normalized before they come to
         transitions. e as it is, not a fresh copy: its id is kept, as
         everywhere here, and an e that already has the type comes back
         as itself. */
      transition(~recursive, Asc(e, t) |> DHExp.fresh)
    | (Closure(ce, d), t) =>
      transition(~recursive, Asc(d, t |> Typ.fresh) |> DHExp.fresh)
      |> Option.map(~f=d => Closure(ce, d) |> DHExp.fresh)
    | (Fun(p, body, closure_ty, name), Arrow(t1, t2)) =>
      Some(
        IdTagged.fast_copy(
          DHExp.rep_id(e),
          IdTagged.FreshGrammar.(
            Exp.(fn(Pat.(asc(p, t1)), asc(body, t2), closure_ty, name))
          ),
        ),
      )
    | (TupLabel({term: ExplicitNonlabel, _}, inner), _) =>
      Some(recur(Asc(inner, t) |> DHExp.fresh))
    | (TupLabel(l, inner), TupLabel(_l2, inner_ty)) =>
      // TODO Figure out what to do if the labels don't match
      let inner' = recur(Asc(inner, inner_ty) |> DHExp.fresh);
      phys_equal(inner', inner)
        ? Some(e)
        : Some(
            IdTagged.fast_copy(
              DHExp.rep_id(e),
              TupLabel(l, inner') |> DHExp.fresh,
            ),
          );
    | (Tuple(es), Prod(tys)) when List.length(es) == List.length(tys) =>
      /* (fields paired with their types by label, not by position, when
         the tuple's are in another order: in_type_order) */
      let (es, reordered) =
        switch (in_type_order(es, tys)) {
        | Some(es) => (es, true)
        | None => (es, false)
        };
      let es' =
        List.map2_exn(es, tys, ~f=(e, ty) =>
          recur(Asc(e, ty) |> DHExp.fresh)
        );
      !reordered && unchanged(es, es')
        ? Some(e)
        : Some(
            IdTagged.fast_copy(DHExp.rep_id(e), Tuple(es') |> DHExp.fresh),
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
      let new_ty: Typ.t =
        switch (TPat.tyvar_of_utpat(tp)) {
        | Some(tyvar) => Var(tyvar) |> Typ.temp
        | None => Unknown(Internal) |> Typ.temp
        };
      Some(
        IdTagged.fast_copy(
          DHExp.rep_id(e),
          TypFun(
            tp,
            recur(Asc(body, Typ.subst(new_ty, tp', t')) |> DHExp.fresh),
            name,
          )
          |> DHExp.fresh,
        ),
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
          Forward,
          {term: Constructor(c, Some(Some({term: Arrow(_, sumt), _}))), _} as con,
          payload,
        ),
        Sum(m) as sumt',
      )
        when unrolled_consistent(sumt, sumt' |> Typ.temp) =>
      let entry = ConstructorMap.get_entry(c, m);
      switch (entry) {
      | Some(Some(t')) =>
        let payload' = recur(Asc(payload, t') |> DHExp.fresh);
        phys_equal(payload', payload)
          ? Some(e)
          : Some(
              IdTagged.fast_copy(
                DHExp.rep_id(e),
                Ap(Forward, con, payload') |> DHExp.fresh,
              ),
            );
      | Some(None)
      | None => None
      };
    | (Constructor(_, Some(Some(t))), t')
        when unrolled_consistent(t, t' |> Typ.temp) =>
      Some(e)
    /* a cell or an action the builtins made (an internal constructor,
       %Cell, %Get, %Bind, ...) under Cell(T) or Act(T): the parameter is erased here, so it passes a cast
       between consistent ones as it is, but only under its own kind of
       Named type (internal_fits): a cell under Act(T) is stuck, a cast error */
    | (Ap(Forward, {term: Constructor(c, _), _}, _), Named(name, _))
    | (Constructor(c, _), Named(name, _))
        when String.is_prefix(c, ~prefix="%") =>
      internal_fits(c, name) ? Some(e) : None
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
    | (Label(_), _)
    | (ExplicitNonlabel, _)
    | (Var(_), _)
    | (Ap(_), _)
    | (DeferredAp(_), _)
    | (Deferral(_), _)
    | (LivelitName(_), _)
    | (TupleExtension(_, _), _)
    | (ListConcat(_), _) => None
    // These are handled above and must have the wrong type
    | (Atom(_), _)
    | (DrvQuote(_), _)
    | (ListLit(_), _)
    | (TupLabel(_), _)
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

let rec transition_multiple = (d: DHExp.t): DHExp.t => {
  switch (transition(~recursive=true, d)) {
  | Some(d'') => transition_multiple(d'')
  | None => d
  };
};
