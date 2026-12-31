/* Deferred type arguments. In a type application, an argument slot
   written `_` is *deferred*: as `f(1, _)` is a function of the deferred
   argument, `Result(String, _)` is a type function of the deferred
   slots, `abs d -> Result(String, d)`. Statics keeps the application as
   written (for the cursor inspector, printing and ExplainThis); type
   reduction, equality and meet read it through [expand].

   This module sits below `Typ` (which `Equality` must not depend on), so
   it works on the bare `TermBase.Typ` terms. */

module Typ = TermBase.Typ;
module TPat = TermBase.TPat;

/* Whether [slot], one argument of a type application, is deferred. As
   with `Exp.is_deferral`, only a bare `_` is: `(_)` is a parenthesized
   `_`, which statics marks as it does any `_` outside an argument slot. */
let rec is_deferral = (slot: Typ.t): bool =>
  switch (Grammar.written(slot).term) {
  | Deferral => true
  | Projector(_, inner) => is_deferral(inner)
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Var(_)
  | List(_)
  | Arrow(_)
  | TypAbs(_)
  | TypParamAp(_)
  | TypTuple(_)
  | Sum(_)
  | Prod(_)
  | Label(_)
  | Parens(_)
  | Rec(_)
  | Poly(_)
  | TypeMember(_)
  | Path(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_) => false
  };

/* The argument slots of a multi-argument group `T(a, b)`, None for a
   single argument `T(a)`. */
let group = (arg: Typ.t): option(list(Typ.t)) =>
  switch (Grammar.written(arg).term) {
  | TypTuple(ts) => Some(ts)
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Deferral
  | Var(_)
  | List(_)
  | Arrow(_)
  | TypAbs(_)
  | TypParamAp(_)
  | Sum(_)
  | Prod(_)
  | Label(_)
  | Parens(_)
  | Projector(_)
  | Rec(_)
  | Poly(_)
  | TypeMember(_)
  | Path(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_) => None
  };

/* The argument slots of [arg], the argument of a type application: the
   elements of a multi-argument group, else [arg] itself. */
let slots = (arg: Typ.t): list(Typ.t) =>
  Option.value(group(arg), ~default=[arg]);

/* [arg] with [f] applied to each of its [slots]. */
let map_slots = (~f: Typ.t => Typ.t, arg: Typ.t): Typ.t =>
  switch (group(arg)) {
  | Some(ts) =>
    Grammar.typ({
      ...Grammar.written(arg),
      term: TypTuple(List.map(ts, ~f)),
    })
  | None => f(arg)
  };

let has_deferral = (arg: Typ.t): bool =>
  List.exists(slots(arg), ~f=is_deferral);

/* Every type variable named anywhere in [tys], bound or free, or free in the
   arguments of the names they were written by: a superset of what a binder
   could capture, so a name outside it captures nothing. */
let mentioned = (tys: list(Typ.t)): list(TyVar.t) => {
  let names = ref([]);
  let named = TypWalk.visits();
  let rec add = (ty: Typ.t) => {
    /* A name's arguments have names in them too. */
    List.iter(IdTagged.called(ty), ~f=({ args, _ }) =>
      List.iter(args, ~f=arg => TypWalk.visit(named, arg, () => go(arg)))
    );
    switch (Grammar.written(ty).term) {
    | Var(x) => names := [x, ...names^]
    /* Only a variable is a name. */
    | _ => ()
    };
  }
  and go = ty => TypWalk.each(add, ty);
  List.iter(tys, ~f=go);
  names^;
};

/* The written name the binders of an expansion are renamings of. */
let binder_base = TyVar.of_written("d");

let temp_typ = (term: Typ.term): Typ.t =>
  Grammar.typ({
    term,
    annotation: IdTagged.IdTag.temp(),
  });

let temp_tpat = (term: TPat.term): TPat.t => {
  term,
  annotation: IdTagged.IdTag.temp(),
};

/* `fn(arg)` with its deferred slots abstracted: `T(String, _)` is
   `abs d -> T(String, d)` and `T(_, Int, _)` is
   `abs (d1, d2) -> T(d1, Int, d2)`, binding one binder per deferred slot
   in slot order, so the result takes its arguments as the slots are
   written. The binders are renamings no written name refers to and that
   [fn] and the supplied arguments do not mention, so nothing they name
   is captured (`abs a -> F(a, _)` applied to `Int` is
   `abs d -> F(Int, d)`). The application keeps [annotation]'s ids. None
   when no slot is deferred. */
let expand =
    (~annotation: IdTagged.IdTag.t, fn: Typ.t, arg: Typ.t): option(Typ.t) => {
  let arg_slots = slots(arg);
  if (!List.exists(arg_slots, ~f=is_deferral)) {
    None;
  } else {
    let taken = mentioned([fn, ...arg_slots]);
    let (rev_slots, rev_binders, _) =
      List.fold(
        arg_slots,
        ~init=([], [], taken),
        ~f=((rev_slots, rev_binders, taken), slot) =>
        if (is_deferral(slot)) {
          let x =
            TyVar.fresh(
              ~taken=List.mem(taken, ~equal=TyVar.equal),
              binder_base,
            );
          (
            [
              Grammar.typ({
                ...Grammar.written(slot),
                term: (Var(x): Typ.term),
              }),
              ...rev_slots,
            ],
            [temp_tpat(Var(x)), ...rev_binders],
            [x, ...taken],
          );
        } else {
          ([slot, ...rev_slots], rev_binders, taken);
        }
      );
    let plugged =
      switch (group(arg), List.rev(rev_slots)) {
      | (Some(_), plugged_slots) =>
        Grammar.typ({
          ...Grammar.written(arg),
          term: (TypTuple(plugged_slots): Typ.term),
        })
      | (None, [single]) => single
      | (None, ([] | [_, _, ..._]) as plugged_slots) =>
        temp_typ(TypTuple(plugged_slots))
      };
    let binder =
      switch (List.rev(rev_binders)) {
      | [single] => single
      | ([] | [_, _, ..._]) as binders => temp_tpat(Tuple(binders))
      };
    let expansion: Typ.t =
      Grammar.typ({
        term: TypAbs(binder, temp_typ(TypParamAp(fn, plugged))),
        annotation,
      });
    Some(expansion);
  };
};

/* [ty] as the type function it is when it is an application with
   deferred slots (see [expand]); None for any other type. */
let expand_ap = (ty: Typ.t): option(Typ.t) =>
  switch (Grammar.written(ty).term) {
  | TypParamAp(fn, arg) =>
    expand(~annotation=Grammar.written(ty).annotation, fn, arg)
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Deferral
  | Var(_)
  | List(_)
  | Arrow(_)
  | TypAbs(_)
  | TypTuple(_)
  | Sum(_)
  | Prod(_)
  | Label(_)
  | Parens(_)
  | Projector(_)
  | Rec(_)
  | Poly(_)
  | TypeMember(_)
  | Path(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_) => None
  };
