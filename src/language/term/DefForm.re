/* Definition forms: the let-like expressions `<kw> <header> in <body>`,
 * whose header scopes over a continuation body. Syntactically these are the
 * Exp-sorted `mk_pre_c(L, P.let_, ...)` rows of Form.rows_of: let, theorem,
 * type, use, module, and the stepper filters (hide/eval/pause/debug).
 *
 * Code that asks "is this a definition, and which part is its body?" (cursor
 * walks, selection, probing, the agent's binding map, cell composition) goes through [parts] rather than listing a subset of these forms
 * by hand. [parts] matches every Exp.term constructor, so a new term form has
 * to decide whether it is a definition form. */

/* The binder of a definition form that names something. */
type binder =
  | Pat(Pat.t) /* let */
  | Hyp(Hyp.t) /* theorem */
  | TPat(TPat.t) /* type */
  | MPat(MPat.t); /* module */

type binding = {
  binder,
  /* What the binder names: a let's def, a theorem's proposition, a type's
     definition, a module's definition. */
  def: Any.t,
};

type t = {
  /* None for the forms that bind nothing: use and the stepper filters. */
  binding: option(binding),
  /* The definition that is evaluated to give the binder its value: a let's
     def and a module's definition. None
     when the header holds a type (type, use), a proposition that is
     substituted but never evaluated (theorem), or a stepper-filter
     pattern. */
  value: option(Exp.t),
  /* The continuation the definition scopes over. */
  body: Exp.t,
  /* The same definition form with its body replaced (same ids). */
  with_body: Exp.t => Exp.t,
};

let parts = (e: Exp.t): option(t) => {
  let rebuild = (term: Exp.term): Exp.t => {
    ...e,
    term,
  };
  switch (Exp.term_of(e)) {
  | Let(pat, def, body) =>
    Some({
      binding:
        Some({
          binder: Pat(pat),
          def: (Exp(def): Any.t),
        }),
      value: Some(def),
      body,
      with_body: body => rebuild(Let(pat, def, body)),
    })
  | ModuleExp(mp, def, body) =>
    Some({
      binding:
        Some({
          binder: MPat(mp),
          def: (Exp(def): Any.t),
        }),
      value: Some(def),
      body,
      with_body: body => rebuild(ModuleExp(mp, def, body)),
    })
  | Theorem(h, prop, body) =>
    Some({
      binding:
        Some({
          binder: Hyp(h),
          def: (Exp(prop): Any.t),
        }),
      value: None,
      body,
      with_body: body => rebuild(Theorem(h, prop, body)),
    })
  | TyAlias(tpat, typ, body) =>
    Some({
      binding:
        Some({
          binder: TPat(tpat),
          def: (Typ(typ): Any.t),
        }),
      value: None,
      body,
      with_body: body => rebuild(TyAlias(tpat, typ, body)),
    })
  | Use(typ, body) =>
    Some({
      binding: None,
      value: None,
      body,
      with_body: body => rebuild(Use(typ, body)),
    })
  | Filter(kind, body) =>
    Some({
      binding: None,
      value: None,
      body,
      with_body: body => rebuild(Filter(kind, body)),
    })
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | DynamicErrorHole(_)
  | Deferral(_)
  | Undefined
  | Atom(_)
  | DrvQuote(_)
  | ListLit(_)
  | Constructor(_)
  | Fun(_)
  | TypFun(_)
  | Tuple(_)
  | LabelLit(_)
  | Dot(_)
  | LivelitName(_)
  | Var(_)
  | Forall(_)
  | FixF(_)
  | Ap(_)
  | TypAp(_)
  | DeferredAp(_)
  | If(_)
  | Seq(_)
  | Test(_)
  | HintedTest(_)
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
  | Module(_) => None
  };
};

let is_def_form = (e: Exp.t): bool => Option.is_some(parts(e));

/* The body of a definition form (None for any other term). */
let body = (e: Exp.t): option(Exp.t) =>
  Option.map(~f=({ body, _ }) => body, parts(e));

/* The rep id of a binder. */
let binder_id: binder => Id.t =
  fun
  | Hyp(h) => Hyp.rep_id(h)
  | Pat(p) => Pat.rep_id(p)
  | TPat(tp) => TPat.rep_id(tp)
  | MPat(mp) => IdTagged.rep_id(mp);

let binding = e => Option.bind(parts(e), ~f=d => d.binding);

/* Module parameters use the same function sugar as value parameters. */
let value_pattern: binder => option(Pat.t) =
  fun
  | Pat(p) => Some(p)
  | MPat(mp) => Some(MPat.to_pat(mp))
  | Hyp(_)
  | TPat(_) => None;

/* Agent actions address the three parts by the same syntax ids. */
let binding_ids = e =>
  switch (parts(e)) {
  | Some({ binding: Some({ binder, def }), body, _ }) =>
    Some((binder_id(binder), Any.rep_id(def), Exp.rep_id(body)))
  | _ => None
  };
