include TypSyntax;
include TypSubstitution;
include TypBinding;
include TypDisplay;
include TypHead;
include TypNormal;
include TypSignature;
include TypScope;
include TypMeet;
include TypMessage;

module View = {
  type nonrec t =
    | Unknown(TermBase.type_provenance)
    | Atom(Atom.cls)
    | DrvQuoteTy(DrvSort.t)
    | Label(string)
    | List(t)
    | Arrow(t, t)
    | Prod(list(TupleEntry.t(t)))
    | Sum(ConstructorMap.ordered(t))
    | TypAbs(TPat.t, t)
    | Poly(TPat.t, t)
    | Sig(TermBase.signature)
    | TypTuple(list(t))
    | Variable(TyVar.t, list(t))
    | Hidden(t, list(t));
};

/* A concrete head keeps its binders, labels and source locations. */
let concrete = (ty: t): View.t =>
  switch (written_term(ty)) {
  | Unknown(p) => Unknown(p)
  | Atom(cls) => Atom(cls)
  | DrvQuoteTy(sort) => DrvQuoteTy(sort)
  | Label(l) => Label(l)
  | List(t) => List(t)
  | Arrow(a, b) => Arrow(a, b)
  | Prod(ts) => Prod(ts)
  | Sum(cs) => Sum(cs)
  | TypAbs(tp, t) => TypAbs(tp, t)
  | Poly(tp, t) => Poly(tp, t)
  | Sig(s) => Sig(s)
  | Var(_)
  | TypParamAp(_)
  | TypTuple(_)
  | Deferral
  | Parens(_)
  | Projector(_)
  | Rec(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | TypeMember(_)
  | Path(_) => Part.impossible("a concrete head")
  };

/* Only parameters and hidden members can remain applied. Use the evidence
   from Definition, even when the application was written through an alias. */
let rec rigid = (s, args, h: Definition.head): View.t =>
  switch (h) {
  | Variable(Named(x)) => Variable(x, args)
  | Variable(Unknown_var(_)) => Unknown(Internal)
  | Hidden(_) => Hidden(typ_of_head(s, h), args)
  | Applied(fn, values) =>
    let arg = argument_group(List.map(values, ~f=typ_of(s)));
    rigid(s, [arg, ...args], fn);
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Label(_)
  | List(_)
  | Arrow(_)
  | Prod(_)
  | Sum(_)
  | Abs(_)
  | Poly(_)
  | Sig(_) => Part.impossible("a rigid head")
  };

let view = (ctx, ty): View.t =>
  switch (written_term(ty)) {
  | Var(x) when !is_bound(ctx, x) => Variable(x, [])
  /* These forms need no reduction or argument reconstruction. */
  | _ when is_own_head(ty) => concrete(ty)
  | _ =>
    let (s, seen) = look(ctx, ty);
    switch (seen.head) {
    /* Part treats an argument group in isolation as an empty hole. Statics
       also records the group itself. Read it back where reduction stopped,
       so naming or enclosing it in parentheses preserves its arguments. */
    | Unknown(Hole(EmptyHole) as p) =>
      switch (TypDeferral.group(read_head(s, seen))) {
      | Some(args) => TypTuple(args)
      | None => Unknown(p)
      }
    | Unknown(p) => Unknown(p)
    | Variable(_)
    | Hidden(_)
    | Applied(_) => rigid(s, [], seen.head)
    | Atom(_)
    | DrvQuoteTy(_)
    | Label(_)
    | List(_)
    | Arrow(_)
    | Prod(_)
    | Sum(_)
    | Abs(_)
    | Poly(_)
    | Sig(_) => concrete(read_head(s, seen))
    };
  };

let is_unknown = (ctx, ty) =>
  switch (view(ctx, ty)) {
  | Unknown(_) => true
  | Atom(_)
  | DrvQuoteTy(_)
  | Label(_)
  | List(_)
  | Arrow(_)
  | Prod(_)
  | Sum(_)
  | TypAbs(_)
  | Poly(_)
  | Sig(_)
  | TypTuple(_)
  | Variable(_)
  | Hidden(_) => false
  };

let is_arrow = (ctx, ty) =>
  switch (view(ctx, ty)) {
  | Arrow(_) => true
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Label(_)
  | List(_)
  | Prod(_)
  | Sum(_)
  | TypAbs(_)
  | Poly(_)
  | Sig(_)
  | TypTuple(_)
  | Variable(_)
  | Hidden(_) => false
  };

/* Fast-path concrete heads without building a Definition scope; delegate
   named or recursive heads to Definition, which handles cyclic `poly`
   definitions. */
let rec function_form = (ctx, ty) =>
  if (is_own_head(ty)) {
    switch (view(ctx, ty)) {
    | Unknown(_) => Some(`Unknown)
    | Arrow(_) => Some(`Arrow)
    | Poly(tp, body) =>
      let (ctx, _, body) = under_binder(ctx, tp, body);
      function_form(ctx, body);
    | Atom(_)
    | DrvQuoteTy(_)
    | Label(_)
    | List(_)
    | Prod(_)
    | Sum(_)
    | TypAbs(_)
    | Sig(_)
    | TypTuple(_)
    | Variable(_)
    | Hidden(_) => None
    };
  } else {
    let s = Definition.scope(ctx);
    Definition.function_form(s, Definition.of_typ(s, ty));
  };

let is_function = (ctx, ty) => Option.is_some(function_form(ctx, ty));

let tuple_type = (ctx, ty) =>
  switch (view(ctx, ty)) {
  | Prod(entries) => Entries(entries)
  | Unknown(_) => MayBeTuple
  | Atom(_)
  | DrvQuoteTy(_)
  | Label(_)
  | List(_)
  | Arrow(_)
  | Sum(_)
  | TypAbs(_)
  | Poly(_)
  | Sig(_)
  | TypTuple(_)
  | Variable(_)
  | Hidden(_) => NoTuple
  };
