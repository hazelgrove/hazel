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
  /* The common leaves already say everything that a view can say. */
  | Unknown(p) => Unknown(p)
  | Atom(a) => Atom(a)
  | Var(x) when !is_bound(ctx, x) => Variable(x, [])
  /* These forms need no reduction or argument reconstruction. */
  | _ when is_own_head(ty) => concrete(ty)
  | _ =>
    let (s, seen) = look(ctx, ty);
    switch (seen.head) {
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

/* Compare opens both signatures at the same hypothetical owner.
   A demand can leave that comparison. Read its free member references
   against their own signatures, as for a member selected on its own. */
let rec evidence_type = (s: Definition.scope, v: Definition.value) => {
  let named = typ_of(s, v);
  switch (v) {
  | Closure({ env, _ }) when needs_owner(named) =>
    let owners =
      List.filter_map(
        env,
        ~f=
          fun
          | Self(p) => Some(p)
          | Args(_) => None,
      );
    let signature = (p: Definition.path) =>
      Option.bind(Lazy.force(p.typ), ~f=owner =>
        head_sig(s.ctx, evidence_type(s, owner))
      );
    map_dependencies_at(
      ~f=
        (~up, ~out, ~call, path, ty) =>
          switch (Option.bind(List.nth(owners, out), ~f=signature)) {
          | None => ty
          | Some(sg) =>
            let lookup = signature_reading(s.ctx, sg).lookup;
            read_dependency(
              s.ctx,
              `Alone,
              lookup,
              ~up,
              ~out=0,
              ~call,
              path,
              ty,
            );
          },
      named,
    );
  | Closure(_)
  | Unknown_type(_)
  | Made(_) => named
  };
};

/* A bare member in a signature can stand for a known leaf or the
   reference itself. Read it in the comparison scope. Keep paths to
   hidden types and the names of compound families. */
let evidence = (ctx, a, b, ~on_limit, ~on_hole) =>
  Compare.evidence(
    ctx,
    a,
    b,
    ~on_limit,
    ~on_hole=(~from_left, id, path, s, other: Definition.head, v) => {
      let ty =
        switch (other) {
        | Atom(_) =>
          /* A visible spelling such as MyInt belongs in the answer.
             A member name can also depend on the frames of a signature.
             Keep it only where it still denotes this leaf. */
          let named = evidence_type(s, v);
          let leaf = typ_of_head(s, other);
          equal_up_to_aliases(ctx, named, leaf) ? named : leaf;
        | Unknown(_) => typ_of_head(s, other)
        /* A compound head can lose its name when read back on its own. */
        | _ => evidence_type(s, v)
        };
      on_hole(~from_left, id, path, ty);
    },
  );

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
  | Variable(_)
  | Hidden(_) => false
  };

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
  | Variable(_)
  | Hidden(_) => NoTuple
  };
