/* Source name walks keep aliases abstract. Give the ordinary type reducer
   just the definitions reachable from this annotation. Keep each field
   with its arguments so even a parameter itself can supply a product. */
let annotation = (~lookup, ty) => {
  /* Part reads only closed signatures. An unchecked signature cannot
     supply tuple labels, but other fields can still supply them. */
  let prepare =
    TermBase.Typ.map_term(
      ~f_typ=
        TypWalk.once((go, ty) =>
          switch (ty.term) {
          | Sig(Open(_)) => {
              ...ty,
              term: Unknown(Internal),
            }
          /* Only open signatures have to wait for checking. */
          | _ => go(ty)
          }
        ),
    );
  let ty = prepare(ty);
  let seen = Hash_set.create((module TyVar));
  let rec add = (ctx, ty) =>
    List.fold(TypWalk.free_vars(ty), ~init=ctx, ~f=(ctx, x) =>
      if (Hash_set.mem(seen, x)) {
        ctx;
      } else {
        Hash_set.add(seen, x);
        switch (lookup(x)) {
        | None => ctx
        | Some(body) =>
          let body = prepare(body);
          add(Ctx.extend_alias(ctx, x, IdTagged.rep_id(body), body), body);
        };
      }
    );
  let scope = Definition.scope(add(Ctx.empty, ty));
  (scope, Definition.of_typ(scope, ty));
};

let product = ((scope, value)) =>
  switch (Definition.head_of(scope, value)) {
  | Prod(fields) => Some((scope, Lazy.force(fields.entries)))
  /* Only a product head has tuple entries after reduction. */
  | _ => None
  };

let labels = (expected, ps) =>
  switch (Option.bind(expected, ~f=product)) {
  | Some((scope, ts)) when List.length(ts) == List.length(ps) =>
    let claim = ({ value, closed }: Part.entry(_)) =>
      TupleEntry.claim(~unwritten=_ => closed ? Closed : Open, value);
    let ps =
      TupleEntry.arrange(~place=claim, ~entry=TupleEntry.term_claim, ts, ps);
    List.map2_exn(
      ps,
      ts,
      ~f=(p, { value: t, _ }: Part.entry(_)) => {
        let p =
          Option.value_map(TupleEntry.known_label_name(t), ~default=p, ~f=l =>
            TupleEntry.with_inferred_label(l, p)
          );
        (p, Some((scope, TupleEntry.value(t))));
      },
    );
  /* Without a matching product the tuple has only its written labels. */
  | Some(_)
  | None => List.map(ps, ~f=p => (p, None))
  };

/* Which definition a let sees. A projection takes its shape from the
   selected entry, even though evaluation visits every entry. */
let rec head = (~lookup, e: TermBase.Exp.t): TermBase.Exp.t =>
  switch (e.term) {
  | Parens(inner)
  | Projector(_, inner) => head(~lookup, inner)
  | Asc(inner, ty) =>
    ascribed(~lookup, lazy(annotation(~lookup, ty)), head(~lookup, inner))
  | Dot(tuple, l) =>
    switch (head(~lookup, tuple).term) {
    | Tuple(entries) =>
      Option.bind(Label.name(l), ~f=name => TupleEntry.find(name, entries))
      |> Option.value_map(~default=e, ~f=head(~lookup))
    /* Only a literal tuple identifies a selected definition. */
    | _ => e
    }
  | TypFun(_)
  | Fun(_)
  | BuiltinFun(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | DynamicErrorHole(_)
  | Deferral(_)
  | Undefined
  | Atom(_)
  | DrvQuote(_)
  | LabelLit(_)
  | ListLit(_)
  | Tuple(_)
  | TupleExtension(_)
  | Var(_)
  | Let(_)
  | Theorem(_)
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
  | Cons(_)
  | ListConcat(_)
  | Closure(_)
  | UnOp(_)
  | BinOp(_)
  | Match(_)
  | LivelitName(_)
  | Constructor(_)
  | Module(_)
  | ModuleExp(_) => e
  }
/* An ascription presents fields to the pattern in type order. Follow that
   order through nested tuples, preserving the original function nodes used
   to distinguish self-calls from calls to siblings. */
and ascribed = (~lookup, ty, e: TermBase.Exp.t): TermBase.Exp.t =>
  switch (e.term) {
  | Tuple(es) =>
    let entries =
      labels(Some(Lazy.force(ty)), es)
      |> List.map(~f=((entry, expected)) =>
           TupleEntry.map(
             value =>
               Option.value_map(expected, ~default=value, ~f=ty =>
                 ascribed(~lookup, lazy(ty), head(~lookup, value))
               ),
             entry,
           )
         );
    {
      ...e,
      term: Tuple(entries),
    };
  /* Only a tuple has fields to rearrange. */
  | _ => e
  };

let definition_head = head(~lookup=_ => None);

let is_fun = (e: TermBase.Exp.t) => {
  switch (definition_head(e).term) {
  | TypFun(_)
  | Fun(_)
  | BuiltinFun(_) => true
  | Dot(_)
  | Parens(_)
  | Projector(_)
  | Asc(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | DynamicErrorHole(_)
  | Deferral(_)
  | Undefined
  | Atom(_)
  | DrvQuote(_)
  | LabelLit(_)
  | ListLit(_)
  | Tuple(_)
  | TupleExtension(_)
  | Var(_)
  | Let(_)
  | Theorem(_)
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
  | Cons(_)
  | ListConcat(_)
  | Closure(_)
  | UnOp(_)
  | BinOp(_)
  | Match(_)
  | LivelitName(_)
  | Constructor(_)
  | Module(_)
  | ModuleExp(_) => false
  };
};

let rec has_function = e =>
  switch (definition_head(e).term) {
  | Tuple(es) => List.exists(es, ~f=e => has_function(TupleEntry.value(e)))
  /* Only tuples collect definitions. is_fun classifies every other head. */
  | _ => is_fun(e)
  };

/* A projection evaluates even the fields it discards. Check the same
   leaves here that elaboration will bind outside the fixpoint. */
let map_eager = (~delayed=ignore, ~leaf, ~changed, def) => {
  let edits = ref(0);
  let rec go = (e: TermBase.Exp.t): TermBase.Exp.t => {
    let before = edits^;
    let wrap = (term: TermBase.Exp.term) =>
      before == edits^
        ? e
        : changed({
            ...e,
            term,
          });
    switch (e.term) {
    | Parens(inner) => wrap(Parens(go(inner)))
    | Projector(data, inner) => wrap(Projector(data, go(inner)))
    | Asc(inner, ty) => wrap(Asc(go(inner), ty))
    | Dot(inner, label) => wrap(Dot(go(inner), label))
    | Tuple(es) => wrap(Tuple(List.map(es, ~f=TupleEntry.map(go))))
    /* Only functions delay their bodies. */
    | _ when is_fun(e) =>
      delayed(e);
      e;
    | _ =>
      let result = leaf(e);
      if (!phys_equal(e, result)) {
        incr(edits);
      };
      result;
    };
  };
  go(def);
};

let rec possible = (arity, def) =>
  switch (arity, definition_head(def).term) {
  /* A singleton label may be supplied by either side. The exact
     correspondence of the binders is checked by functions below. */
  | (Some(1), Tuple(_)) => has_function(def)
  | (Some(_), Tuple([e])) => possible(arity, TupleEntry.value(e))
  | (Some(n), Tuple(es)) => n == List.length(es) && has_function(def)
  | (Some(1), _) => is_fun(def)
  /* Only a literal tuple shows which of several names is a function.
     A pattern with no candidate arity cannot bind a recursive group. */
  | _ => false
  };

/* Pair fields in the inferred order and carry each field's expected
   type down to the next pattern, where a local annotation takes over. */
let rec functions = (~lookup, ~expected=None, p, def) => {
  let recur = functions(~lookup);
  let def = head(~lookup, def);
  switch (Pat.strip_wrappers(p).term, def.term) {
  | (Asc(p, ty), _) =>
    recur(~expected=Some(annotation(~lookup, ty)), p, def)
  | (Tuple(ps), Tuple(es)) when List.length(ps) == List.length(es) =>
    let ps = labels(expected, ps);
    let es =
      TupleEntry.arrange(
        ~place=TupleEntry.term_claim,
        ~entry=TupleEntry.term_claim,
        List.map(ps, ~f=fst),
        es,
      );
    List.concat(
      List.map2_exn(ps, es, ~f=((p, expected), e) =>
        recur(~expected, TupleEntry.value(p), TupleEntry.value(e))
      ),
    );
  | (Tuple([p]), _) =>
    let (_, expected) = List.hd_exn(labels(expected, [p]));
    recur(~expected, TupleEntry.value(p), def);
  | (_, Tuple([e])) => recur(~expected, p, TupleEntry.value(e))
  | (Var(x), _) when is_fun(def) => [(x, def)]
  /* Wildcards and unmatched or non-function entries bind no recursive name. */
  | _ => []
  };
};

type group = {
  functions: list((string, TermBase.Exp.t)),
  plain: list(TermBase.Exp.t),
  delayed: list(TermBase.Exp.t),
};

let group = (~lookup=_ => None, p, def) => {
  let plain = ref([]);
  let delayed = ref([]);
  ignore(
    map_eager(
      ~changed=Fn.id,
      ~delayed=e => delayed := [e, ...delayed^],
      ~leaf=
        e => {
          plain := [e, ...plain^];
          e;
        },
      def,
    ),
  );
  {
    functions: functions(~lookup, p, def),
    plain: plain^,
    delayed: delayed^,
  };
};

let outside = (group, e) => List.mem(group.plain, e, ~equal=phys_equal);
let binds = (~except=?, group, x) =>
  List.exists(group.functions, ~f=((name, fn)) =>
    String.equal(name, x) && !Option.exists(except, ~f=phys_equal(fn))
  );

/* Preserve annotations and binder ids in both source and elaborated patterns. */
let pattern = (group, p) =>
  Pat.map_term(
    ~f_pat=
      (go, p: Pat.t) =>
        switch (p.term) {
        | Var(x) when !binds(group, x) => {
            ...p,
            term: Wild,
          }
        /* Only a variable introduces a name. */
        | _ => go(p)
        },
    p,
  );
