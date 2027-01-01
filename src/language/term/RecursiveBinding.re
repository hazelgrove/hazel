/* Which definition a let sees. A projection takes its shape from the
   selected entry, even though evaluation visits every entry. */
let rec definition_head = (e: TermBase.Exp.t): TermBase.Exp.t =>
  switch (e.term) {
  | Parens(inner)
  | Projector(_, inner)
  | Asc(inner, _) => definition_head(inner)
  | Dot(tuple, l) =>
    switch (definition_head(tuple).term) {
    | Tuple(entries) =>
      Option.bind(Label.name(l), ~f=name => TupleEntry.find(name, entries))
      |> Option.value_map(~default=e, ~f=definition_head)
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
  };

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

/* Before elaboration a written product can supply missing pattern labels.
   Reuse tuple matching and never replace a written label. */
let product = (~lookup, ty) => {
  let rec go = (seen, ty: TermBase.Typ.t) =>
    switch (ty.term) {
    | Prod(ts) => Some(ts)
    | Parens(t)
    | Projector(_, t) => go(seen, t)
    | Var(x) when !List.mem(seen, x, ~equal=TyVar.equal) =>
      Option.bind(lookup(x), ~f=go([x, ...seen]))
    /* Unresolved names, alias cycles and other heads provide no fields. */
    | _ => None
    };
  go([], ty);
};

let labels = (~product_of, expected, ps) =>
  switch (Option.bind(expected, ~f=product_of)) {
  | Some(ts) when List.length(ts) == List.length(ps) =>
    let ts =
      TupleEntry.arrange(
        ~place=TupleEntry.term_claim,
        ~entry=TupleEntry.type_claim,
        ps,
        ts,
      );
    List.map2_exn(
      ps,
      ts,
      ~f=(p, t) => {
        let p =
          Option.value_map(TupleEntry.known_label_name(t), ~default=p, ~f=l =>
            TupleEntry.with_inferred_label(l, p)
          );
        (p, Some(TupleEntry.value(t)));
      },
    );
  /* Without a matching product the pattern has only its written labels. */
  | Some(_)
  | None => List.map(ps, ~f=p => (p, None))
  };

/* Apply a product ascription's label inference and reordering to tuple
   entries, preserving each field's ascribed type for nested tuples. */
let apply_product = (~product_of, ty, es) =>
  switch (product_of(ty)) {
  | Some(ts) when List.length(ts) == List.length(es) =>
    let es =
      TupleEntry.arrange(
        ~place=TupleEntry.type_claim,
        ~entry=TupleEntry.term_claim,
        ts,
        es,
      );
    List.map2_exn(
      ts,
      es,
      ~f=(t, e) => {
        let e =
          Option.value_map(TupleEntry.known_label_name(t), ~default=e, ~f=l =>
            TupleEntry.with_inferred_label(l, e)
          );
        TupleEntry.map(
          ((exp, _)) => (exp, Some(TupleEntry.value(t))),
          e,
        );
      },
    );
  /* Non-product or mismatched-arity ascriptions leave entries in place. */
  | Some(_)
  | None => es
  };

/* Follow wrappers, ascriptions and tuple projections to the definition's
   tuple entries, applying each definition-side product ascription from
   inside out to match elaboration order. */
let rec definition_entries =
        (~product_of, ~ascribed=None, e: TermBase.Exp.t)
        : option(
            list(TupleEntry.t((TermBase.Exp.t, option(TermBase.Typ.t)))),
          ) => {
  let entries =
    switch (e.term) {
    | Parens(inner)
    | Projector(_, inner) => definition_entries(~product_of, inner)
    | Tuple(es) => Some(List.map(es, ~f=TupleEntry.map(exp => (exp, None))))
    | Asc(inner, ty) =>
      Option.map(
        definition_entries(~product_of, inner),
        ~f=apply_product(~product_of, ty),
      )
    | Dot(tuple, l) =>
      Option.bind(definition_entries(~product_of, tuple), ~f=es =>
        Option.bind(Label.name(l), ~f=name =>
          Option.bind(TupleEntry.find(name, es), ~f=((field, field_ty)) =>
            definition_entries(~product_of, ~ascribed=field_ty, field)
          )
        )
      )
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
    | ModuleExp(_) => None
    };
  switch (ascribed) {
  | Some(ty) => Option.map(entries, ~f=apply_product(~product_of, ty))
  | None => entries
  };
};

/* Pair fields in the inferred order and carry each field's expected
   type down to the next pattern, where a local annotation takes over. */
let rec functions = (~product_of, ~expected=None, ~ascribed=None, p, def) => {
  let recur = functions(~product_of);
  switch (Pat.strip_wrappers(p).term) {
  | Asc(p, ty) => recur(~expected=Some(ty), ~ascribed, p, def)
  | p_term =>
    switch (p_term, definition_entries(~product_of, ~ascribed, def)) {
    | (Tuple(ps), Some(es)) when List.length(ps) == List.length(es) =>
      let ps = labels(~product_of, expected, ps);
      let es =
        TupleEntry.arrange(
          ~place=TupleEntry.term_claim,
          ~entry=TupleEntry.term_claim,
          List.map(ps, ~f=fst),
          es,
        );
      List.concat(
        List.map2_exn(
          ps,
          es,
          ~f=((p, expected), e) => {
            let (e, ascribed) = TupleEntry.value(e);
            recur(~expected, ~ascribed, TupleEntry.value(p), e);
          },
        ),
      );
    | (Tuple([p]), _) =>
      let (_, expected) = List.hd_exn(labels(~product_of, expected, [p]));
      recur(~expected, ~ascribed, TupleEntry.value(p), def);
    | (_, Some([e])) =>
      let (e, ascribed) = TupleEntry.value(e);
      recur(~expected, ~ascribed, p, e);
    | (Var(x), _) when is_fun(def) => [(x, definition_head(def))]
    /* Wildcards and unmatched or non-function entries bind no recursive name. */
    | _ => []
    }
  };
};

type group = {
  functions: list((string, TermBase.Exp.t)),
  plain: list(TermBase.Exp.t),
  delayed: list(TermBase.Exp.t),
};

let group = (~lookup=_ => None, ~product_of=?, p, def) => {
  let product_of = Option.value(product_of, ~default=product(~lookup));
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
    functions: functions(~product_of, p, def),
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
