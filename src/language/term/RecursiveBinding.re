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
  /* Only tuple heads split into entries. The exhaustive is_fun check
     decides every other head. */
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

let possible = (arity, def) =>
  switch (arity, definition_head(def).term) {
  | (Some(n), Tuple(es)) => n == List.length(es) && has_function(def)
  | (Some(1), _) => is_fun(def)
  /* Other patterns cannot unpack this group. */
  | _ => false
  };

/* Before elaboration a written product can supply missing pattern labels.
   Reuse tuple matching and never replace a written label. */
let rec product = (ty: TermBase.Typ.t) =>
  switch (ty.term) {
  | Prod(ts) => Some(ts)
  | Parens(t)
  | Projector(_, t) => product(t)
  /* Other written types give no visible entries. */
  | _ => None
  };

let labels = (p, ps) =>
  switch (Pat.strip_wrappers(p).term) {
  | Asc(_, ty) =>
    switch (product(ty)) {
    | Some(ts) when List.length(ts) == List.length(ps) =>
      let ts =
        TupleEntry.arrange(
          ~place=TupleEntry.term_claim,
          ~entry=TupleEntry.type_claim,
          ps,
          ts,
        );
      List.map2_exn(ps, ts, ~f=(p, t) =>
        Option.value_map(TupleEntry.known_label_name(t), ~default=p, ~f=l =>
          TupleEntry.with_inferred_label(l, p)
        )
      );
    | _ => ps
    }
  | _ => ps
  };

/* Match by the same label claims as tuple checking, at every depth. */
let rec functions = (p, def) =>
  switch (Pat.unannotated(p).term, definition_head(def).term) {
  | (Tuple(ps), Tuple(es)) when List.length(ps) == List.length(es) =>
    let ps = labels(p, ps);
    let es =
      TupleEntry.arrange(
        ~place=TupleEntry.term_claim,
        ~entry=TupleEntry.term_claim,
        ps,
        es,
      );
    List.concat(
      List.map2_exn(ps, es, ~f=(p, e) =>
        functions(TupleEntry.value(p), TupleEntry.value(e))
      ),
    );
  /* Either side may be lifted into the other's singleton. */
  | (Tuple([p]), _) => functions(TupleEntry.value(p), def)
  | (_, Tuple([e])) => functions(p, TupleEntry.value(e))
  | (Var(x), _) when is_fun(def) => [(x, definition_head(def))]
  /* Wildcards and unmatched or non-function entries bind no recursive name. */
  | _ => []
  };

/* A singleton around a whole tuple can change its apparent arity.
   In that case use the same alignment as for the recursive names. */
let possible_pattern = (p, def) =>
  switch (Pat.get_num_of_vars(p)) {
  | None => false
  | Some(_) as arity =>
    possible(arity, def)
    || (
      switch (Pat.unannotated(p).term, definition_head(def).term) {
      | (Tuple([_]), Tuple(_)) => !List.is_empty(functions(p, def))
      /* Only a singleton can bridge different tuple sizes. */
      | _ => false
      }
    )
  };

type group = {
  functions: list((string, TermBase.Exp.t)),
  plain: list(TermBase.Exp.t),
  delayed: list(TermBase.Exp.t),
};

let group = (p, def) => {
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
    functions: functions(p, def),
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
