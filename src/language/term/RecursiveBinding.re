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
  /* A single definition. */
  | _ => is_fun(e)
  };

/* A projection evaluates even the fields it discards. Check the same
   leaves here that elaboration will bind outside the fixpoint. */
let map_eager = (~leaf, ~changed, def) => {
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
    | _ when is_fun(e) => e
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

/* Match by the same label claims as tuple checking, at every depth. */
let rec functions = (p, def) =>
  switch (Pat.unannotated(p).term, definition_head(def).term) {
  | (Tuple(ps), Tuple(es)) when List.length(ps) == List.length(es) =>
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
  | (Var(x), _) when is_fun(def) => [(x, definition_head(def))]
  /* Wildcards and unmatched or non-function entries bind no recursive name. */
  | _ => []
  };

type group = {
  functions: list((string, TermBase.Exp.t)),
  plain: list(TermBase.Exp.t),
};

let group = (p, def) => {
  let plain = ref([]);
  ignore(
    map_eager(
      ~changed=Fn.id,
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
  };
};

let outside = (group, e) => List.mem(group.plain, e, ~equal=phys_equal);
let binds = (group, x) =>
  List.exists(group.functions, ~f=((name, _)) => String.equal(name, x));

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
