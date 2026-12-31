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

/* A projection evaluates even the fields it discards. */
let rec guarded = (mentions, e: TermBase.Exp.t) =>
  switch (e.term) {
  | Parens(inner)
  | Projector(_, inner)
  | Asc(inner, _)
  | Dot(inner, _) => guarded(mentions, inner)
  | Tuple(es) => List.for_all(es, ~f=e => guarded(mentions, TupleEntry.value(e)))
  /* Only a function delays its body. */
  | _ => is_fun(e) || !mentions(e)
  };

/* Type-only traversals can see the shape before name resolution. */
let possible = (~mentions=?, arity, def) =>
  switch (arity, definition_head(def).term) {
  | (Some(n), Tuple(es)) => n == List.length(es) && has_function(def)
  | (Some(1), _) => is_fun(def)
  /* Other patterns cannot unpack this group. */
  | _ => false
  }
  && Option.for_all(mentions, ~f=mentions => guarded(mentions, def));
