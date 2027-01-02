let default_read = ty => (Ctx.empty, ty);

/* The source walks keep declarations by site. Give head reduction the
   aliases reachable from this annotation, including applied families. */
let source = (lookup, ty) => {
  let rec add = (ctx, x) =>
    if (Option.is_some(Ctx.lookup_tvar(ctx, x))) {
      ctx;
    } else {
      switch (lookup(x)) {
      | None => ctx
      | Some(body) =>
        let ctx = Ctx.extend_alias(ctx, x, IdTagged.rep_id(body), body);
        List.fold(TypWalk.free_vars(body), ~init=ctx, ~f=add);
      };
    };
  let ctx = List.fold(TypWalk.free_vars(ty), ~init=Ctx.empty, ~f=add);
  (ctx, ty);
};

let annotation = (read, ty) =>
  lazy({
    let (ctx, ty) = read(ty);
    let s = Definition.scope(ctx);
    (s, Definition.of_typ(s, ty));
  });

let product = expected => {
  let (s, value) = Lazy.force(expected);
  switch (Definition.head_of(s, value)) {
  | Prod(tuple) => Some((s, Lazy.force(tuple.entries)))
  /* Only products supply labels for the next tuple. */
  | _ => None
  };
};

let claim = ({ value, closed }: Part.entry(_)) =>
  closed ? TupleEntry.value_claim(value) : TupleEntry.term_claim(value);

/* An ascription puts a definition in type order. A pattern instead
   asks for the matching type at each of its written positions.
   Keep every enclosing annotation so a `?` or unlabeled tuple layer
   never drops labels supplied by another layer. */
let fields = (~definition, expected, entries) => {
  let step = (entries, expected) =>
    switch (product(expected)) {
    | Some((s, ts)) when List.length(ts) == List.length(entries) =>
      let (entries, ts) =
        definition
          ? (
            TupleEntry.arrange(
              ~place=claim,
              ~entry=TupleEntry.term_claim,
              ts,
              entries,
            ),
            ts,
          )
          : (
            entries,
            TupleEntry.arrange(
              ~place=TupleEntry.term_claim,
              ~entry=claim,
              entries,
              ts,
            ),
          );
      List.map2_exn(
        entries,
        ts,
        ~f=(e, t: Part.entry(_)) => {
          let e =
            Option.value_map(
              TupleEntry.known_label_name(t.value), ~default=e, ~f=l =>
              TupleEntry.with_inferred_label(l, e)
            );
          TupleEntry.map(
            ((x, rest)) =>
              (x, [lazy((s, TupleEntry.value(t.value))), ...rest]),
            e,
          );
        },
      );
    | Some(_)
    | None => entries
    };
  List.fold(
    expected,
    ~init=List.map(entries, ~f=TupleEntry.map(x => (x, []))),
    ~f=step,
  )
  |> List.map(~f=TupleEntry.map(((x, rest)) => (x, List.rev(rest))));
};

/* Which definition a let sees. A projection takes its shape from the
   selected entry, even though evaluation visits every entry. */
let rec definition =
        (~read=default_read, e: TermBase.Exp.t)
        : (
            TermBase.Exp.t,
            list(Lazy.t((Definition.scope, Definition.value))),
          ) =>
  switch (e.term) {
  | Parens(inner)
  | Projector(_, inner) => definition(~read, inner)
  | Asc(inner, ty) =>
    let (head, tys) = definition(~read, inner);
    (head, tys @ [annotation(read, ty)]);
  | Dot(tuple, l) =>
    let (head, tys) = definition(~read, tuple);
    let singleton = name => {
      let matches =
        List.filter_map(tys, ~f=ty =>
          switch (product(ty)) {
          | Some((s, [t]))
              when
                Option.equal(
                  String.equal,
                  TupleEntry.known_label_name(t.value),
                  Some(name),
                ) =>
            Some(lazy((s, TupleEntry.value(t.value))))
          | Some(_)
          | None => None
          }
        );
      List.is_empty(matches) ? None : Some((head, matches));
    };
    let found =
      Option.bind(Label.name(l), ~f=name =>
        switch (head.term) {
        | Tuple(entries) when List.is_empty(tys) =>
          TupleEntry.find(name, entries) |> Option.map(~f=definition(~read))
        | Tuple(entries) =>
          switch (
            TupleEntry.find(name, fields(~definition=true, tys, entries))
          ) {
          | Some((selected, field_tys)) =>
            let (selected_head, inner_tys) = definition(~read, selected);
            Some((selected_head, inner_tys @ field_tys));
          | None => singleton(name)
          }
        /* Only a literal tuple or a singleton-lifting annotation
           identifies a selected definition. */
        | _ => singleton(name)
        }
      );
    Option.value(found, ~default=(e, []));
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
  | ModuleExp(_) => (e, [])
  };

let definition_head = (~read=default_read, e) => fst(definition(~read, e));

let is_fun = (~read=default_read, e: TermBase.Exp.t) => {
  switch (definition_head(~read, e).term) {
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

let rec has_function = (~read=default_read, e) =>
  switch (definition_head(~read, e).term) {
  | Tuple(es) =>
    List.exists(es, ~f=e => has_function(~read, TupleEntry.value(e)))
  /* Only tuples collect definitions. is_fun classifies every other head. */
  | _ => is_fun(~read, e)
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

let rec possible = (~read=default_read, arity, def) =>
  switch (arity, definition_head(~read, def).term) {
  /* A singleton label may be supplied by either side. The exact
     correspondence of the binders is checked by functions below. */
  | (Some(1), Tuple(_)) => has_function(~read, def)
  | (Some(_), Tuple([e])) => possible(~read, arity, TupleEntry.value(e))
  | (Some(n), Tuple(es)) => n == List.length(es) && has_function(~read, def)
  | (Some(1), _) => is_fun(~read, def)
  /* Only a literal tuple shows which of several names is a function.
     A pattern with no candidate arity cannot bind a recursive group. */
  | _ => false
  };

let rec functions = (~read, ~expected=[], ~given=[], p, def) => {
  let recur = functions(~read);
  let (head, tys) = definition(~read, def);
  let given = tys @ given;
  let patterns = fields(~definition=false, expected);
  let definitions = fields(~definition=true, given);
  switch (Pat.strip_wrappers(p).term, head.term) {
  | (Asc(p, ty), _) =>
    recur(~expected=[annotation(read, ty), ...expected], ~given, p, head)
  | (Tuple(ps), Tuple(es)) when List.length(ps) == List.length(es) =>
    let ps = patterns(ps);
    let es =
      TupleEntry.arrange(
        ~place=TupleEntry.term_claim,
        ~entry=TupleEntry.term_claim,
        ps,
        definitions(es),
      );
    List.concat(
      List.map2_exn(
        ps,
        es,
        ~f=(p, e) => {
          let (p, expected) = TupleEntry.value(p);
          let (e, given) = TupleEntry.value(e);
          recur(~expected, ~given, p, e);
        },
      ),
    );
  | (Tuple([p]), _) =>
    let (p, expected) = TupleEntry.value(List.hd_exn(patterns([p])));
    recur(~expected, ~given, p, head);
  | (_, Tuple([e])) =>
    let (e, given) = TupleEntry.value(List.hd_exn(definitions([e])));
    recur(~expected, ~given, p, e);
  | (Var(x), _) when is_fun(~read, head) => [(x, head)]
  /* Wildcards and unmatched or non-function entries bind no recursive name. */
  | _ => []
  };
};

type group = {
  functions: list((string, TermBase.Exp.t)),
  plain: list(TermBase.Exp.t),
  delayed: list(TermBase.Exp.t),
};

let group = (~read=default_read, p, def) => {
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
    functions: functions(~read, p, def),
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
