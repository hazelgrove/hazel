open Util;
open Language;

/* The result view's term for an evaluation result, which keeps its closures
   (see ClosedResult).

   Every function in the result, and every name an unfolded function's body
   gives to something other than first-order data, shows folded, as a fold
   projector labelled `<name>`. Its syntax is a stub, not the function: a
   folded function costs one node however big it is. Clicking it asks the
   result view to unfold it (FoldProj's `unfold` path, sent up as
   Action.Project(UnfoldClosure)), which renders it again with that path in
   `unfolded`: the function's body, read from its closure, with the names in
   it folded in turn. So the cost of showing a result is what the user has
   opened, and nothing is substituted into it.

   A path names an occurrence by the labels and positions of the folds
   leading to it ("0:go", "1:f10", ...), not by ids, so what is unfolded
   stays unfolded when the program is evaluated again and the result has
   the same shape. */

[@deriving (show({with_path: false}), sexp, yojson, eq)]
type path = list(string);

let is_unfolded = (unfolded: list(path), p: path) =>
  List.mem(unfolded, p, ~equal=equal_path);

let toggle = (unfolded: list(path), p: path): list(path) =>
  is_unfolded(unfolded, p)
    ? List.filter(unfolded, ~f=q => !equal_path(p, q)) : [p, ...unfolded];

/* Whether a closure's body is a function, rather than a stuck term kept
   with its environment */
let is_lambda = (e: Exp.t): bool =>
  switch (e.term) {
  | Fun(_)
  | TypFun(_)
  | FixF(_) => true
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
  | Tuple(_)
  | TupLabel(_)
  | TupleExtension(_)
  | Label(_)
  | ExplicitNonlabel
  | Dot(_)
  | LivelitName(_)
  | Var(_)
  | Let(_)
  | Theorem(_)
  | ProofObject(_)
  | Forall(_)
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
  | Closure(_)
  | Parens(_)
  | Projector(_)
  | Cons(_)
  | ListConcat(_)
  | UnOp(_)
  | BinOp(_)
  | BuiltinFun(_)
  | Match(_)
  | Asc(_)
  | Module(_)
  | ModuleExp(_) => false
  };

/* A function value: what the view folds where it meets it directly */
let is_function = (v: Exp.t): bool =>
  switch (ClosedResult.head(v)) {
  | Closure(_, body) => is_lambda(body)
  | Fix(_, _, Some(_)) => true
  | Fix(_, _, None)
  | Other => false
  };

let fn_label = (v: Exp.t): string => {
  let name =
    switch (ClosedResult.head(v)) {
    | Closure(_, f) => Exp.get_fn_name(f)
    | Fix(_)
    | Other => Exp.get_fn_name(v)
    };
  switch (name) {
  | Some(n) when String.is_suffix(n, ~suffix="+") => String.drop_suffix(n, 1)
  | Some(n) => n
  | None => "fun"
  };
};

/* What a folded value stands on: one node, typed like it where cheap (a
   function's parameter and ascription), never its body. */
let stub = (v: Exp.t): Exp.t =>
  switch (ClosedResult.head(v)) {
  | Closure(_, {term: Fun(p, _, t, n), _}) =>
    Exp.fresh(Fun(p, Exp.fresh(EmptyHole), t, n))
  /* Only a function has a parameter worth showing; a hole stands for
     anything else */
  | Closure(_)
  | Fix(_)
  | Other => Exp.fresh(EmptyHole)
  };

let folded = (label: string, p: path, v: Exp.t): Exp.t =>
  Exp.fresh(
    Projector(
      {
        kind: Fold,
        model:
          FoldProj.sexp_of_t({
            text: "<" ++ label ++ ">",
            expanded: false,
            always_render: false,
            unfold: Some(p),
          })
          |> Sexplib.Sexp.to_string,
      },
      stub(v),
    ),
  );

type ctx = {
  unfolded: list(path),
  path,
  count: ref(int),
  memo: ClosedResult.ValueMemo.t(bool),
};

/* An environment entry for a mutual call is `let (f, g) = fix ... in g`.
   Select just the requested member, keeping the defining environment
   and the projections for subsequent calls in the group. */
let mutual_member = (v: Exp.t) =>
  switch (v.term) {
  | Let(p, {term: FixF(q, body, Some(env)), _} as fix, {term: Var(x), _})
      when Pat.fast_equal(p, q) && Pat.is_tuple_of_vars(p) =>
    switch (
      PatternMatch.matches(Sample.no_targets, p, Exp.strip_wrappers(body)).
        matches
    ) {
    | Matches(entries) =>
      List.Assoc.find(entries, x, ~equal=String.equal)
      |> Option.map(~f=member =>
           (
             Environment.add_bindings(
               env,
               Transition.fix_projections(p, fix),
             ),
             member,
           )
         )
    | IndetMatch
    | DoesNotMatch => None
    }
  | _ => None
  };

let rec go = (ctx: ctx, scope: ClosedResult.scope, exp: Exp.t): Exp.t =>
  Exp.map_term(
    ~f_exp=
      (cont, e) => {
        let (term, rewrap) = Exp.unwrap(e);
        let bind = (scope, p) =>
          List.fold_left(Pat.bound_vars(p), ~init=scope, ~f=(scope, x) =>
            ClosedResult.Local(x, x, scope)
          );
        switch (term) {
        | Var(x) =>
          switch (ClosedResult.resolve(scope, x)) {
          | Bound(_)
          | Free => e
          | Entry(_, v) when ClosedResult.first_order(~memo=ctx.memo, v) => v
          | Entry(_, v) => fold(ctx, x, v)
          }
        | Closure(env, body) =>
          is_lambda(body)
            ? fold(ctx, fn_label(e), e) : go(ctx, Env(env, Top), body)
        | FixF(_, _, Some(_)) => fold(ctx, fn_label(e), e)
        | Fun(p, body, t, n) =>
          Fun(p, go(ctx, bind(scope, p), body), t, n) |> rewrap
        | FixF(p, body, None) =>
          FixF(p, go(ctx, bind(scope, p), body), None) |> rewrap
        | Let(p, def, body) =>
          Let(p, go(ctx, scope, def), go(ctx, bind(scope, p), body))
          |> rewrap
        | Match(scrut, cases) =>
          Match(
            go(ctx, scope, scrut),
            List.map(cases, ~f=((p, e)) =>
              (p, go(ctx, bind(scope, p), e))
            ),
          )
          |> rewrap
        | Theorem(p, e1, e2) =>
          Theorem(p, go(ctx, scope, e1), go(ctx, bind(scope, p), e2))
          |> rewrap
        | Forall(p, e) => Forall(p, go(ctx, bind(scope, p), e)) |> rewrap
        | Invalid(_)
        | EmptyHole
        | MultiHole(_)
        | DynamicErrorHole(_)
        | Deferral(_)
        | Atom(_)
        | DrvQuote(_)
        | ListLit(_)
        | Constructor(_)
        | TypFun(_)
        | Tuple(_)
        | TupLabel(_)
        | TupleExtension(_)
        | Label(_)
        | ExplicitNonlabel
        | Dot(_)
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
        | Parens(_)
        | Projector(_)
        | Cons(_)
        | ListConcat(_)
        | UnOp(_)
        | BinOp(_)
        | BuiltinFun(_)
        | Asc(_)
        | LivelitName(_)
        | ProofObject(_)
        | Undefined
        | Module(_)
        | ModuleExp(_) => cont(e)
        };
      },
    exp,
  )

/* A value that is not first-order data, where the view meets it: folded,
   or, if the user unfolded this occurrence, its own term from its closure. */
and fold = (ctx: ctx, label: string, v: Exp.t): Exp.t => {
  let k = ctx.count^;
  ctx.count := k + 1;
  let p = ctx.path @ [string_of_int(k) ++ ":" ++ label];
  if (is_unfolded(ctx.unfolded, p)) {
    let inner = {
      ...ctx,
      path: p,
      count: ref(0),
    };
    Exp.fresh(Parens(unfold(inner, v)));
  } else {
    folded(label, p, v);
  };
}

and unfold = (ctx: ctx, v: Exp.t): Exp.t =>
  switch (ClosedResult.head(v)) {
  | Closure(env, f) => go(ctx, Env(env, Top), f)
  /* A recursive function: its own name, in its body, is itself, and folds
     like any other function it names */
  | Fix(p, body, Some(env)) =>
    let env =
      switch (Pat.is_var(p)) {
      | Some(self) => Environment.extend(env, (self, v))
      | None =>
        Environment.add_bindings(env, Transition.fix_projections(p, v))
      };
    go(ctx, Env(env, Top), body);
  | Fix(_, _, None)
  | Other =>
    switch (mutual_member(v)) {
    | Some((env, member)) => go(ctx, Env(env, Top), member)
    | None => go(ctx, Top, v)
    }
  };

let render = (~unfolded: list(path), result: Exp.t): Exp.t =>
  go(
    {
      unfolded,
      path: [],
      count: ref(0),
      memo: ClosedResult.ValueMemo.create(16),
    },
    Top,
    result,
  )
  |> Exp.replace_all_ids;

/* The one text form of a result: closed, each shared binding once
   (ClosedResult.close), function bodies and ascriptions shown. The CLI
   prints it (`hazel run`); tests read results back through it. */
let text_settings: ExpToSegment.Settings.t = {
  secondary: AutoFormat,
  parenthesization: Defensive,
  label_format: QuoteWhenNecessary,
  inline: false,
  fold_case_clauses: false,
  fold_fn_bodies: `NoFold,
  hide_fixpoints: false,
  show_ascriptions: true,
  show_filters: true,
  show_unknown_as_hole: true,
  use_literal_lexemes: false,
  hole_tiles: false,
  project_tables: false,
};

let to_text = (result: Exp.t): string =>
  result
  |> ClosedResult.close
  |> ExpToSegment.exp_to_segment(~settings=text_settings)
  |> Printer.of_segment(~holes="?");
