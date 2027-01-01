open Language;
open ValueOutline;

/* Peel transparent wrappers without discarding a closure's environment:
   ExpToSegment substitutes captured bindings from non-empty closures. */
let rec unwrap = (e: Exp.t): Exp.t =>
  switch (e.term) {
  | Parens(inner)
  | Projector(_, inner)
  | Filter(_, inner)
  | Asc(inner, _)
  | Closure(Environment.Empty, inner) => unwrap(inner)
  | Closure(_)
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
  | Cons(_)
  | ListConcat(_)
  | UnOp(_)
  | BinOp(_)
  | BuiltinFun(_)
  | Match(_)
  | TupleExtension(_)
  | Module(_)
  | ModuleExp(_) => e
  };

let named_callee = (e: Exp.t): option(string) =>
  switch (unwrap(e).term) {
  | Constructor(name, _)
  | BuiltinFun(name) => Some(name)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | DynamicErrorHole(_)
  | Deferral(_)
  | Undefined
  | Atom(_)
  | DrvQuote(_)
  | ListLit(_)
  | Fun(_)
  | TypFun(_)
  | Tuple(_)
  | LabelLit(_)
  | Dot(_)
  | LivelitName(_)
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
  | Closure(_)
  | Cons(_)
  | ListConcat(_)
  | UnOp(_)
  | BinOp(_)
  | Match(_)
  | TupleExtension(_)
  | Asc(_)
  | Parens(_)
  | Projector(_)
  | Module(_)
  | ModuleExp(_) => None
  };

let rec make =
        (
          ~text,
          ~print: (~inline: bool, Any.t) => Segment.t,
          ~show_implicit_quantifiers,
          e,
        ) => {
  let e = unwrap(e);
  let value = make(~text, ~print, ~show_implicit_quantifiers);
  let render = e => print(~inline=true, e) |> text;
  let inline = limit =>
    Abbreviate.whole_value(~show_implicit_quantifiers, ~limit, e)
    |> Option.bind(~f=e => {
         let shown =
           print(~inline=false, Exp(e))
           |> PrettySegment.prettify(~width=limit)
           |> text;
         String.mem(shown, '\n') ? None : Some(shown);
       });
  let entries = (~opener, ~closer, ~separator, ~child, xs) =>
    group(~inline, ~opener, ~closer, ~separator, ~child, xs);
  let one = e => ("", value(e));
  let entry = (it: TupleEntry.t(Exp.t)) =>
    switch (it) {
    | Unlabeled(e) => one(e)
    | Labeled(_, l, e) => (render(Label(l)) ++ " = ", value(e))
    };
  let args = (name, es) =>
    entries(
      ~opener=name ++ "(",
      ~closer=")",
      ~separator=",",
      ~child=entry,
      es,
    );
  /* A one-element unlabeled tuple prints as (_ = e) so it stays distinct
     from parenthesized e (ExpToSegment.parenthesize_exp). */
  let tuple_args = (name, es: list(TupleEntry.t(Exp.t))) =>
    switch (es) {
    | [Unlabeled(e)] =>
      entries(
        ~opener=name ++ "(",
        ~closer=")",
        ~separator=",",
        ~child=e => ("_ = ", value(e)),
        [e],
      )
    | []
    | [Labeled(_)]
    | [_, _, ..._] => args(name, es)
    };
  let plain = () =>
    leaf(~inline, width =>
      print(~inline=false, Exp(DHExp.strip_ascriptions(e)))
      |> PrettySegment.prettify(~width)
    );
  let module_item = (m: Mod.t) =>
    switch (m.term) {
    | ModVal(x, v) =>
      let keyword =
        switch (Mod.module_item_as_written(m).term) {
        | ModuleMod(_) => "module "
        | ModVal(_)
        | ModLet(_)
        | ModRenamed(_)
        | ModExp(_)
        | ModType(_)
        | Invalid(_)
        | EmptyHole
        | MultiHole(_) => "let "
        };
      (keyword ++ x ++ " = ", value(v));
    | ModLet(_)
    | ModRenamed(_)
    | ModuleMod(_)
    | ModExp(_)
    | ModType(_)
    | Invalid(_)
    | EmptyHole
    | MultiHole(_) => (
        "",
        leaf(
          ~inline=
            limit =>
              Abbreviate.whole_mod(~limit, m)
              |> Option.bind(~f=m => {
                   let shown =
                     print(~inline=false, Mod(m))
                     |> PrettySegment.prettify(~width=limit)
                     |> text;
                   String.mem(shown, '\n') ? None : Some(shown);
                 }),
          width =>
            print(~inline=false, Mod(DHExp.strip_mod_ascriptions(m)))
            |> PrettySegment.prettify(~width),
        ),
      )
    };
  switch (e.term) {
  | Module([_, ..._] as items) =>
    entries(
      ~opener="{",
      ~closer="}",
      ~separator=";",
      ~child=module_item,
      items,
    )
  | ListLit(([_, ..._] as xs, _)) =>
    entries(~opener="[", ~closer="]", ~separator=",", ~child=one, xs)
  | Tuple([_, ..._] as xs) => tuple_args("", xs)
  | Ap(Forward, callee, arg) =>
    switch (named_callee(callee)) {
    | Some(name) =>
      switch (unwrap(arg).term) {
      | Tuple([_, ..._] as xs) => tuple_args(name, xs)
      /* Any non-tuple expression (including unit `Tuple([])`) is a single
         positional argument to `name(...)`. */
      | Tuple([])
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
      | LabelLit(_)
      | Dot(_)
      | LivelitName(_)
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
      | Closure(_)
      | Cons(_)
      | ListConcat(_)
      | UnOp(_)
      | BinOp(_)
      | BuiltinFun(_)
      | Match(_)
      | TupleExtension(_)
      | Asc(_)
      | Parens(_)
      | Projector(_)
      | Module(_)
      | ModuleExp(_) => args(name, [Unlabeled(arg)])
      }
    | None => plain()
    }
  | DeferredAp(callee, [_, ..._] as xs) =>
    switch (named_callee(callee)) {
    | Some(name) => args(name, xs)
    | None => plain()
    }
  | Module([])
  | ListLit(([], _))
  | Tuple([])
  | Ap(Reverse, _, _)
  | DeferredAp(_, [])
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | DynamicErrorHole(_)
  | Deferral(_)
  | Undefined
  | Atom(_)
  | DrvQuote(_)
  | Constructor(_)
  | Fun(_)
  | TypFun(_)
  | LabelLit(_)
  | Dot(_)
  | LivelitName(_)
  | Var(_)
  | Let(_)
  | Theorem(_)
  | Forall(_)
  | FixF(_)
  | TyAlias(_)
  | Use(_)
  | TypAp(_)
  | If(_)
  | Seq(_)
  | Test(_)
  | HintedTest(_)
  | Filter(_)
  | Closure(_)
  | Cons(_)
  | ListConcat(_)
  | UnOp(_)
  | BinOp(_)
  | BuiltinFun(_)
  | Match(_)
  | TupleExtension(_)
  | Asc(_)
  | Parens(_)
  | Projector(_)
  | ModuleExp(_) => plain()
  };
};
