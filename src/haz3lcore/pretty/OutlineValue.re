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
        | _ => "let "
        };
      (keyword ++ x ++ " = ", value(v));
    | _ => (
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
    switch (unwrap(callee).term) {
    | Constructor(name, _)
    | BuiltinFun(name) =>
      switch (unwrap(arg).term) {
      | Tuple([_, ..._] as xs) => tuple_args(name, xs)
      | _ => args(name, [Unlabeled(arg)])
      }
    | _ => plain()
    }
  | DeferredAp(callee, xs) =>
    switch (unwrap(callee).term) {
    | Constructor(name, _)
    | BuiltinFun(name) => args(name, xs)
    | _ => plain()
    }
  | _ => plain()
  };
};
