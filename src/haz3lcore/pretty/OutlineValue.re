open Language;
open ValueOutline;

let rec make =
        (
          ~text,
          ~print: (~inline: bool, Any.t) => Segment.t,
          ~show_implicit_quantifiers,
          e,
        ) => {
  let e = Exp.strip_value_wrappers(e);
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
  let entries = (~noun=?, ~opener, ~closer, ~separator, ~child, xs) =>
    group(~noun?, ~inline, ~opener, ~closer, ~separator, ~child, xs);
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
    | _ =>
      let item: Any.t = Mod(m);
      (
        "",
        leaf(
          ~inline=_ => Some(render(item)),
          width =>
            print(~inline=false, item) |> PrettySegment.prettify(~width),
        ),
      );
    };
  switch (e.term) {
  | Module([_, ..._] as items) =>
    entries(
      ~opener="{",
      ~closer="}",
      ~separator=";",
      ~noun="member",
      ~child=module_item,
      items,
    )
  | ListLit(([_, ..._] as xs, _)) =>
    entries(~opener="[", ~closer="]", ~separator=",", ~child=one, xs)
  | Tuple([_, ..._] as xs) => args("", xs)
  | Ap(Forward, callee, arg) =>
    switch (Exp.strip_value_wrappers(callee).term) {
    | Constructor(name, _)
    | BuiltinFun(name) =>
      switch (Exp.strip_value_wrappers(arg).term) {
      | Tuple([_, ..._] as xs) => args(name, xs)
      | _ => args(name, [Unlabeled(arg)])
      }
    | _ => plain()
    }
  | DeferredAp(callee, xs) =>
    switch (Exp.strip_value_wrappers(callee).term) {
    | Constructor(name, _)
    | BuiltinFun(name) => args(name, xs)
    | _ => plain()
    }
  | _ => plain()
  };
};
