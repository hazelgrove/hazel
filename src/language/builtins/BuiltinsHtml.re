open BuiltinsUtil;
open Util.OptUtil.Syntax;
module E = Fresh.Exp;

/* Like option_map, these take a value and a function. Rebuild all the
   constructors at the result type. Even Text in an Html(Int) still has
   that type on it, and keeping it would fail a cast to Html(String). */
let unknown = Fresh.Typ.unknown(Internal);
let applied = name => Fresh.Typ.typ_param_ap(Fresh.Typ.var(name), unknown);
let instance = name => {
  let ctx = Ctx.of_entries(BuiltinsADT.constructor_entries);
  let ty = Typ.normalize(ctx, applied(name));
  let variants = Typ.get_sum_constructors(Ctx.empty, ty) |> Option.value_exn;
  let constructor = name => {
    let+ arg = ConstructorMap.get_entry(name, variants);
    let annotation =
      switch (arg) {
      | Some(arg) => Fresh.Typ.arrow(arg, ty)
      | None => ty
      };
    E.constructor(name, Some(Some(annotation)));
  };
  (ty, constructor);
};

let attr = lazy(instance("Attr"));
let html = lazy(instance("Html"));
let call = (f, x) => E.ap(Forward, f, x);

/* Compose under the function so the handler runs only at dispatch.
   Evaluate a custom handler once, preserving both of its decisions. */
let compose = (~custom=false, f, handler) => {
  let free = DHExp.free_vars(f);
  let event = Var.free_name("event", free @ DHExp.free_vars(handler));
  let reply = call(handler, E.var(event));
  let body =
    if (custom) {
      let result = Var.free_name("result", free);
      let field = name => E.dot(E.var(result), Fresh.Label.label(name));
      E.let_(
        Fresh.Pat.var(result),
        reply,
        E.tuple_entries([
          E.labeled("message", call(f, field("message"))),
          E.labeled("preventDefault", field("preventDefault")),
          E.labeled("stopPropagation", field("stopPropagation")),
        ]),
      );
    } else {
      call(f, reply);
    };
  E.fn(Fresh.Pat.var(event), body, None, None);
};

let map_attr = (f, d) => {
  let* (name, arg) = Unboxing.read_data(Variant, d);
  let* arg = arg;
  let* ctor = snd(Lazy.force(attr), name);
  let+ arg =
    switch (name) {
    | "On"
    | "OnCustom" =>
      binary(
        (event, handler) =>
          Some(
            E.tuple([
              event,
              compose(~custom=String.equal(name, "OnCustom"), f, handler),
            ]),
          ),
        arg,
      )
    | name =>
      switch (
        List.find(BuiltinsADT.Event.named, ~f=((k, _, _)) =>
          String.equal(k, name)
        )
      ) {
      | Some((_, _, None)) => Some(call(f, arg))
      | Some((_, _, Some(_))) => Some(compose(f, arg))
      | None => Some(arg)
      }
    };
  call(ctor, arg);
};

let map_list = (ty, map, d) => {
  let+ (items, _) = Unboxing.read_data(ListLit, d);
  E.list_lit(~ty, List.map(items, ~f=map));
};

/* A part that cannot be read yet, such as a hole, keeps its own call, so
   that it does not hide the parts around it. */
let within = (name, map, f, d) =>
  switch (map(f, d)) {
  | Some(mapped) => mapped
  | None => call(E.builtin_fun(name), E.tuple([d, f]))
  };

let rec map_html = (f, d) => {
  let* (name, arg) = Unboxing.read_data(Variant, d);
  let* kind =
    List.Assoc.find(BuiltinsADT.HTML.elements, ~equal=String.equal, name);
  let (ty, constructor) = Lazy.force(html);
  let* ctor = constructor(name);
  let attrs =
    map_list(fst(Lazy.force(attr)), within("attr_map", map_attr, f));
  let child = within("html_map", map_html, f);
  let children = map_list(ty, child);
  let node = (children, prefix, a, k) => {
    let+ a = attrs(a)
    and+ k = children(k);
    E.tuple(prefix @ [a, k]);
  };
  let with_arg = map => {
    let* arg = arg;
    let+ arg = map(arg);
    call(ctor, arg);
  };
  switch (kind) {
  | Break => Option.is_none(arg) ? Some(ctor) : None
  | Text => Option.map(arg, ~f=call(ctor))
  | Leaf(_) => with_arg(attrs)
  | Parent(_)
  | Select => with_arg(binary(node(children, [])))
  | Custom => with_arg(ternary((tag, a, k) => node(children, [tag], a, k)))
  | Keyed =>
    let keyed = pair =>
      switch (binary((key, d) => Some(E.tuple([key, child(d)])), pair)) {
      | Some(mapped) => mapped
      | None =>
        let part = name => call(E.builtin_fun(name), pair);
        E.tuple([part("fst"), child(part("snd"))]);
      };
    let children = map_list(Fresh.Typ.prod([Fresh.Typ.string(), ty]), keyed);
    with_arg(ternary((tag, a, k) => node(children, [tag], a, k)));
  | Option
  | TextArea =>
    with_arg(
      binary((a, s) => {
        let+ a = attrs(a);
        E.tuple([a, s]);
      }),
    )
  };
};

let builtin = (name, ty, map): BuiltinsUtil.fn => {
  name,
  arg: Fresh.Typ.prod([ty, Fresh.Typ.arrow(unknown, unknown)]).term,
  ret: ty.term,
  imp: binary((d, f) => map(f, d)),
  custom_statics: None,
};
let builtins = [
  builtin("attr_map", applied("Attr"), map_attr),
  builtin("html_map", applied("Html"), map_html),
];
