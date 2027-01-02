open Util.OptUtil.Syntax;
module Fresh = BuiltinsUtil.Fresh;
module E = Fresh.Exp;

let binary = (f, d) => {
  let* (a, b) = Unboxing.read_pair(d);
  f(a, b);
};

let ternary = (f, d) => {
  let* (a, b, c) = Unboxing.read_triple(d);
  f(a, b, c);
};

/* Like option_map, these take a value and a function. Rebuild all the
   constructors at the result type. Even Text in an Html(Int) still has
   that type on it, and keeping it would fail a cast to Html(String). */
let unknown = Fresh.Typ.unknown(Internal);
let applied = name => Fresh.Typ.typ_param_ap(Fresh.Typ.var(name), unknown);
let instance = name => {
  let ctx = Ctx.of_entries(BuiltinsADT.constructor_entries);
  let ty = Typ.normalize(ctx, applied(name));
  let annotation = BuiltinsUtil.constructor_type(ty);
  let constructor = name => {
    let+ ty = annotation(name);
    E.constructor(name, Some(Some(ty)));
  };
  (ty, constructor);
};

let attr = lazy(instance("Attr"));
let html = lazy(instance("Html"));
let call = (f, x) => E.ap(Forward, f, x);

let response = d => {
  let* fields = Unboxing.read_data(TupleEntriesN(3), d);
  let flag = name => {
    let* field = TupleEntry.find(name, fields);
    Unboxing.read_data(Atom(Bool), field);
  };
  let+ msg = TupleEntry.find("message", fields)
  and+ prevent = flag("preventDefault")
  and+ stop = flag("stopPropagation");
  (msg, prevent, stop);
};

/* A function may ignore its argument, even when evaluation got stuck
   in it. Wait for the complete reply before applying the mapper. */
let map_message = (f, msg) =>
  Ascriptions.is_finished(msg) ? call(f, msg) : msg;

let map_reply = (custom, f, reply) =>
  if (!custom) {
    map_message(f, reply);
  } else {
    switch (response(reply)) {
    | Some((msg, prevent, stop)) when Ascriptions.is_finished(reply) =>
      E.tuple_entries([
        E.labeled("message", call(f, msg)),
        E.labeled("preventDefault", E.bool(prevent)),
        E.labeled("stopPropagation", E.bool(stop)),
      ])
    | Some(_)
    | None => reply
    };
  };

/* The reply is computed exactly once when the composed handler receives its
   event. */
let map_reply_fn = (f: BuiltinFun.map_reply_fn): BuiltinsUtil.fn => {
  let custom =
    switch (f) {
    | MapMessage => false
    | MapResponse => true
    };
  {
    arg: Fresh.Typ.prod([Fresh.Typ.arrow(unknown, unknown), unknown]).term,
    ret: unknown.term,
    imp: binary((f, reply) => Some(map_reply(custom, f, reply))),
    custom_statics: None,
  };
};

let compose = (~custom=false, f, handler) => {
  let event =
    Var.free_name("event", DHExp.free_vars(f) @ DHExp.free_vars(handler));
  let reply = call(handler, E.var(event));
  let body =
    call(
      E.builtin_fun(MapReply(custom ? MapResponse : MapMessage)),
      E.tuple([f, reply]),
    );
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
      | Some((_, _, None)) => Some(map_message(f, arg))
      | Some((_, _, Some(_))) => Some(compose(f, arg))
      | None => Some(arg)
      }
    };
  call(ctor, arg);
};

let map_list = (ty, map, d) => {
  let (items, tail) = Unboxing.list_prefix(d);
  let mapped = List.map(items, ~f=map);
  switch (tail) {
  | None => E.list_lit(~ty, mapped)
  | Some(d) => List.fold_right(mapped, ~init=d, ~f=E.cons(~ty))
  };
};

/* A part that cannot be read yet, such as a hole, keeps its own call, so
   that it does not hide the parts around it. */
let within = (fn: BuiltinFun.html_fn, map, f, d) =>
  switch (map(f, d)) {
  | Some(mapped) => mapped
  | None => call(E.builtin_fun(Html(fn)), E.tuple([d, f]))
  };

let rec map_html = (f, d) => {
  let* (name, arg) = Unboxing.read_data(Variant, d);
  let* kind =
    List.Assoc.find(BuiltinsADT.HTML.elements, ~equal=String.equal, name);
  let (ty, constructor) = Lazy.force(html);
  let* ctor = constructor(name);
  let attrs =
    map_list(fst(Lazy.force(attr)), within(AttrMap, map_attr, f));
  let child = within(HtmlMap, map_html, f);
  let children = map_list(ty, child);
  let node = (children, prefix, a, k) => {
    Some(E.tuple(prefix @ [attrs(a), children(k)]));
  };
  let with_arg = map => {
    let* arg = arg;
    let+ arg = map(arg);
    call(ctor, arg);
  };
  switch (kind) {
  | Break => Option.is_none(arg) ? Some(ctor) : None
  | Text => Option.map(arg, ~f=call(ctor))
  | Leaf(_) => with_arg(a => Some(attrs(a)))
  | Parent(_)
  | Select => with_arg(binary(node(children, [])))
  | Custom => with_arg(ternary((tag, a, k) => node(children, [tag], a, k)))
  | Keyed =>
    let keyed = pair =>
      switch (binary((key, d) => Some(E.tuple([key, child(d)])), pair)) {
      | Some(mapped) => mapped
      /* One unreadable row is one gap. Projecting it into a key and
         child would turn a single hole into two. */
      | None => pair
      };
    let children = map_list(Fresh.Typ.prod([Fresh.Typ.string(), ty]), keyed);
    with_arg(ternary((tag, a, k) => node(children, [tag], a, k)));
  | Option
  | TextArea => with_arg(binary((a, s) => {Some(E.tuple([attrs(a), s]))}))
  };
};

let mapper = (ty, map): BuiltinsUtil.fn => {
  arg: Fresh.Typ.prod([ty, Fresh.Typ.arrow(unknown, unknown)]).term,
  ret: ty.term,
  imp: binary((d, f) => map(f, d)),
  custom_statics: None,
};

let html_fn: BuiltinFun.html_fn => BuiltinsUtil.fn =
  fun
  | AttrMap => mapper(applied("Attr"), map_attr)
  | HtmlMap => mapper(applied("Html"), map_html);
