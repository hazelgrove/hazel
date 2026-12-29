open Js_of_ocaml;
open Language;
open IdTagged.FreshGrammar;

/* A DomEvent can be any event, including one made by a page. Missing
   fields (and getters that throw) give the empty string, false, 0 or [].
   Never pass references to the page into a Hazel value. */
let get = (obj, key) => {
  let absent = Js.Unsafe.get(Js.Unsafe.global, "undefined");
  let v = Js.Unsafe.inject(obj);
  if (phys_equal(v, Js.Unsafe.inject(Js.null))
      || phys_equal(v, Js.Unsafe.inject(absent))) {
    absent;
  } else {
    try(Js.Unsafe.get(obj, Js.string(key))) {
    | _ => absent
    };
  };
};
let kind = v => Js.to_string(Js.typeof(Js.Unsafe.inject(v)));
let call = (obj, key, args) =>
  if (String.equal(kind(get(obj, key)), "function")) {
    try(Some(Js.Unsafe.meth_call(obj, key, args))) {
    | _ => None
    };
  } else {
    None;
  };
let finite = n => Float.is_finite(n) ? n : 0.;
let num = (obj, key): float => {
  let n = get(obj, key);
  String.equal(kind(n), "number") ? finite(n) : 0.;
};
let int = (obj, key) => Exp.int(int_of_float(num(obj, key)));
let float = (obj, key) => Exp.float(num(obj, key));
let bool = (obj, key) => {
  let b = get(obj, key);
  String.equal(kind(b), "boolean") && Js.to_bool(b);
};
let str = (obj, key) => {
  let s = get(obj, key);
  String.equal(kind(s), "string") ? Js.to_string(s) : "";
};
let input = target =>
  str(target, bool(target, "isContentEditable") ? "textContent" : "value");

let field = (name, value) => Exp.labeled(name, value);
let mods = evt => [
  field("ctrl", Exp.bool(bool(evt, "ctrlKey"))),
  field("shift", Exp.bool(bool(evt, "shiftKey"))),
  field("alt", Exp.bool(bool(evt, "altKey"))),
  field("meta", Exp.bool(bool(evt, "metaKey"))),
];
let coords = evt => [
  field("x", float(evt, "clientX")),
  field("y", float(evt, "clientY")),
];
let mouse = evt =>
  coords(evt) @ [field("button", int(evt, "button")), ...mods(evt)];

/* currentTarget is the element with the listener. offsetX/Y would
   jump when the pointer crosses a child. */
let position = evt => {
  let target = get(evt, "currentTarget");
  /* Custom events can carry either axis independently. */
  let numeric = key => String.equal(kind(get(evt, key)), "number");
  let rect =
    numeric("clientX") || numeric("clientY")
      ? call(target, "getBoundingClientRect", [||]) : None;
  let axis = (client, origin, offset) =>
    switch (rect) {
    | Some(r) when numeric(client) => num(evt, client) -. num(r, origin)
    | Some(_)
    | None => num(evt, offset)
    };
  let x = axis("clientX", "left", "offsetX");
  let y = axis("clientY", "top", "offsetY");
  let px = f => Exp.int(int_of_float(Float.round(f)));
  Exp.tuple([px(x), px(y)]);
};

let touches = (evt, name) => {
  let points = get(evt, name);
  /* A custom event may have an unrelated field called touches.
     A TouchList is dense, so stop at a missing point. */
  let count = int_of_float(num(points, "length"));
  let rec read = (i, acc) =>
    if (i >= count) {
      List.rev(acc);
    } else {
      let p = get(points, Int.to_string(i));
      if (String.equal(kind(p), "object") && Js.Opt.test(p)) {
        let point =
          Exp.tuple_entries([
            field("id", int(p, "identifier")),
            ...coords(p),
          ]);
        read(i + 1, [point, ...acc]);
      } else {
        List.rev(acc);
      };
    };
  field(name, Exp.list_lit(~ty=Typ.unknown(Internal), read(0, [])));
};

/* Clipboard and drag data are available only while the event runs.
   In particular dragover may expose the types but withhold the text. */
let text = (evt, name) => {
  let args = [|Js.Unsafe.inject(Js.string("text/plain"))|];
  switch (call(get(evt, name), "getData", args)) {
  | Some(s) when String.equal(kind(s), "string") =>
    Exp.string(Js.to_string(s))
  | Some(_)
  | None => Exp.string("")
  };
};

let payload = (what: BuiltinsADT.Event.payload, evt): DHExp.t =>
  switch (what) {
  | Mouse => Exp.tuple_entries(mouse(evt))
  | Position => position(evt)
  | Key =>
    Exp.tuple_entries([
      field("key", Exp.string(str(evt, "key"))),
      field("code", Exp.string(str(evt, "code"))),
      ...mods(evt),
    ])
  | Value => Exp.string(input(get(evt, "target")))
  | Check => Exp.bool(bool(get(evt, "target"), "checked"))
  | Wheel =>
    Exp.tuple_entries(
      mouse(evt)
      @ [
        field("deltaX", float(evt, "deltaX")),
        field("deltaY", float(evt, "deltaY")),
        field("deltaZ", float(evt, "deltaZ")),
        field("deltaMode", int(evt, "deltaMode")),
      ],
    )
  | Pointer =>
    Exp.tuple_entries(
      mouse(evt)
      @ [
        field("pointerId", int(evt, "pointerId")),
        field("pointerType", Exp.string(str(evt, "pointerType"))),
        field("buttons", int(evt, "buttons")),
        field("pressure", float(evt, "pressure")),
        field("isPrimary", Exp.bool(bool(evt, "isPrimary"))),
        field("width", float(evt, "width")),
        field("height", float(evt, "height")),
        field("tiltX", int(evt, "tiltX")),
        field("tiltY", int(evt, "tiltY")),
      ],
    )
  | Touch =>
    Exp.tuple_entries([
      touches(evt, "touches"),
      touches(evt, "changedTouches"),
      touches(evt, "targetTouches"),
      ...mods(evt),
    ])
  | Drag =>
    Exp.tuple_entries(
      mouse(evt) @ [field("text", text(evt, "dataTransfer"))],
    )
  | Paste => text(evt, "clipboardData")
  | Scroll =>
    let target = get(evt, "target");
    Exp.tuple_entries([
      field("left", float(target, "scrollLeft")),
      field("top", float(target, "scrollTop")),
    ]);
  };

/* Primitive enumerable fields, including inherited Web IDL attributes
   and a CustomEvent's simple detail. Objects can contain cycles. */
let simple_fields = evt => {
  let names =
    Js.Unsafe.pure_js_expr(
      {|
    (function (e) {
      const names = [];
      try { for (const name in e) names.push(name); } catch (_) {}
      return names;
    })|},
    );
  let fields =
    Js.Unsafe.fun_call(names, [|Js.Unsafe.inject(evt)|])
    |> Js.to_array
    |> Array.to_list
    |> List.filter_map(~f=k => {
         let name = Js.to_string(k);
         let v = get(evt, name);
         switch (kind(v)) {
         | "boolean" =>
           Some((name, `Bool(Js.to_bool(Js.Unsafe.coerce(v)))))
         | "number" =>
           Some((
             name,
             `Float(finite(Js.float_of_number(Js.Unsafe.coerce(v)))),
           ))
         | "string" =>
           Some((name, `String(Js.to_string(Js.Unsafe.coerce(v)))))
         | _ => None
         };
       });
  switch (HazelJson.JsonADT.yojson_to_exp(`Assoc(fields))) {
  | Ok(value) => value
  | Error(_) => Exp.constructor("Null", Some(Some(BuiltinsADT.JSON.t)))
  };
};

let general = (name, evt) =>
  Exp.tuple_entries([
    field("name", Exp.string(name)),
    field("fields", simple_fields(evt)),
    ...List.map(BuiltinsADT.Event.fields, ~f=((kind, label, _)) =>
         field(label, payload(kind, evt))
       ),
  ]);
