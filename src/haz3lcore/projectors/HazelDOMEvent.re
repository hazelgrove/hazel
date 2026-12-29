open Js_of_ocaml;
open Language;
open IdTagged.FreshGrammar;

/* A DomEvent can be any event, including one made by a page. Missing
   fields (and getters that throw) give the empty string, false, 0 or [].
   Never pass references to the page into a Hazel value. */
let get = (obj, key) =>
  try(Js.Unsafe.get(obj, Js.string(key))) {
  | _ => Js.Unsafe.get(Js.Unsafe.global, "undefined")
  };
let kind = v => Js.to_string(Js.typeof(Js.Unsafe.inject(v)));
let num = (obj, key): float => {
  let n = get(obj, key);
  String.equal(kind(n), "number") && Float.is_finite(n) ? n : 0.;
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
  let (x, y) =
    if (String.equal(kind(get(target, "getBoundingClientRect")), "function")
        && String.equal(kind(get(evt, "clientX")), "number")) {
      let rect = Js.Unsafe.meth_call(target, "getBoundingClientRect", [||]);
      (
        num(evt, "clientX") -. num(rect, "left"),
        num(evt, "clientY") -. num(rect, "top"),
      );
    } else {
      (num(evt, "offsetX"), num(evt, "offsetY"));
    };
  let px = f => Exp.int(int_of_float(Float.round(f)));
  Exp.tuple([px(x), px(y)]);
};

let touches = (evt, name) => {
  let points = get(evt, name);
  let count = max(0, int_of_float(num(points, "length")));
  field(
    name,
    Exp.list_lit(
      ~ty=Typ.unknown(Internal),
      List.init(
        count,
        ~f=i => {
          let p = get(points, Int.to_string(i));
          Exp.tuple_entries([
            field("id", int(p, "identifier")),
            ...coords(p),
          ]);
        },
      ),
    ),
  );
};

/* Clipboard and drag data are available only while the event runs.
   In particular dragover may expose the types but withhold the text. */
let text = (evt, name) =>
  Exp.string(
    try({
      let data = get(evt, name);
      let s =
        Js.Unsafe.meth_call(
          data,
          "getData",
          [|Js.Unsafe.inject(Js.string("text/plain"))|],
        );
      String.equal(kind(s), "string") ? Js.to_string(s) : "";
    }) {
    | _ => ""
    },
  );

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
         | "boolean" => Some((name, `Bool(bool(evt, name))))
         | "number" => Some((name, `Float(num(evt, name))))
         | "string" => Some((name, `String(str(evt, name))))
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
