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
  /* Controls inherit editability too, but their live text is their value. */
  switch (String.lowercase(str(target, "tagName"))) {
  | "input"
  | "textarea"
  | "select" => str(target, "value")
  /* Only an editing host has editable text outside a form control. */
  | _ =>
    str(target, bool(target, "isContentEditable") ? "textContent" : "value")
  };

/* isContentEditable includes descendants and respects a nested false.
   A control's own editing mode takes precedence over inheritance. */
let in_text_field = (~drop=false, evt) => {
  let target = get(evt, "target");
  switch (String.lowercase(str(target, "tagName"))) {
  | "input"
  | "textarea" =>
    let writable =
      Js_of_ocaml.Js.(
        call(target, "matches", [|Unsafe.inject(string(":read-write"))|])
        |> Option.exists(~f=to_bool)
      );
    /* Chromium's date/time controls are writable but do not take text
       drops. Selection identifies text editors except number and email,
       which also accept dropped text but expose no selection. */
    writable
    && (
      !drop
      || String.equal(kind(get(target, "selectionStart")), "number")
      || List.mem(
           ["number", "email"],
           str(target, "type"),
           ~equal=String.equal,
         )
    );
  /* Only a contenteditable surface takes text outside the controls. */
  | _ => bool(target, "isContentEditable")
  };
};

/* A link may also offer text/plain. Do not let its default action
   replace the editor, even when the target normally takes text. */
let dropped_link = evt => {
  let types = get(get(evt, "dataTransfer"), "types");
  call(types, "includes", [|Js.Unsafe.inject(Js.string("text/uri-list"))|])
  |> Option.exists(~f=Js.to_bool);
};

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

let rec record = (evt, fields: list(BuiltinsADT.Event.field)) =>
  Exp.tuple_entries(
    List.map(fields, ~f=((label, source, name)) =>
      Exp.labeled(
        label,
        switch (source) {
        | Float => float(evt, name)
        | OfTarget => float(get(evt, "target"), name)
        | Int => int(evt, name)
        | Bool => Exp.bool(bool(evt, name))
        | String => Exp.string(str(evt, name))
        | Points => touches(evt, name)
        | Transfer => text(evt, name)
        },
      )
    ),
  )
and touches = (evt, name) => {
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
        read(i + 1, [record(p, BuiltinsADT.Event.touch_point), ...acc]);
      } else {
        List.rev(acc);
      };
    };
  Exp.list_lit(~ty=Typ.unknown(Internal), read(0, []));
};

let payload = (what: BuiltinsADT.Event.payload, evt): DHExp.t =>
  switch (what) {
  | Position => position(evt)
  | Value => Exp.string(input(get(evt, "target")))
  | Check => Exp.bool(bool(get(evt, "target"), "checked"))
  | Paste => text(evt, "clipboardData")
  | Record(_, fields) => record(evt, fields)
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
  /* These are runtime strings, so neither names nor values need the
     escaping used when converting JSON to source expressions. */
  let json = HazelJson.JsonADT.ap_ctr;
  let fields =
    Js.Unsafe.fun_call(names, [|Js.Unsafe.inject(evt)|])
    |> Js.to_array
    |> Array.to_list
    |> List.filter_map(~f=k => {
         let name = Js.to_string(k);
         let v = get(evt, name);
         let field = (tag, value) =>
           Some(Exp.tuple([Exp.string(name), json(tag, value)]));
         switch (kind(v)) {
         | "boolean" =>
           field("Bool", Exp.bool(Js.to_bool(Js.Unsafe.coerce(v))))
         | "number" =>
           field(
             "Float",
             Exp.float(finite(Js.float_of_number(Js.Unsafe.coerce(v)))),
           )
         | "string" =>
           field("String", Exp.string(Js.to_string(Js.Unsafe.coerce(v))))
         /* Skip objects and other non-primitive fields. */
         | _ => None
         };
       });
  json("Assoc", Exp.list_lit(~ty=Typ.unknown(Internal), fields));
};

let general = (name, evt) =>
  Exp.tuple_entries([
    Exp.labeled("name", Exp.string(name)),
    Exp.labeled("fields", simple_fields(evt)),
    ...List.map(BuiltinsADT.Event.parts, ~f=((label, what)) =>
         Exp.labeled(label, payload(what, evt))
       ),
  ]);
