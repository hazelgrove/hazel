/* A surface may lend one empty SVG viewport to a compiled JS action.
   Its owner retains the root and its static attributes. A frame supplies
   an inert HTML value. Node, Text, Create and Data are the only constructors
   accepted here, and Data("key", ...) names a sibling for virtual_dom.
   This path never reads back an Exp or asks the editor to recompute. */
open Virtual_dom.Vdom;
module Js = Js_of_ocaml.Js;

let invalid = () => invalid_arg("invalid inert SVG frame");
let get = (v: Js.Unsafe.any, k: string): Js.Unsafe.any =>
  Js.Unsafe.get(v, k);
let js_string = v => {
  if (!String.equal(Js.to_string(Js.typeof(Js.Unsafe.coerce(v))), "string")) {
    invalid();
  };
  Js.Unsafe.coerce(v);
};
let string = v => Js.to_string(js_string(v));
let name = v => string(get(v, "c"));
let payload = v => get(v, "v");

let paint = value =>
  switch (value) {
  | "none"
  | "transparent" => true
  | s =>
    String.is_prefix(s, ~prefix="var(--")
    && String.is_suffix(s, ~suffix=")")
    && String.for_all(String.drop_suffix(String.drop_prefix(s, 6), 1), ~f=c =>
         Char.is_alphanum(c) || Char.equal(c, '-')
       )
  };

let attr = (key, a) => {
  let pair = payload(a);
  let k = string(get(pair, "0"));
  let v = js_string(get(pair, "1"));
  switch (name(a), k) {
  | ("Data", "key") =>
    if (Option.is_some(key^)) {
      invalid();
    };
    key := Some("k:" ++ Js.to_string(v));
    Attr.empty;
  | ("Data", suffix)
      when
        String.for_all(suffix, ~f=c =>
          Char.is_alphanum(c) || Char.equal(c, '-')
        ) =>
    Attr.create_js_string("data-" ++ suffix, v)
  | ("Create", "fill" | "stroke") when paint(Js.to_string(v)) =>
    Attr.create_js_string(k, v)
  | (
      "Create",
      "x" | "y" | "r" | "rx" | "ry" | "x1" | "x2" | "width" | "height" |
      "transform" |
      "stroke-width" |
      "stroke-dasharray" |
      "text-anchor" |
      "font-size" |
      "font-weight" |
      "class" |
      "role" |
      "tabindex" |
      "aria-label" |
      "aria-pressed" |
      "aria-hidden" |
      "pointer-events" |
      "d" |
      "opacity",
    ) =>
    Attr.create_js_string(k, v)
  | _ => invalid()
  };
};

let bind = (element: Js.t(Js_of_ocaml.Dom_html.element)) => {
  let previous = ref(Node.create_svg("svg", []));
  /* Keep the converted children of an immutable HTML list. A moving
     group changes its outer attributes every frame, but its title,
     drawing and label share the same virtual nodes throughout the move.
     Count them on every use so sharing cannot bypass the frame limit. */
  let empty = Js.array([||]);
  let children = Array.init(65, ~f=_ => Util.PhysMemo.create());
  /* The outer wrap_callback already wraps its function result.
     Returning a second JS wrapper here would discard the frame. */
  frame => {
    let remaining = ref(250000);
    let spend = n => {
      remaining := remaining^ - n;
      if (remaining^ < 0) {
        invalid();
      };
    };
    let map = (xs, f) => {
      let rec loop = (xs, acc) =>
        if (Js.Unsafe.equals(xs, Js.null)) {
          List.rev(acc);
        } else {
          spend(1);
          let item = f(get(xs, "h"));
          loop(get(xs, "t"), [item, ...acc]);
        };
      loop(xs, []);
    };
    let rec node = (depth, item) => {
      if (depth > 64) {
        invalid();
      };
      let args = payload(item);
      switch (name(item)) {
      | "Text" when depth > 0 => Node.text(string(args))
      | "Node" =>
        let tag = string(get(args, "0"));
        switch (tag) {
        | "svg" when depth == 0 => ()
        | "g"
        | "title"
        | "text"
        | "circle"
        | "rect"
        | "ellipse"
        | "line"
        | "path" when depth > 0 => ()
        | _ => invalid()
        };
        let key = ref(None);
        let attrs = map(get(args, "1"), a => attr(key, a));
        if (depth == 0 && Option.is_some(key^)) {
          invalid();
        };
        let xs = get(args, "2");
        let body =
          if (Js.Unsafe.equals(xs, Js.null)) {
            empty;
          } else {
            let before = remaining^;
            let (result, cost) =
              Util.PhysMemo.find_or_add(
                children[depth],
                xs,
                ~compute=() => {
                  let keys = Hash_set.create((module String));
                  let result =
                    map(
                      xs,
                      child => {
                        let v = node(depth + 1, child);
                        switch (v) {
                        | Node.Element(e) =>
                          Option.iter(
                            Node.Element.key(e),
                            ~f=k => {
                              if (Hash_set.mem(keys, k)) {
                                invalid();
                              };
                              Hash_set.add(keys, k);
                            },
                          )
                        | _ => ()
                        };
                        Node.to_raw(v);
                      },
                    );
                  (Js.array(Array.of_list(result)), before - remaining^);
                },
              );
            remaining := before;
            spend(cost);
            result;
          };
        Node.Expert.create_svg(~key=?key^, tag, Attr.many(attrs), body);
      | _ => invalid()
      };
    };
    let current = node(0, frame);
    let patch = Node.Patch.create(~previous=previous^, ~current);
    if (!Node.Patch.is_empty(patch)) {
      ignore(Node.Patch.apply_js_of_ocaml(patch, element));
    };
    previous := current;
  };
};
