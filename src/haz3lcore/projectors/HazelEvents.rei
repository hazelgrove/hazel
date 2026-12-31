type receiver = {
  instance: Js_of_ocaml.Js.Unsafe.any,
  respond: Js_of_ocaml.Js.Unsafe.any,
};
type scope = {
  mutable root: option(Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element)),
  mutable active: option(receiver),
};
let create: unit => scope;
let boundary: scope => Virtual_dom.Vdom.Attr.t;
let attr:
  (scope, string, Js_of_ocaml.Js.Unsafe.any) => Virtual_dom.Vdom.Attr.t;
