/* A compiled livelit view's answer, still in JS, drawn straight into the virtual DOM (^ticket(714)). A form it does not
   draw raises HazelJit.Unsupported, and the caller draws through Hazel instead. */
let go:
  (HazelDOM.t, Language.HazelJitValue.types, Js_of_ocaml.Js.Unsafe.any) =>
  Virtual_dom.Vdom.Node.t;
/* An update's command tree, run down to its model in JS: the foreign commands (foreign_get, foreign_set) only; any
   other raises HazelJit.Unsupported. */
let run_update: Js_of_ocaml.Js.Unsafe.any => Js_of_ocaml.Js.Unsafe.any;
