open Language;
open Js_of_ocaml;
/* A property of anything on the page, undefined if it cannot be read, and
   the result of a method, None if there is none or it throws. */
let get: ('a, string) => 'b;
let call: ('a, string, array(Js.Unsafe.any)) => option('b);
let in_text_field: (~drop: bool=?, 'a) => bool;
let dropped_link: 'a => bool;
let payload: (BuiltinsADT.Event.payload, Js.Unsafe.any) => DHExp.t;
let general: (string, Js.Unsafe.any) => DHExp.t;
