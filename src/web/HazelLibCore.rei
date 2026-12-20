open Js_of_ocaml;

let version: string;

let js_string: string => Js.Unsafe.any;

/* { errors: [string] } */
let analyze: string => Js.Unsafe.any;

/* { errors: [string], value } */
let run: string => Js.Unsafe.any;
