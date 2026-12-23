/* The part of ts2ocaml's standard library (ts2ocaml-jsoo-stdlib) that the
   generated bindings in this directory use. FlatDoc.mli and
   PatchworkMessages.mli open with `open Ts2ocaml` and `open Ts2ocaml.Dom`;
   having this module here lets them stay exactly as ts2ocaml writes them. The
   library itself is not an option: its generated DOM bindings use `effect` as
   a name, which is a keyword since OCaml 5.3.

   If the generated code ever needs more than `intf`, copy just that
   definition from ts2ocaml_min.ml in https://github.com/ocsigen/ts2ocaml
   (tag jsoo-stdlib-v1.4.6). See docs/patchwork-integration.md. */

/* A JS value described by a TypeScript interface; 'tags only records which */
type intf(-'tags) = Ojs.t;

/* gen_js_api calls these for every type written with `intf` */
let intf_to_js = (_: 'tags => Ojs.t, x: intf('tags)): Ojs.t => x;
let intf_of_js = (_: Ojs.t => 'tags, x: Ojs.t): intf('tags) => x;

/* Opened by the generated code, which uses no DOM types */
module Dom = {};
