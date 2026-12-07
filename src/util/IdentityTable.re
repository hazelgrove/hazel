/* A table keyed by the IDENTITY of an object, in a JS WeakMap: an entry
   lives only as long as its key. For remembering things about immutable
   values that are met again as the very same object. A WeakMap takes only
   objects as keys, so an immediate key (an int, a constant constructor,
   []) is never remembered: finding it gives None and replacing it does
   nothing. The WeakMap is made at the first use, not by create, so a
   table made at module initialization costs nothing in a native build
   that never uses it. */
open Js_of_ocaml;

type t('k, 'v) = {mutable map: option(Js.Unsafe.any)};

let create = (): t('k, 'v) => {map: None};

let map = (table: t('k, 'v)): Js.Unsafe.any =>
  switch (table.map) {
  | Some(m) => m
  | None =>
    let m = Js.Unsafe.new_obj(Js.Unsafe.global##._WeakMap, [||]);
    table.map = Some(m);
    m;
  };

let is_object = (key: 'k): bool => Obj.is_block(Obj.repr(key));

let find_opt = (table: t('k, 'v), key: 'k): option('v) =>
  if (is_object(key)) {
    let r: Js.Optdef.t('v) =
      Js.Unsafe.meth_call(map(table), "get", [|Js.Unsafe.inject(key)|]);
    Js.Optdef.to_option(r);
  } else {
    None;
  };

let replace = (table: t('k, 'v), key: 'k, value: 'v): unit =>
  if (is_object(key)) {
    Js.Unsafe.meth_call(
      map(table),
      "set",
      [|Js.Unsafe.inject(key), Js.Unsafe.inject(value)|],
    )
    |> ignore;
  };

let remove = (table: t('k, 'v), key: 'k): unit =>
  if (is_object(key)) {
    Js.Unsafe.meth_call(map(table), "delete", [|Js.Unsafe.inject(key)|])
    |> ignore;
  };

/* A WeakMap cannot be emptied or listed, so clearing drops it for a new
   one, made at the next use. */
let clear = (table: t('k, 'v)): unit => table.map = None;
