/* A table keyed by the IDENTITY of an object, in a JS WeakMap: an entry
   lives only as long as its key. For remembering things about immutable
   values that are met again as the very same object. A WeakMap takes only
   JS objects as keys, so a key that is not one is never remembered:
   finding it gives None and replacing or removing it does nothing. That is
   every immediate (an int, a constant constructor, []), and also the boxed
   OCaml values that js_of_ocaml represents as JS primitives: a float, a
   string, and a big integer (Z.t, Bigint) held as a JS bigint. The WeakMap
   is made at the first replace, not by create and not by a lookup or a
   removal, so a table made at module initialization costs nothing in a
   native build that never uses it, and an empty table costs nothing. */
open Js_of_ocaml;

type t('k, 'v) = {mutable map: option(Js.Unsafe.any)};

let create = (): t('k, 'v) => { map: None };

let map = (table: t('k, 'v)): Js.Unsafe.any =>
  switch (table.map) {
  | Some(m) => m
  | None =>
    let m = Js.Unsafe.new_obj(Js.Unsafe.global##._WeakMap, [||]);
    table.map = Some(m);
    m;
  };

/* Whether a WeakMap takes [key]: a JS object that is not null, or a JS
   function. Obj.is_block does not answer that: under js_of_ocaml it says
   only "not a JS number", which is true of a string and of a bigint, and
   WeakMap.set throws a TypeError on those. */
let ty_object: Lazy.t(Js.t(Js.js_string)) = lazy(Js.string("object"));
let ty_function: Lazy.t(Js.t(Js.js_string)) = lazy(Js.string("function"));
let on_js =
  switch (Stdlib.Sys.backend_type) {
  | Other("js_of_ocaml") => true
  | Native
  | Bytecode
  | Other(_) => false
  };

let is_object = (key: 'k): bool =>
  on_js
  && {
    let ty: Js.t(Js.js_string) = Js.typeof(Obj.magic(key));
    phys_equal(ty, Lazy.force(ty_object))
    && !phys_equal(Obj.repr(key), Obj.repr(Js.null))
    || phys_equal(ty, Lazy.force(ty_function));
  };

/* WeakMap.get returns undefined for primitive keys. Keep the
   object check on set, which would throw for those keys. */
let find_opt = (table: t('k, 'v), key: 'k): option('v) =>
  switch (table.map) {
  | Some(m) =>
    let r: Js.Optdef.t('v) =
      Js.Unsafe.meth_call(m, "get", [|Js.Unsafe.inject(key)|]);
    Js.Optdef.to_option(r);
  | None => None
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
  switch (table.map) {
  | Some(m) when is_object(key) =>
    Js.Unsafe.meth_call(m, "delete", [|Js.Unsafe.inject(key)|]) |> ignore
  | Some(_)
  | None => ()
  };

/* Whether the table has made its WeakMap: for tests. */
let allocated = (table: t('k, 'v)): bool => Option.is_some(table.map);

/* A WeakMap cannot be emptied or listed, so clearing drops it for a new
   one, made at the next use. */
let clear = (table: t('k, 'v)): unit => table.map = None;

let find_or_add = (table, key, ~compute) =>
  switch (find_opt(table, key)) {
  | Some(value) => value
  | None =>
    let value = compute();
    replace(table, key, value);
    value;
  };
