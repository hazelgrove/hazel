open Js_of_ocaml;

/* A WeakMap, made on first use. Only under js_of_ocaml. */
let on_js =
  switch (Stdlib.Sys.backend_type) {
  | Other("js_of_ocaml") => true
  | Native
  | Bytecode
  | Other(_) => false
  };

/* A lookup before the first insertion always misses. Keep the map itself
   here so that a hit needs neither Lazy.force nor a backend check. */
type t('k, 'a) = ref(option(Js.Unsafe.any));

let create = (): t('k, 'a) => ref(None);

let find = (table: t('k, 'a), key: 'k): option('a) =>
  switch (table^) {
  | None => None
  | Some(table) =>
    let found: Js.Optdef.t('a) =
      Js.Unsafe.meth_call(table, "get", [|Js.Unsafe.inject(key)|]);
    Js.Optdef.to_option(found);
  };

let set = (table: t('k, 'a), key: 'k, a: 'a): unit =>
  if (on_js) {
    let map =
      switch (table^) {
      | Some(map) => map
      | None =>
        let map =
          Js.Unsafe.new_obj(
            Js.Unsafe.get(Js.Unsafe.global, "WeakMap"),
            [||],
          );
        table := Some(map);
        map;
      };
    ignore(
      Js.Unsafe.meth_call(
        map,
        "set",
        [|Js.Unsafe.inject(key), Js.Unsafe.inject(a)|],
      ): Js.Unsafe.any,
    );
  };

let find_or_add = (table: t('k, 'a), key: 'k, compute: unit => 'a): 'a =>
  switch (find(table, key)) {
  | Some(a) => a
  | None =>
    let a = compute();
    set(table, key, a);
    a;
  };
