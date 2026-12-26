open Js_of_ocaml;

/* A WeakMap, made on first use. Only under js_of_ocaml. */
let on_js =
  switch (Stdlib.Sys.backend_type) {
  | Other("js_of_ocaml") => true
  | Native
  | Bytecode
  | Other(_) => false
  };

type t('k, 'a) = Lazy.t(option(Js.Unsafe.any));

let create = (): t('k, 'a) =>
  lazy(
    on_js
      ? Some(
          Js.Unsafe.new_obj(
            Js.Unsafe.get(Js.Unsafe.global, "WeakMap"),
            [||],
          ),
        )
      : None
  );

let find = (table: t('k, 'a), key: 'k): option('a) =>
  switch (Lazy.force(table)) {
  | None => None
  | Some(table) =>
    let found: Js.Optdef.t('a) =
      Js.Unsafe.meth_call(table, "get", [|Js.Unsafe.inject(key)|]);
    Js.Optdef.to_option(found);
  };

let set = (table: t('k, 'a), key: 'k, a: 'a): unit =>
  switch (Lazy.force(table)) {
  | None => ()
  | Some(table) =>
    ignore(
      Js.Unsafe.meth_call(
        table,
        "set",
        [|Js.Unsafe.inject(key), Js.Unsafe.inject(a)|],
      ),
    )
  };

let find_or_add = (table: t('k, 'a), key: 'k, compute: unit => 'a): 'a =>
  switch (find(table, key)) {
  | Some(a) => a
  | None =>
    let a = compute();
    set(table, key, a);
    a;
  };

/* Only a nonempty list is an object. */
let memo_list = f => {
  let table = create();
  items =>
    switch (items) {
    | [] => f([])
    | [_, ..._] => find_or_add(table, items, () => f(items))
    };
};
