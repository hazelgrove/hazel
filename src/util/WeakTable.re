open Js_of_ocaml;

/* A JS WeakMap. */
type t('k, 'a) = option(Js.Unsafe.any);

let on_js =
  switch (Stdlib.Sys.backend_type) {
  | Other("js_of_ocaml") => true
  | Native
  | Bytecode
  | Other(_) => false
  };

let create = (): t('k, 'a) =>
  on_js
    ? Some(
        Js.Unsafe.new_obj(Js.Unsafe.get(Js.Unsafe.global, "WeakMap"), [||]),
      )
    : None;

let find = (table: t('k, 'a), key: 'k): option('a) =>
  Option.bind(
    table,
    ~f=table => {
      let found: Js.Optdef.t('a) =
        Js.Unsafe.meth_call(table, "get", [|Js.Unsafe.inject(key)|]);
      Js.Optdef.to_option(found);
    },
  );

let set = (table: t('k, 'a), key: 'k, a: 'a): unit =>
  Option.iter(table, ~f=table =>
    ignore(
      Js.Unsafe.meth_call(
        table,
        "set",
        [|Js.Unsafe.inject(key), Js.Unsafe.inject(a)|],
      ),
    )
  );

let find_or_add = (table: t('k, 'a), key: 'k, compute: unit => 'a): 'a =>
  switch (find(table, key)) {
  | Some(a) => a
  | None =>
    let a = compute();
    set(table, key, a);
    a;
  };
