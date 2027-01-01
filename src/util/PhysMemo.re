/* A JS WeakMap, which compares its keys as phys_equal does and drops a result
 * with its key. A constant (an empty list) is no object, and so not kept. */

open Js_of_ocaml;

type t('key, 'result) = ref(Js.Unsafe.any);

let weak_map = (): Js.Unsafe.any =>
  Js.Unsafe.new_obj(Js.Unsafe.get(Js.Unsafe.global, "WeakMap"), [||]);

let create = () => ref(weak_map());

let clear = (memo: t(_, _)) => memo := weak_map();

let is_object = (key: 'key): bool =>
  Js.equals(Js.typeof(Js.Unsafe.inject(key)), Js.string("object"));

/* WeakMap.get returns undefined for a primitive key too. Only set
   needs to guard against keys that cannot be stored. */
let find = (memo: t('key, 'result), key: 'key): option('result) =>
  Js.Optdef.to_option(
    Js.Unsafe.meth_call(memo^, "get", [|Js.Unsafe.inject(key)|]),
  );

let set = (memo: t('key, 'result), key: 'key, result: 'result): unit =>
  if (is_object(key)) {
    ignore(
      Js.Unsafe.meth_call(
        memo^,
        "set",
        [|Js.Unsafe.inject(key), Js.Unsafe.inject(result)|],
      ): Js.Unsafe.any,
    );
  };

let find_or_add = (memo: t('key, 'result), key: 'key, ~compute): 'result =>
  switch (find(memo, key)) {
  | Some(result) => result
  | None =>
    let result = compute();
    set(memo, key, result);
    result;
  };
