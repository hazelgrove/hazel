/* As in HazelDOM.patch_rows, compare keys by their exact bytes. The
   parser uses each table only until it has made the immutable indexes.
   The reference reader and native builds insert directly. */
module Table = Virtual_dom.Js_map;
type t('a) =
  | Direct(Util.Id.Map.t('a))
  | Collect({
      values: Table.t(Js_of_ocaml.Js.t(Js_of_ocaml.Js.js_string), 'a),
      mutable keys: list(Util.Id.t),
    });

let empty = Direct(Util.Id.Map.empty);
let start = () =>
  switch (Stdlib.Sys.backend_type) {
  | Other("js_of_ocaml") =>
    Collect({
      values: Table.create(),
      keys: [],
    })
  | Native
  | Bytecode
  | Other(_) => empty
  };

let bytes = id =>
  Js_of_ocaml.Js.bytestring(Uuidm.unsafe_to_binary_string(id));

let set = (index, ~key, ~data) =>
  switch (index) {
  | Direct(m) => Direct(Util.Id.Map.set(m, ~key, ~data))
  | Collect(t) =>
    let k = bytes(key);
    if (Option.is_none(Table.get(t.values, k))) {
      t.keys = [key, ...t.keys];
    };
    Table.set(t.values, k, data);
    index;
  };

let find = (index, key) =>
  switch (index) {
  | Direct(m) => Util.Id.Map.find(m, key)
  | Collect(t) => Table.get(t.values, bytes(key))
  };

let finish =
  fun
  | Direct(m) => m
  | Collect({ values, keys }) =>
    List.map(keys, ~f=id =>
      (id, Table.get(values, bytes(id)) |> Option.value_exn)
    )
    |> Util.Id.Map.of_unique_keys
    |> Option.value_exn;
