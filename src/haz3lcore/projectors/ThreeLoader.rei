open Js_of_ocaml;
let install:
  (
    ~on_mount: unit => unit,
    (
      Js.Unsafe.any,
      Js.Unsafe.any,
      Js.Unsafe.any,
      Js.Unsafe.any,
      Js.Unsafe.any,
      Js.Unsafe.any
    ) =>
    Js.Unsafe.any
  ) =>
  unit;
