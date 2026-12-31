/* Raycaster samples direct tagged meshes. A geometry's targets array
   holds a string per triangle. Unmarked helpers and groups stay inert. */
open Js_of_ocaml;

let js = Js.Unsafe.inject;
let get = (v, k): Js.Unsafe.any => Js.Unsafe.get(v, k);
let call = (v, k, args): Js.Unsafe.any => Js.Unsafe.meth_call(v, k, args);
let obj = fields => js(Js.Unsafe.obj(fields));
let is = (v, kind) =>
  String.equal(Js.to_string(Js.typeof(Js.Unsafe.coerce(v))), kind);
let coordinate = (point, key) => {
  let v = get(point, key);
  if (!is(v, "number")
      || !Float.is_finite(Js.float_of_number(Js.Unsafe.coerce(v)))) {
    invalid_arg("invalid viewport coordinate");
  };
  v;
};

let targets = mesh =>
  get(get(get(mesh, "geometry"), "userData"), "targets");
let intersect = (ray, scene) => {
  let meshes =
    Js.to_array(Js.Unsafe.get(scene, "children"))
    |> Array.filter(~f=child =>
         Js.Unsafe.equals(get(child, "isMesh"), Js._true)
         && !Js.Unsafe.equals(targets(child), Js.null)
       );
  let hits =
    call(
      ray,
      "intersectObjects",
      [|js(Js.array(meshes)), js(Js._false)|],
    );
  let first = get(hits, 0);
  let miss = js(Js.string(""));
  if (Js.Unsafe.equals(first, Js.null)) {
    miss;
  } else {
    let id = get(targets(get(first, "object")), get(first, "faceIndex"));
    is(id, "string") ? id : miss;
  };
};

/* Matrix4.elements stores columns. The slide projects world points by
   taking a dot product with each of these four rows. */
let projection = (three, camera) => {
  let matrix: Js.Unsafe.any = Js.Unsafe.new_obj(get(three, "Matrix4"), [||]);
  ignore(
    call(
      matrix,
      "multiplyMatrices",
      [|
        get(camera, "projectionMatrix"),
        get(camera, "matrixWorldInverse"),
      |],
    ),
  );
  let m = get(matrix, "elements");
  let row = i =>
    obj([|
      ("x", get(m, i)),
      ("y", get(m, i + 4)),
      ("z", get(m, i + 8)),
      ("w", get(m, i + 12)),
    |]);
  obj([|("x", row(0)), ("y", row(1)), ("z", row(2)), ("w", row(3))|]);
};

/* Press and hover use the same viewport callback. Intersect between
   transactions so the browser's raycast consumes neither callback budget. */
let sample =
    (three, camera, canvas: Js.t(Dom_html.element), scene, respond, contact)
    : Js.Unsafe.any => {
  let rect = canvas##getBoundingClientRect;
  let viewport =
    obj([|
      ("contact", js(contact)),
      ("left", js(rect##.left)),
      ("top", js(rect##.top)),
      ("width", js(rect##.width)),
      ("height", js(rect##.height)),
    |]);
  let event = obj([|("c", js(Js.string("Viewport"))), ("v", viewport)|]);
  let reply: Js.Unsafe.any = Js.Unsafe.fun_call(respond, [|event|]);
  let position = get(reply, "v");
  let point = key => {
    let p = get(position, key);
    obj([|("x", coordinate(p, "x")), ("y", coordinate(p, "y"))|]);
  };
  let ray: Js.Unsafe.any = Js.Unsafe.new_obj(get(three, "Raycaster"), [||]);
  ignore(call(camera, "updateMatrixWorld", [||]));
  ignore(call(ray, "setFromCamera", [|point("ndc"), js(camera)|]));
  obj([|
    ("hit", intersect(ray, scene)),
    ("cursor", point("cursor")),
    ("width", js(rect##.width)),
    ("height", js(rect##.height)),
    ("matrix", projection(three, camera)),
  |]);
};
