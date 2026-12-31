/* The host lends a fixed subset of Three.js to one surface. The program
   controls scene construction and source columns. A Handle requires an
   object of the named kind issued in the current transaction. */
open Js_of_ocaml;

module U = Js.Unsafe;
type bindings = array((string, U.any));
type rule =
  | Handle(string)
  | Numeric(float => bool)
  | Text(string => bool)
  | Boolean;

let obj = (entries: bindings): U.any => U.obj(entries);
let string = s => U.inject(Js.string(s));
let get = (target: U.any, key: string): U.any => U.get(target, key);
let has_type = (v: U.any, name) =>
  String.equal(Js.to_string(Js.typeof(U.coerce(v))), name);
let check = (test: U.any => bool) =>
  U.inject(Js.wrap_callback(v => Js.bool(test(v))));
let number = v => Js.to_float(U.coerce(v));

let encode =
  fun
  | Handle(kind) => string(kind)
  | Boolean => check(v => has_type(v, "boolean"))
  | Numeric(test) =>
    check(v =>
      has_type(v, "number")
      && {
        let x = number(v);
        Float.is_finite(x) && test(x);
      }
    )
  | Text(test) =>
    check(v =>
      has_type(v, "string")
      && (U.get(v, "length"): int) <= 128
      && test(Js.to_string(U.coerce(v)))
    );

let args = rules => U.inject(Js.array(Array.map(rules, ~f=encode)));
let map_values = (entries, f) =>
  obj(Array.map(entries, ~f=((key, value)) => (key, f(value))));
let methods = specs => ("methods", map_values(specs, args));
let fields = specs => ("fields", map_values(specs, encode));
let reads = specs => ("reads", obj(specs));
let limits = specs => (
  "limits",
  map_values(specs, (n: int) => U.inject(n)),
);
let kind = name => ("kind", string(name));

let positive = Numeric(n => Float.(n > 0.));
let bounded = bound => Numeric(n => Float.(abs(n) <= bound));
let exact = value => Numeric(n => Float.equal(n, value));
let unit_interval = Numeric(n => Float.(n >= 0. && n <= 1.));
let side =
  Numeric(
    n => Float.equal(n, 0.) || Float.equal(n, 1.) || Float.equal(n, 2.),
  );
let hex =
  Text(
    s =>
      String.length(s) == 7
      && Char.equal(s.[0], '#')
      && String.for_all(String.drop_prefix(s, 1), ~f=Char.is_hex_digit),
  );
let vector = () => {
  let axis = bounded(10000.);
  methods([|("set", [|axis, axis, axis|])|]);
};

/* Validate typed storage in the bulk loop, without invoking a callback
   per scalar. Reference columns are confined to this append's vertex
   interval, even in a stream shared across many transactions. */
type column =
  | Float3(string, int)
  | Triangle(
      string,
      [
        | `U16
        | `U32
      ],
    )
  | Label(string, int);

let column =
  fun
  | Float3(name, bound) =>
    obj([|
      kind(name),
      ("width", U.inject(3)),
      ("accept", U.inject(bound)),
      ("format", U.get(U.global, "Float32Array")),
    |])
  | Triangle(name, storage) => {
      let format =
        switch (storage) {
        | `U16 => "Uint16Array"
        | `U32 => "Uint32Array"
        };
      obj([|
        kind(name),
        ("width", U.inject(3)),
        ("ref", U.inject(0)),
        ("format", U.get(U.global, format)),
      |]);
    }
  | Label(name, limit) =>
    obj([|
      kind(name),
      ("width", U.inject(1)),
      ("accept", obj([|("textLimit", U.inject(limit))|])),
    |]);

let columns = specs => ("columns", map_values(specs, column));
let table = (limit: int, specs, constraints) =>
  obj(
    Array.concat([
      [|("limit", U.inject(limit)), columns(specs)|],
      constraints,
    ]),
  );
let indexed = (max_vertices, vertices, faces) => [|
  table(max_vertices, vertices, [|("batch", U.inject(65536))|]),
  table(
    2 * max_vertices,
    faces,
    [|
      (
        "relative",
        obj([|("table", U.inject(0)), ("factor", U.inject(2))|]),
      ),
    |],
  ),
|];
let bulk = (name, ~stream=false, limit: int, schema) =>
  obj([|
    (
      "columns",
      obj([|
        kind(name),
        ("stream", U.inject(Js.bool(stream))),
        ("limit", U.inject(limit)),
        ("schema", U.inject(Js.array(schema))),
      |]),
    ),
  |]);

let factory = (three, name, ~limit=1, rules, grant) =>
  obj([|
    (
      "factory",
      obj([|
        ("ctor", get(three, name)),
        ("args", args(rules)),
        ("limit", U.inject(limit)),
        ("grant", obj(grant)),
      |]),
    ),
  |]);

/* Allocate fresh grants on each configuration. Stream ownership and
   per-transaction quotas depend on grant identity. */
let imports = (three: U.any): bindings => {
  let factory = factory(three);
  let node = kind("node");
  let tint =
    reads([|("color", obj([|methods([|("set", [|hex|])|])|]))|]);
  let strength = bounded(100.);
  let position = Text(String.equal("position"));
  let attribute =
    Text(s => String.equal(s, "position") || String.equal(s, "color"));
  [|
    (
      "Three.Scene",
      factory(
        "Scene",
        [||],
        [|kind("scene"), methods([|("add", [|Handle("node")|])|])|],
      ),
    ),
    (
      "Three.Group",
      factory(
        "Group",
        ~limit=8,
        [||],
        [|
          node,
          fields([|
            ("name", Text(s => !String.is_empty(s))),
            ("material", Handle("flat")),
          |]),
        |],
      ),
    ),
    (
      "Three.Mesh",
      factory("Mesh", [|Handle("triangles"), Handle("lit")|], [|node|]),
    ),
    (
      "Three.LineLoop",
      factory(
        "LineLoop",
        [|Handle("outline"), Handle("line")|],
        [|node|],
      ),
    ),
    (
      "Three.MeshStandardMaterial",
      factory(
        "MeshStandardMaterial",
        [||],
        [|
          kind("lit"),
          fields([|
            ("roughness", unit_interval),
            ("vertexColors", Boolean),
            ("side", side),
          |]),
        |],
      ),
    ),
    (
      "Three.MeshBasicMaterial",
      factory(
        "MeshBasicMaterial",
        ~limit=8,
        [||],
        [|
          kind("flat"),
          tint,
          fields([|
            ("depthTest", Boolean),
            ("depthWrite", Boolean),
            ("side", side),
          |]),
        |],
      ),
    ),
    (
      "Three.LineBasicMaterial",
      factory(
        "LineBasicMaterial",
        [||],
        [|
          kind("line"),
          tint,
          fields([|("opacity", unit_interval), ("transparent", Boolean)|]),
        |],
      ),
    ),
    (
      "Three.DirectionalLight",
      factory(
        "DirectionalLight",
        ~limit=8,
        [|hex, strength|],
        [|node, reads([|("position", obj([|vector()|]))|])|],
      ),
    ),
    (
      "Three.HemisphereLight",
      factory(
        "HemisphereLight",
        ~limit=8,
        [|hex, hex, strength|],
        [|node|],
      ),
    ),
    (
      "Three.BufferAttribute",
      factory(
        "BufferAttribute",
        ~limit=2,
        [|Handle("xyz"), exact(3.)|],
        [|kind("attribute")|],
      ),
    ),
    (
      "Three.IndexAttribute",
      factory(
        "BufferAttribute",
        [|Handle("indices"), exact(1.)|],
        [|kind("index")|],
      ),
    ),
    (
      "Three.BufferGeometry",
      factory(
        "BufferGeometry",
        [||],
        [|
          kind("triangles"),
          methods([|
            ("setAttribute", [|attribute, Handle("attribute")|]),
            ("setIndex", [|Handle("index")|]),
            ("computeVertexNormals", [||]),
          |]),
          limits([|
            ("setAttribute", 2),
            ("setIndex", 1),
            ("computeVertexNormals", 1),
          |]),
          reads([|
            ("userData", obj([|fields([|("targets", Handle("ids"))|])|])),
          |]),
        |],
      ),
    ),
    (
      "Three.PathAttribute",
      factory(
        "BufferAttribute",
        [|Handle("path_xyz"), exact(3.)|],
        [|kind("path_attribute")|],
      ),
    ),
    (
      "Three.PathGeometry",
      factory(
        "BufferGeometry",
        [||],
        [|
          kind("outline"),
          methods([|
            ("setAttribute", [|position, Handle("path_attribute")|]),
          |]),
          limits([|("setAttribute", 1)|]),
        |],
      ),
    ),
    (
      "Upload",
      bulk(
        "model",
        ~stream=true,
        2,
        indexed(
          300000,
          [|
            ("positions", Float3("xyz", 10000)),
            ("colors", Float3("xyz", 100)),
          |],
          [|
            ("indices", Triangle("indices", `U32)),
            ("targets", Label("ids", 1024)),
          |],
        ),
      ),
    ),
    (
      "Outline",
      bulk(
        "path",
        1,
        [|
          table(
            2048,
            [|("positions", Float3("path_xyz", 10000))|],
            [|("min", U.inject(3))|],
          ),
        |],
      ),
    ),
  |];
};

/* Local batches share neither attributes nor indices with streamed data. */
let overlays = (three: U.any): bindings => {
  let local = (name, rules, grant) =>
    factory(three, name, ~limit=128, rules, grant);
  let order = Numeric(n => Float.is_integer(n) && Float.(abs(n) <= 65535.));
  [|
    (
      "Markers",
      bulk(
        "shape",
        128,
        indexed(
          512,
          [|("positions", Float3("local_xyz", 10000))|],
          [|("indices", Triangle("local_indices", `U16))|],
        ),
      ),
    ),
    (
      "Three.LocalPosition",
      local(
        "BufferAttribute",
        [|Handle("local_xyz"), exact(3.)|],
        [|kind("local_position")|],
      ),
    ),
    (
      "Three.LocalIndex",
      local(
        "BufferAttribute",
        [|Handle("local_indices"), exact(1.)|],
        [|kind("local_index")|],
      ),
    ),
    (
      "Three.LocalGeometry",
      local(
        "BufferGeometry",
        [||],
        [|
          kind("local_geom"),
          methods([|
            (
              "setAttribute",
              [|Text(String.equal("position")), Handle("local_position")|],
            ),
            ("setIndex", [|Handle("local_index")|]),
          |]),
        |],
      ),
    ),
    (
      "Three.LocalMesh",
      local(
        "Mesh",
        [|Handle("local_geom"), Handle("flat")|],
        [|kind("local_mesh"), fields([|("renderOrder", order)|])|],
      ),
    ),
  |];
};

/* Compare each pending pair against the current native settings, including
   updates where the program supplies only one of the two fields. */
let ordered = (target, low, high, test) => (
  "valid",
  check(patch => {
    let value = key => {
      let v = get(patch, key);
      number(has_type(v, "undefined") ? get(target, key) : v);
    };
    test(value(low), value(high));
  }),
);

let camera = (camera: U.any, controls: U.any): bindings => {
  let speed = bounded(100.);
  [|
    ("Eye", obj([|vector(), ("target", get(camera, "position"))|])),
    ("Target", obj([|vector(), ("target", get(controls, "target"))|])),
    (
      "Camera",
      obj([|
        ("target", camera),
        methods([|("updateProjectionMatrix", [||])|]),
        fields([|
          ("aspect", positive),
          ("fov", Numeric(n => Float.(n > 0. && n < 180.))),
          ("near", positive),
          ("far", positive),
        |]),
        ordered(camera, "near", "far", (a, b) => Float.(a < b)),
      |]),
    ),
    (
      "Orbit",
      obj([|
        ("target", controls),
        methods([|
          ("update", [||]),
          ("saveState", [||]),
          ("reset", [||]),
        |]),
        fields([|
          ("rotateSpeed", speed),
          ("zoomSpeed", speed),
          ("panSpeed", speed),
          ("minDistance", positive),
          ("maxDistance", positive),
          ("autoRotate", Boolean),
          ("autoRotateSpeed", speed),
        |]),
        ordered(controls, "minDistance", "maxDistance", (a, b) =>
          Float.(a <= b)
        ),
      |]),
    ),
  |];
};
