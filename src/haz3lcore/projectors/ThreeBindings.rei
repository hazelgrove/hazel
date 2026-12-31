module U = Js_of_ocaml.Js.Unsafe;
type bindings = array((string, U.any));
type rule =
  | Handle(string)
  | Numeric(float => bool)
  | Text(string => bool)
  | Boolean;
let obj: bindings => U.any;
let string: string => U.any;
let get: (U.any, string) => U.any;
let has_type: (U.any, string) => bool;
let check: (U.any => bool) => U.any;
let number: Js_of_ocaml.Js.t('a) => float;
let methods: array((string, array(rule))) => (string, U.any);
let fields: array((string, rule)) => (string, U.any);
let reads: bindings => (string, U.any);
let limits: array((string, int)) => (string, U.any);
let kind: string => (string, U.any);
let positive: rule;
let bounded: float => rule;
let unit_interval: rule;
let imports: U.any => bindings;
let overlays: U.any => bindings;
let camera: (U.any, U.any) => bindings;
