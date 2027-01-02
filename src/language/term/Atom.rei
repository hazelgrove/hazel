[@deriving (show({ with_path: false }), sexp, yojson, enumerate, eq)]
type cls =
  | Int
  | SInt
  | Nat
  | Float
  | Bool
  | String;
type kind('a) =
  | Int: kind(Util.Bigint.t)
  | SInt: kind(int)
  | Nat: kind(Util.Bigint.t)
  | Float: kind(float)
  | Bool: kind(bool)
  | String: kind(string);
/* `equal` holds of the same literal; floats compare by `Util.FloatUtil.same`. */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t =
  | Int(Util.Bigint.t)
  | SInt(int)
  | Nat(Util.Bigint.t)
  | Float(float)
  | Bool(bool)
  | String(string);
/* The same text for two literals just if `equal` holds of them. */
let key: t => string;
let is_negative: t => bool;
let cls_of_kind: kind('a) => cls;
let cls_of_t: t => cls;
let unbox: (kind('a), t) => option('a);
type wrapper =
  | V('a, kind('a)): wrapper;
let unpack: t => wrapper;
let repack: (kind('a), 'a) => t;
type cls_wrapper =
  | W(kind('a)): cls_wrapper;
let (let.cls): (cls, cls_wrapper => 'b) => 'b;
let to_literal: t => string;
type builtin =
  | OneFun(
      kind('a),
      kind('b),
      'a => Core.result('b, InvalidOperationError.t),
    )
    : builtin
  | TwoFun(
      kind('a),
      kind('b),
      kind('c),
      ('a, 'b) => Core.result('c, InvalidOperationError.t),
    )
    : builtin;
type compare_entry =
  | Cmp(kind('a), ('a, 'a) => int): compare_entry;
let compare_of_cls: cls => option(compare_entry);
let compare_builtin: cls => option(string);
let compare_builtins: list((string, compare_entry));
let conversions_from: cls => list((string, cls));
let converter_builtins: list((string, builtin));
