/* A float's identity: its bits, with every NaN taken as one, since
   js_of_ocaml has a single NaN while native code keeps payloads. `0.0` and
   `-0.0` differ. */
let bits = (x: float): int64 =>
  Int64.bits_of_float(Float.is_nan(x) ? Float.nan : x);

let same = (x: float, y: float): bool => Int64.equal(bits(x), bits(y));

/* JS Marshal writes a whole-valued float as an int (and loses the sign
   of -0). A record with only float fields is a Double_array_tag block on
   both web backends, so its contents travel as doubles, even in a cached
   result sent back to a Wasm worker. Keep the text encodings unchanged. */
type t = {f: float};

let equal = (a, b) => same(a.f, b.f);
let pp = (fmt, { f }) => Stdlib.Format.fprintf(fmt, "%F", f);
let sexp_of_t = ({ f }) => Float.sexp_of_t(f);
let t_of_sexp = s => { f: Float.t_of_sexp(s) };
let yojson_of_t = ({ f }) =>
  Ppx_yojson_conv_lib.Yojson_conv.Primitives.yojson_of_float(f);
let t_of_yojson = j => {
  f: Ppx_yojson_conv_lib.Yojson_conv.Primitives.float_of_yojson(j),
};
