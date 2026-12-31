/* A float's identity: its bits, with every NaN taken as one, since
   js_of_ocaml has a single NaN while native code keeps payloads. `0.0` and
   `-0.0` differ. */
let bits = (x: float): int64 =>
  Int64.bits_of_float(Float.is_nan(x) ? Float.nan : x);

let same = (x: float, y: float): bool => Int64.equal(bits(x), bits(y));
