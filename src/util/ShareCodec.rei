let min_size: int;
let max_entries: int;
let impl: lazy_t(ValueHash.Pairs.t);
let call: ('a, array(ValueHash.Pairs.t)) => 'b;
module Client: {
  let encode: 'a => 'a;
  let reset: unit => unit;
  let size: unit => int;
};
module Worker: {
  let decode: 'a => 'a;
  let reset: unit => unit;
  let size: unit => int;
};
