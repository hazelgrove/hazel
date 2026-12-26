/* All local until the page selects a worker. */
let set_max_value: int => unit;
let max_value: unit => int;
let min_value: unit => int;
let contains: int => bool;
let of_bigint: Util.Bigint.t => option(int);
let wrap: int => int;
