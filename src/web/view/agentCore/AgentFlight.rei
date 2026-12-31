let fresh: unit => int;
let register: (int, Util.API.streaming_handle) => unit;
let finish: int => unit;
let abort: int => unit;
let live: int => bool;
let deferred: (int, unit => unit, unit) => unit;
