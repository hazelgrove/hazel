/* Base's Result, plus binding operators and the converters `[@deriving]`
   expects of a type that contains one. */

include (module type of {
  include Base.Result;
});

module Syntax: {
  let ( let* ): (t('a, 'b), 'a => t('c, 'b)) => t('c, 'b);
  let (let+): (t('a, 'b), 'a => 'c) => t('c, 'b);
};

let pp:
  (
    (Format.formatter, 'a) => unit,
    (Format.formatter, 'b) => unit,
    Format.formatter,
    t('a, 'b)
  ) =>
  unit;
let t_of_yojson:
  (Yojson.Safe.t => 'a, Yojson.Safe.t => 'b, Yojson.Safe.t) => t('a, 'b);
let yojson_of_t:
  ('a => Yojson.Safe.t, 'b => Yojson.Safe.t, t('a, 'b)) => Yojson.Safe.t;
