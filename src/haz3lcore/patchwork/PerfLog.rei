type t;
let enable: unit => unit;
let disable: unit => unit;
let log: string => unit;
let start: (~context: option(string)=?, string) => t;
let end_: t => unit;
let measure: (string, unit => 'a) => 'a;
let measure_with_context: (string, string, unit => 'a) => 'a;
module Count: {
  let pieces_in_segment: Base.segment => int;
  let pieces_in_segment_deep: Base.segment => int;
};
