let now: unit => float;
let totals: Core.Hashtbl.t(string, (float, int));
let record: (string, float) => unit;
let time: (string, unit => 'a) => 'a;
let reset: unit => unit;
let summary: unit => string;
let take_summary: unit => string;
