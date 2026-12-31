/* Runs f, returning how long it took (wall clock, performance.now) and its
   result. */
let timed: (unit => 'a) => (Core.Time_ns.Span.t, 'a);

/* A duration usable in a type that derives show, sexp and yojson. JSON is
   integer nanoseconds as an integer literal, since jsoo's int is 32-bit. */
type span = Core.Time_ns.Span.t;
let pp_span: (Format.formatter, span) => unit;
let sexp_of_span: span => Sexplib0.Sexp.t;
let span_of_sexp: Sexplib0.Sexp.t => span;
let yojson_of_span: span => Yojson.Safe.t;
let span_of_yojson: Yojson.Safe.t => span;

/* "3 mins ago" and the like, for a millisecond timestamp. */
let format_time_diff: float => string;
