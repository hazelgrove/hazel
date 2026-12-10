let timed: (unit => 'a) => (Core.Time_ns.Span.t, 'a);
type span = Core.Time_ns.Span.t;
let pp_span: (Base.Formatter.t, Core.Time_ns.Span.t) => unit;
let sexp_of_span: Core.Time_ns.Span.t => Sexplib0.Sexp.t;
let span_of_sexp: Sexplib0.Sexp.t => Core.Time_ns.Span.t;
let yojson_of_span: span => Yojson.Safe.t;
let span_of_yojson: Yojson.Safe.t => span;
let format_time_diff: float => string;
