open Haz3lcore;
open Outline;

let rec flatten = (rows: t): t =>
  List.concat_map(rows, ~f=e => [e, ...flatten(e.children)]);

let kind = (k: kind) =>
  switch (k) {
  | Module => "module"
  | Function => "fn"
  | Value => "let"
  | Type => "type"
  | Theorem => "theorem"
  | Use => "use"
  | Test => "test"
  | Statement => "statement"
  | Result => "result"
  };

let rec show = (rows: t): string =>
  List.map(
    rows,
    ~f=e => {
      let name = kind(e.kind);
      let label = String.equal(e.label, name) ? "" : " " ++ e.label;
      let below =
        List.is_empty(e.children) ? "" : " [" ++ show(e.children) ++ "]";
      (Poly.equal(e.kind, Use) ? e.label : name ++ label) ++ below;
    },
  )
  |> String.concat(~sep=", ");

let of_text = src => build(create(), CorpusUtil.seg_of(src));
let of_exp = e =>
  ExpToSegment.exp_to_segment(
    ~settings=ExpToSegment.Settings.editable(~inline=true),
    e,
  );
