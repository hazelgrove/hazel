let watch_width: (~report: int => unit) => unit;
let update:
  (
    ~row_height: float,
    ~known: Util.Id.Map.t(int),
    ~report: Util.Id.Map.t(int) => unit,
    ~reveal: option(unit => unit)
  ) =>
  unit;
