type underline = {
  row: int,
  left: int,
  right: int,
};
type span = (float, float);
type drawn = {
  lane: int,
  mark: float,
  gap: span,
};
type t = Id.Map.t(drawn);
let mark_cols: float;
let step: float;
let underline_of:
  (~rows: Measured.Rows.t, (Measured.Point.t, Measured.Point.t)) => underline;
let meet: (underline, underline) => bool;
let place:
  (~row_lines: list(underline)=?, list((Id.t, underline))) =>
  list((Id.t, underline, int));
let join_rows: list(underline) => list(underline);
let placed:
  (~marked: list(Id.t), Refractors.RefractorList.t, TermData.t, Measured.t) =>
  list((Id.t, underline, int));
let lanes: (~count: Id.t => int, list((Id.t, underline, int))) => t;
let alone: (underline, int) => drawn;
let solid: (underline, span) => list(span);
let reserve:
  (Id.Map.t(int), list((Id.t, underline, int))) => Id.Map.t(int);
type short_row = {
  id: Id.t,
  row: int,
  height: float,
};
let short_rows:
  (
    ~drawers: Id.Map.t(int),
    ~rows: Id.Map.t(int),
    list((Id.t, underline, int)),
    TermData.t,
    Measured.t
  ) =>
  list(short_row);
