type positioned_insertion = {
  row: int,
  col: int,
  shape: option(Util.Direction.t),
  owned: bool,
  delimiters: list(CanonicalCompletion.delimiter_info),
};
let layout:
  (
    ~measured: Measured.t,
    ~col_width: float,
    ~caret_pos: option((int, int)),
    ~owned: list(CanonicalCompletion.insertion),
    ~seg: Segment.t,
    list(CanonicalCompletion.insertion)
  ) =>
  list((positioned_insertion, float));
