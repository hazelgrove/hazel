[@deriving (show({ with_path: false }), sexp, yojson)]
type t =
  | Pass
  | Fail
  | Indet
  | Timeout;

let to_string = show;

let join: (t, t) => t = (a, b) =>
  switch (a, b) {
  | (Fail, Pass | Indet | Timeout | Fail)
  | (Pass | Indet | Timeout, Fail) => Fail
  | (Timeout, Pass | Indet | Timeout)
  | (Pass | Indet, Timeout) => Timeout
  | (Indet, Pass | Indet)
  | (Pass, Indet) => Indet
  | (Pass, Pass) => Pass
  };

let join_all: list(t) => t = List.fold_left(~f=join, ~init=Pass);
