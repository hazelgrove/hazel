[@deriving (show({ with_path: false }), sexp, yojson)]
type t =
  | Pass
  | Fail
  | Indet
  | Timeout;

let to_string: t => string =
  fun
  | Pass => "Pass"
  | Fail => "Fail"
  | Indet => "Indet"
  | Timeout => "Timeout";

let join: (t, t) => t = (a, b) =>
  switch (a, b) {
  | (Fail, _)
  | (_, Fail) => Fail
  | (Timeout, _)
  | (_, Timeout) => Timeout
  | (Indet, _)
  | (_, Indet) => Indet
  | (Pass, Pass) => Pass
  };

let join_all: list(t) => t = List.fold_left(~f=join, ~init=Pass);
