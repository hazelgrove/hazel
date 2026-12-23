module Failure: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | Info(string);
};
module Result: {
  include (module type of {
    include Util.Result;
  });
  type t('success) = Util.Result.t('success, Failure.t);
};
