include (module type of {
  include Id.Map;
});
type t = Id.Map.t(Language.Any.t);
let set_all: (list(Id.t), Language.Any.t, t) => t;
