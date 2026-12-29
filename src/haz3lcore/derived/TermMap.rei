include (module type of {
  include Id.Map;
});
type t = Id.Map.t(Language.Any.t);
