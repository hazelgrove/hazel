open IdTagged;
include Grammar.Factory({
  type t = IdTag.internal;
  let default_value = IdTag.Internal.temp;
});
