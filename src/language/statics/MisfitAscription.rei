/* Mark where the written type `ann` keeps an ascription from fitting `ana`:
   each label in it that is not expected, and the smallest part of it that
   holds whatever else does not fit, or the whole of it if that part has no
   info of its own. Says whether the ascription's error is marked in the type:
   if not, the ascription is marked instead. */
let mark:
  (Ctx.t, ~ann: Typ.t, ~ana: Typ.t, StaticsBase.Map.t) =>
  (bool, StaticsBase.Map.t);
