let meet_of: (Mark.meet_type, Typ.t) => Typ.t;
let unknown_internal: unit => Typ.t;
/** Why a [NoMeet] mark was raised: its elements [Disagree] with each other,
    or the whole term is a [Misfit] for the expectation, which wanted another
    shape. */
type no_meet_reason =
  | Disagree
  | Misfit(Typ.t);
let no_meet_reason:
  (Ctx.t, ~ana: Typ.t, Mark.meet_type) => no_meet_reason;
