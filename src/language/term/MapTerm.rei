/* See MapTermIntf for the traversals a stage's terms get. */

module type S = MapTermIntf.S;

module Make:
  (S: Stage.S) =>

    S with
      type any = TermBase.Make(S).Any.t and
      type exp = TermBase.Make(S).Exp.t and
      type pat = TermBase.Make(S).Pat.t and
      type typ = TermBase.Make(S).Typ.t and
      type tpat = TermBase.Make(S).TPat.t and
      type rul = TermBase.Make(S).Rul.t and
      type mod_ = TermBase.Make(S).Mod.t and
      type sig_ = TermBase.Make(S).Sig.t and
      type mpat = TermBase.Make(S).MPat.t and
      type label = TermBase.Make(S).Label.t and
      type stepper_filter_kind = TermBase.Make(S).StepperFilterKind.t;

include
  S with
    type any = TermBase.Any.t and
    type exp = TermBase.Exp.t and
    type pat = TermBase.Pat.t and
    type typ = TermBase.Typ.t and
    type tpat = TermBase.TPat.t and
    type rul = TermBase.Rul.t and
    type mod_ = TermBase.Mod.t and
    type sig_ = TermBase.Sig.t and
    type mpat = TermBase.MPat.t and
    type label = TermBase.Label.t and
    type stepper_filter_kind = TermBase.StepperFilterKind.t;
