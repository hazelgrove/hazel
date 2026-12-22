let mk:
  (
    ~info_map: Language.Statics.Map.t,
    ~obligations: list(TypeObligations.t),
    ~armed: bool,
    Zipper.t
  ) =>
  DisplayFork.t;
