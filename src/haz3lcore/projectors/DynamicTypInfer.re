open Language;

/* A separate expression, not part of the checked editor program. */
let standalone_type = (~ctx, term: Exp.t) => {
  let (info_map, _) = Statics.mk(CoreSettings.on, ctx, term);
  Statics.Map.lookup_exp(Exp.rep_id(term), info_map)
  |> Option.map(~f=(info: Info.exp) => info.elab_syn_ty);
};

/* Infer a type from a single sample value by running statics on it.
   Uses the provided context so user-defined types are visible, but with
   use_mode cleared: a sample is an already-elaborated value, and leaving the
   source's mode set re-runs Operators.replace_literal over it, so an Int
   sample inside `use Nat` would be reported as Nat. */
let type_of_sample = (~ctx: Ctx.t, sample: Sample.t): option(Typ.t) => {
  let ctx = Ctx.set_use_mode(ctx, None);
  standalone_type(~ctx, sample.value);
};

let dynamic_typ_of_samples =
    (~ctx: Ctx.t, samples: list(Sample.t)): option(Typ.t) =>
  switch (samples) {
  /* Nothing was observed. Meeting no types would report Unknown, which reads
     as runtime having found the type to be `?`. */
  | [] => None
  | _ =>
    Option.bind(
      List.map(~f=type_of_sample(~ctx), samples) |> Option.all,
      ~f=Typ.meet_all(~empty=Typ.fresh(Unknown(Internal)), ctx),
    )
  };

type typ_to_seg_with_diff_ids =
  (~ctx: Ctx.t, ~against: Typ.t, Typ.t) => (Base.segment, Id.Set.t);

let segment_and_dynamic_ids =
    (
      ~typ_to_seg_with_diff_ids: typ_to_seg_with_diff_ids,
      ~ctx: Ctx.t,
      ~static_typ: Typ.t,
      ~dynamic_typ: Typ.t,
    )
    : (Base.segment, Id.Set.t) =>
  /* Statics builds types with Typ.temp, so every node shares the Id.invalid
     sentinel. Distinct ids are a precondition of naming printed tokens, so
     they are minted here, where the type becomes something to print. */
  typ_to_seg_with_diff_ids(
    ~ctx,
    ~against=static_typ,
    Typ.replace_temp(dynamic_typ),
  );
