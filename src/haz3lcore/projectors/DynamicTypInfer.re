open Language;

/* Infer a type from a single sample value by running statics on it.
   Uses the provided context so user-defined types are visible, but with
   use_mode cleared: a sample is an already-elaborated value, and leaving the
   source's mode set re-runs Operators.replace_literal over it, so an Int
   sample inside `use Nat` would be reported as Nat. */
let type_of_sample = (~ctx: Ctx.t, sample: Sample.t): option(Ty.t) => {
  let ctx = Ctx.set_use_mode(ctx, None);
  let (info_map, _elab) = Statics.mk(CoreSettings.on, ctx, sample.value);
  IdTagged.rep_id(sample.value)
  |> Statics.Map.lookup(_, info_map)
  |> Option.bind(
       ~f=
         fun
         | Info.InfoExp(e) => Some(e.ty)
         | _ => None,
     );
};

let dynamic_typ_of_samples =
    (~ctx: Ctx.t, samples: list(Sample.t)): option(Ty.t) =>
  switch (samples) {
  /* Nothing was observed. Meeting no types would report Unknown, which reads
     as runtime having found the type to be `?`. */
  | [] => None
  | _ =>
    Option.bind(
      List.map(~f=type_of_sample(~ctx), samples) |> Util.OptUtil.sequence,
      ~f=Ty.meet_all(~empty=Ty.fresh(Unknown(Internal)), ctx),
    )
  };

type typ_to_seg_with_diff_ids =
  (~ctx: Ctx.t, ~against: Ty.t, Ty.t) => (Base.segment, Id.Set.t);

let segment_and_dynamic_ids =
    (
      ~typ_to_seg_with_diff_ids: typ_to_seg_with_diff_ids,
      ~ctx: Ctx.t,
      ~static_typ: Ty.t,
      ~dynamic_typ: Ty.t,
    )
    : (Base.segment, Id.Set.t) =>
  /* Statics builds types with Ty.temp, so every node shares the Id.invalid
     sentinel. Distinct ids are a precondition of naming printed tokens, so
     they are minted here, where the type becomes something to print. */
  typ_to_seg_with_diff_ids(
    ~ctx,
    ~against=static_typ,
    Ty.replace_temp(dynamic_typ),
  );
