open Language;

/* Infer a type from a single sample value by running statics on it.
   Uses the provided context so user-defined types are visible, but with
   use_mode cleared: a sample is an already-elaborated value, and leaving the
   source's mode set re-runs Operators.replace_literal over it, so an Int
   sample inside `use Nat` would be reported as Nat. */
let type_of_sample = (~ctx: Ctx.t, sample: Sample.t): option(Typ.t) => {
  let ctx = Ctx.set_use_mode(ctx, None);
  let (info_map, _elab) = Statics.mk(CoreSettings.on, ctx, sample.value);
  IdTagged.rep_id(sample.value)
  |> Statics.Map.lookup(_, info_map)
  |> Option.bind(
       ~f=
         fun
         | Info.InfoExp(e) => Some(e.elab_syn_ty)
         | _ => None,
     );
};

/* Keep the met type's identity stable across redraws while the samples and
   context are unchanged, so TypeOutlineView's fold state survives redraws. */
let inferred:
  Util.PhysMemo.t(list(Sample.t), Util.PhysMemo.t(Ctx.t, option(Typ.t))) =
  Util.PhysMemo.create();

let dynamic_typ_of_samples =
    (~ctx: Ctx.t, samples: list(Sample.t)): option(Typ.t) =>
  switch (samples) {
  /* Nothing was observed. Meeting no types would report Unknown, which reads
     as runtime having found the type to be `?`. */
  | [] => None
  | [_, ..._] =>
    let by_ctx =
      Util.PhysMemo.find_or_add(
        inferred,
        samples,
        ~compute=Util.PhysMemo.create,
      );
    Util.PhysMemo.find_or_add(by_ctx, ctx, ~compute=() =>
      Option.bind(
        List.map(~f=type_of_sample(~ctx), samples) |> Option.all,
        ~f=Typ.meet_all(~empty=Typ.fresh(Unknown(Internal)), ctx),
      )
    );
  };
