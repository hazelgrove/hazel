open Util;

/* Representative typed terms whose type has a head, painted with it. */
let painted_terms =
    (m: StaticsBase.Map.t): Id.Map.t((Blocks.paint, Info.ancestors)) =>
  Id.Map.fold(m, ~init=Id.Map.empty, ~f=(~key as id, ~data as info, acc) =>
    switch (Info.typed_of(info)) {
    | Some((ty, ctx, ancestors)) when Id.equal(id, Info.id_of(info)) =>
      /* An expression is painted with its type refined by what its parent
         expects: a variable used as an Int is an Int block, not a `?` one. */
      let ty =
        switch (info) {
        | InfoExp(e) => StaticsBase.refined_by_ana(e)
        | _ => ty
        };
      switch (Typ.head_of(ctx, ty)) {
      | Some(head) =>
        Id.Map.set(acc, ~key=id, ~data=(Blocks.Type(head), ancestors))
      | None => acc
      };
    | _ => acc
    }
  );

let of_map = (m: StaticsBase.Map.t): list(Blocks.t) =>
  Blocks.nest(painted_terms(m));
