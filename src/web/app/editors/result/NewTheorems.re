open Util;
open Language;
open Poly;

/* The theorems of a cell, each with its proof's status. The theorems and
 * their proof map come from the last completed evaluation. */

/* This file follows conventions in [docs/ui-architecture.md] */

module Model = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type theorem = {
    name: string,
    /* The proof as written; a hole when there is none. */
    proof: Proof.t,
  };

  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = {
    /* In program order. */
    thms: list(Id.t),
    thm_map: Id.Map.t(theorem),
    /* The cell's ProofMap, shared by all its theorems. */
    proof_map: ProofMap.t,
  };

  let init = {
    thms: [],
    thm_map: Id.Map.empty,
    proof_map: ProofMap.empty,
  };

  let theorems = (model: t): list((Id.t, theorem)) =>
    List.filter_map(
      ~f=
        id =>
          Id.Map.find_opt(id, model.thm_map) |> Option.map(~f=t => (id, t)),
      model.thms,
    );

  let get_score = (model: t): option((float, float)) => {
    let thms = theorems(model);
    /* Only a proof with nothing unproven scores. */
    let proven =
      List.filter(
        ~f=
          ((_, thm)) =>
            Obligations.Status.of_proof(model.proof_map, thm.proof) == Proven,
        thms,
      );
    Some((
      float_of_int(List.length(proven)),
      float_of_int(List.length(thms)),
    ));
  };
};

module Update = {
  let calculate =
      /* The cell's current statics. */
      (
        ~statics: Calc.t(Haz3lcore.CachedStatics.t),
        ~dynamics: Calc.t(option(Dynamics.t)),
        model: Model.t,
      )
      : Model.t =>
    switch (statics, dynamics) {
    | (OldValue(_), OldValue(_)) => model
    | (NewValue(_), _)
    | (_, NewValue(_)) =>
      switch (Calc.get_value(dynamics)) {
      | None => Model.init
      | Some(dynamics) =>
        let info_map = Calc.get_value(statics).info_map;
        let theorem = ((id, name, _, _)) => {
          let proof =
            switch (
              Statics.Map.lookup_exp(id, info_map)
              |> Option.map(~f=(info: Info.exp) =>
                   Exp.term_of(info.user_term)
                 )
            ) {
            | Some(Theorem(_, _, proof, _)) => proof
            | _ => Proof.fresh(EmptyHole)
            };
          (
            id,
            Model.{
              name,
              proof,
            },
          );
        };
        let theorems = List.rev_map(~f=theorem, dynamics.theorems);
        {
          thms: List.map(~f=fst, theorems),
          thm_map: Id.Map.of_list(theorems),
          proof_map: dynamics.proof_map,
        };
      }
    };
};

module View = {
  open WebUtil;

  let view = (model: Model.t) => {
    let theorem = ((id, {name, proof}: Model.theorem)) => {
      let status = Obligations.Status.of_proof(model.proof_map, proof);
      Node.div(
        ~attrs=[
          Attr.id("theorem-" ++ Id.to_string(id)),
          Attr.classes(["theorem"]),
        ],
        [
          div_c(
            "theorem-header",
            [
              Node.strong([Node.text("Proof of theorem ")]),
              Node.text(name),
              Node.div(
                ~attrs=[
                  Attr.classes([
                    "theorem-status",
                    Obligations.Status.class_(status),
                  ]),
                ],
                [Node.text(Obligations.Status.label(status))],
              ),
            ],
          ),
        ],
      );
    };
    List.map(~f=theorem, Model.theorems(model));
  };
};
