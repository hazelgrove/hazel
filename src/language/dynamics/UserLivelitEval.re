open Util;

/* A livelit defined in the program, `let ^name = def` (UserLivelit), runs
   in the editor by its members, as in PLDI 2021, Sec. 3.2: a new use
   starts from the model `init` answers, a use's box draws the HTML
   `view(model)` answers, and an action from the box makes the model
   `update(model)(action)` answers, which the editor writes into the
   program in place of the old one, as it does for a built-in livelit.

   The members are evaluated here, under the builtins alone, as the HTML
   projector evaluates a msg. The editor has def elaborated (in the
   livelit's context entry), not def's value: a use is drawn from the
   statics, before or without a run of the program. So a definition that
   uses a variable bound outside it can't be run here, and says so.

   Until splices, a command has only Pure (BuiltinsADT.LivelitCmd), so
   running one is reading its answer.

   After livelits-mvp-core2's LivelitProj (user_view, event_inject), by
   Matthew Hammer with parts by Andrew Blinn, without its splices, foreign
   data, jit and optimistic redraws. */

module F = IdTagged.FreshGrammar;

let evaluate = (e: Exp.t): result(Exp.t, string) =>
  try(Ok(fst(Evaluator.evaluate(~env=Builtins.env_init, e)))) {
  | exn => Error(Exn.to_string(exn))
  };

/* The variables def uses that neither it nor the builtins bind. */
let bound_outside = (def: Exp.t): list(Var.t) =>
  Exp.free_vars(def)
  |> List.filter(~f=x =>
       Option.is_none(Environment.lookup(Builtins.env_init, x))
     );

/* What a command answers: Pure(x) answers x. */
let answer = (~member: string, cmd: Exp.t): result(Exp.t, string) =>
  switch (
    Unboxing.unbox(SumWithArg("Pure"), DHExp.strip_value_wrappers(cmd))
  ) {
  | Matches(x) => Ok(DHExp.strip_value_wrappers(x))
  | IndetMatch
  | DoesNotMatch => Error("Expected " ++ member ++ " to answer Pure(...)")
  };

/* def.member applied to args, run. */
let run =
    (~member: string, def: Exp.t, args: list(Exp.t)): result(Exp.t, string) =>
  switch (bound_outside(def)) {
  | [] =>
    let call =
      List.fold(
        args, ~init=F.Exp.dot(def, F.Label.label(member)), ~f=(f, arg) =>
        F.Exp.ap(Operators.Forward, f, arg)
      );
    Result.bind(evaluate(call), ~f=answer(~member));
  | [x, ..._] =>
    Error(
      "Variable "
      ++ x
      ++ " is bound outside the livelit's definition, which the editor runs alone",
    )
  };

let init = (def: Exp.t): result(Exp.t, string) =>
  run(~member="init", def, []);

let view = (def: Exp.t, model: Exp.t): result(Exp.t, string) =>
  run(~member="view", def, [model]);

let update = (def: Exp.t, model: Exp.t, action: Exp.t): result(Exp.t, string) =>
  run(~member="update", def, [model, action]);
