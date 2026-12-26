open Util;
open Calc.Syntax;
open Language;
open Poly;

/* proofs step with proof rules on, every step kept */
let proof_core = (core: CoreSettings.t): CoreSettings.t => {
  ...core,
  evaluation: {
    ...core.evaluation,
    enable_proof: true,
    stepper_history: true,
  },
};

module Model = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type theorem = {
    name: string,
    ctx: Calc.saved(Ctx.t),
    env: Calc.saved(Environment.t(Exp.t)),
    sem_ctx: Calc.saved(SemanticCtx.t),
    goal_exp: Calc.saved(Exp.t),
    stepper_view: StepperView.Model.t,
  };

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type persistent_theorem = {stepper_view: StepperView.Model.persistent};

  let theorem_init = name => {
    name,
    ctx: Calc.Pending,
    env: Calc.Pending,
    sem_ctx: Calc.Pending,
    goal_exp: Calc.Pending,
    stepper_view: StepperView.Model.init,
  };

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    thm_map: Id.Map.t(theorem),
    thms: Calc.saved(list(Id.t)),
    /* a proof drawer's step the pointer last went to, as ProbeSteps.focus:
       its editors draw their selections and take the keys */
    [@default None]
    focus: option((int, StepperView.Focus.t)),
  };

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type persistent = {thm_map: Id.Map.t(persistent_theorem)};

  let init = {
    thm_map: Id.Map.empty,
    thms: Calc.Pending,
    focus: None,
  };

  let persist = (model: t): persistent => {
    thm_map:
      Id.Map.map(model.thm_map, ~f=(thm: theorem) =>
        { stepper_view: StepperView.Model.persist(thm.stepper_view) }
      ),
  };

  let unpersist = (p: persistent): t => {
    thm_map:
      Id.Map.map(p.thm_map, ~f=(p_thm: persistent_theorem): theorem =>
        {
          name: "?",
          ctx: Calc.Pending,
          env: Calc.Pending,
          sem_ctx: Calc.Pending,
          goal_exp: Calc.Pending,
          stepper_view: StepperView.Model.unpersist(p_thm.stepper_view),
        }
      ),
    thms: Calc.Pending,
    focus: None,
  };

  let get_score = (model: t): option((float, float)) => {
    open OptUtil.Syntax;
    let* thms = model.thms |> Calc.get_saved_opt;
    let total = float_of_int(List.length(thms));
    let correct =
      List.fold_left(
        ~f=
          (acc, id) =>
            acc
            +. (
              switch (Id.Map.find(model.thm_map, id)) {
              | Some(thm) =>
                StepperView.Model.get_validity(thm.stepper_view)
                == Some(true)
                  ? 1.0 : 0.0
              | None => 0.0
              }
            ),
        ~init=0.0,
        thms,
      );
    Some((correct, total));
  };
};

module Update = {
  open Updated;

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | TheoremUpdate(int, StepperView.Update.t)
    | TheoremFocus(option((int, StepperView.Focus.t)));

  let update = (~settings, action, model: Model.t): Updated.t(Model.t) => {
    let settings =
      Settings.Model.{
        ...settings,
        core: proof_core(settings.core),
      };
    switch (action) {
    | TheoremUpdate(n, action) =>
      let id_and_thm = {
        open OptUtil.Syntax;
        let* id = List.nth(model.thms |> Calc.get_saved([]), n);
        let* thm = Id.Map.find(model.thm_map, id);
        Some((id, thm));
      };
      switch (id_and_thm) {
      | Some((id, thm)) =>
        let* stepper_view =
          StepperView.Update.update(~settings, action, thm.stepper_view);
        let thm_map =
          Id.Map.set(
            model.thm_map,
            ~key=id,
            ~data={
              ...thm,
              stepper_view,
            },
          );
        Model.{
          ...model,
          thm_map,
        };
      | None => model |> Updated.raise_invalid_action
      };
    | TheoremFocus(focus) =>
      {
        ...model,
        focus,
      }
      |> Updated.return_quiet
    };
  };

  let calculate =
      (
        ~settings: Calc.t(CoreSettings.t),
        ~statics: Calc.t(Haz3lcore.CachedStatics.t),
        ~dynamics: Calc.t(option(Dynamics.t)),
        { thm_map, thms, focus }: Model.t,
      ) => {
    let settings =
      switch (settings) {
      | OldValue(s) => Calc.OldValue(proof_core(s))
      | NewValue(s) => Calc.NewValue(proof_core(s))
      };
    let thms =
      thms
      |> {
        let.calc dynamics = dynamics;
        let theorems =
          switch (dynamics) {
          | None => []
          | Some(d) => d.theorems
          };
        /* A theorem in a function is met at every call; it has one proof. */
        List.rev_map(~f=((id, _, _, _)) => id, theorems)
        |> List.stable_dedup(~compare=Id.compare);
      }
      |> Calc.old_if_same'(thms);

    // Calculate visible steppers
    let thm_map =
      dynamics
      |> Calc.get_value
      |> (
        fun
        | None => []
        | Some(x) => x.theorems
      )
      |> List.map(~f=((a, b, c, d)) => {
           let d' =
             ProofRule.exp_to_rule(
               d |> Substitution.in_exp(Environment.empty),
             );
           (a, b, c, d');
         })
      |> List.fold_left(
           ~f=
             (acc, (id, name, env', rule: ProofRule.t)) =>
               Id.Map.change(
                 acc,
                 id,
                 ~f=(opt: option(Model.theorem)) => {
                   let Model.{
                     name: _,
                     ctx,
                     env,
                     sem_ctx,
                     goal_exp,
                     stepper_view,
                   } =
                     Option.value(~default=Model.theorem_init("?"), opt);

                   let goal_exp =
                     Calc.set(
                       ~eq=Exp.fast_equal_with_annotations,
                       rule |> ProofRule.conclusion_exp,
                       goal_exp,
                     );

                   let ctx =
                     ctx
                     |> {
                       let.calc statics = statics;
                       statics.info_map
                       |> Statics.Map.ctx_of(id)
                       |> Option.value(~default=Ctx.empty)
                       |> List.fold_left(
                            ~f=Ctx.extend,
                            ~init=_,
                            rule.bindings |> List.rev,
                          );
                     };

                   let env = Calc.set(~eq=Environment.id_equal, env', env);

                   let sem_ctx =
                     sem_ctx
                     |> {
                       let.calc ctx = ctx
                       and.calc env = env;
                       SemanticCtx.of_ctx_and_env(ctx, env);
                     };

                   let stepper_view =
                     StepperView.Update.calculate(
                       ~settings,
                       ~ctx=sem_ctx,
                       ~ana=Calc.OldValue(Typ.fresh(Atom(Bool))),
                       goal_exp,
                       stepper_view,
                     );

                   Some({
                     name,
                     ctx: ctx |> Calc.save,
                     env: env |> Calc.save,
                     sem_ctx: sem_ctx |> Calc.save,
                     goal_exp: goal_exp |> Calc.save,
                     stepper_view,
                   });
                 },
               ),
           ~init=thm_map,
         );

    Model.{
      thm_map,
      thms: thms |> Calc.save,
      focus,
    };
  };
};

module Focus = {
  open Cursor;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = (int, StepperView.Focus.t);

  let get_cursor_info = (~inject, ~focus: t, model: Model.t) => {
    let id_and_thm = {
      open OptUtil.Syntax;
      let* id = List.nth(model.thms |> Calc.get_saved([]), focus |> fst);
      let* thm = Id.Map.find(model.thm_map, id);
      Some((id, thm));
    };
    switch (id_and_thm) {
    | Some((_id, thm)) =>
      let+ c =
        StepperView.Focus.get_cursor_info(
          ~inject=x => inject(Update.TheoremUpdate(focus |> fst, x)),
          ~focus=snd(focus),
          thm.stepper_view,
        );
      Update.TheoremUpdate(focus |> fst, c);
    | None => Cursor.empty
    };
  };
};

/* A line reserves the maximum of the heights deferred to its end.
   Put proofs that share it in one drawer, in evaluation order. The
   extra rows change row numbers but never which tiles share a line. */
type group = list((int, Id.t));
let groups = (~measured, model: Model.t) =>
  Calc.get_saved([], model.thms)
  |> List.filter_mapi(~f=(idx, id) =>
       Haz3lcore.Measured.find_opt_by_id(id, measured)
       |> Option.map(~f=(m: Haz3lcore.Measured.measurement) =>
            (m.last.row, (idx, id))
          )
     )
  |> List.group(~break=((r, _), (s, _)) => r != s)
  |> List.map(~f=g => (snd(List.hd_exn(g)) |> snd, List.map(g, ~f=snd)));

let rows =
    (~measured, ~settings: CoreSettings.t, model: Model.t): Id.Map.t(int) =>
  groups(~measured, model)
  |> List.fold(
       ~init=Id.Map.empty,
       ~f=(rows, (key, proofs)) => {
         let data =
           List.sum(
             (module Int),
             proofs,
             ~f=((_, id)) => {
               let thm = Id.Map.find_exn(model.thm_map, id);
               1
               + ProbeSteps.stepper_rows(
                   ~settings=proof_core(settings),
                   thm.stepper_view,
                 );
             },
           );
         Id.Map.set(rows, ~key, ~data);
       },
     );

module View = {
  open WebUtil;

  let proof_globals = (globals: Globals.t): Globals.t => {
    ...globals,
    settings: {
      ...globals.settings,
      core: proof_core(globals.settings.core),
    },
  };

  /* a theorem's stepper: a step taking focus goes to [take_focus] */
  let stepper = (~globals, ~take_focus, ~inject, ~selected, idx, stepper_view) =>
    StepperView.View.view(
      ~globals,
      ~signal=
        fun
        | MakeActive(f) => take_focus((idx, f))
        | HideStepper => Ui_effect.Ignore,
      ~inject=a => inject(Update.TheoremUpdate(idx, a)),
      ~selected=
        switch (selected) {
        | Some((idx', s)) when idx == idx' => Some(s)
        | _ => None
        },
      ~is_toplevel=false,
      stepper_view,
    );

  /* one theorem's proof, for its drawer: the steps drawer's title bar,
     and its focus kept in the model, as the steps drawer's is */
  let view_one =
      (
        ~globals: Globals.t,
        ~inject: Update.t => Ui_effect.t(unit),
        model: Model.t,
        (idx, id),
      )
      : option(Node.t) => {
    let globals = proof_globals(globals);
    switch (Id.Map.find(model.thm_map, id)) {
    | Some(thm) =>
      let proven =
        StepperView.Model.get_validity(thm.stepper_view) == Some(true);
      Some(
        div_c(
          "theorem",
          [
            ProbeSteps.bar(
              ~classes=["theorem-header"],
              ~label="Proof",
              ~name=thm.name,
              ~status=[
                Node.div(
                  ~attrs=[
                    Attr.classes([
                      "theorem-status",
                      proven ? "true" : "unknown",
                    ]),
                  ],
                  [Node.text(proven ? "proven" : "incomplete")],
                ),
              ],
              ~undo=
                Option.map(
                  ~f=a => inject(Update.TheoremUpdate(idx, a)),
                  StepperView.Update.undo(thm.stepper_view),
                ),
              [],
            ),
            ...stepper(
                 ~globals,
                 ~take_focus=f => inject(Update.TheoremFocus(Some(f))),
                 ~inject,
                 ~selected=model.focus,
                 idx,
                 thm.stepper_view,
               ),
          ],
        ),
      );
    | _ => None
    };
  };

  let view =
      (
        ~globals: Globals.t,
        ~take_focus: Focus.t => Ui_effect.t(unit),
        ~inject: Update.t => Ui_effect.t(unit),
        ~selected: option(Focus.t),
        model: Model.t,
      ) => {
    let globals = proof_globals(globals);
    switch (model.thms |> Calc.get_saved([])) {
    | [] => []
    | xs =>
      List.mapi(
        ~f=
          (idx, id) => {
            let Model.{ stepper_view, name, _ } =
              Id.Map.find_exn(model.thm_map, id);
            let status =
              switch (StepperView.Model.get_validity(stepper_view)) {
              | Some(true) =>
                Node.div(
                  ~attrs=[Attr.classes(["theorem-status", "true"])],
                  [Node.text("proven true")],
                )
              | Some(false)
              | None =>
                Node.div(
                  ~attrs=[Attr.classes(["theorem-status", "unknown"])],
                  [Node.text("incomplete")],
                )
              };
            let header =
              WebUtil.div_c(
                "theorem-header",
                [
                  Node.strong([Node.text("Proof of theorem ")]),
                  Node.text(name),
                  status,
                ],
              );
            div_c(
              "theorem",
              [
                header,
                ...stepper(
                     ~globals,
                     ~take_focus,
                     ~inject,
                     ~selected,
                     idx,
                     stepper_view,
                   ),
              ],
            );
          },
        xs,
      )
    };
  };
};
