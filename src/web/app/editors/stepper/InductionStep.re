open Util;
open Language;
open Haz3lcore;
open StepInterface;
open Calc.Syntax;

/* Types are defined outside the functor to make it
   easier to use them in other files. */

[@deriving (show({ with_path: false }), sexp, yojson)]
type model'('stepper) = {
  // Updated
  scrut: CodeEditable.Model.t,
  cases: list(InductionCase.model'('stepper)),
  // Calculated
  elab_scrut_raw: Calc.saved(Exp.t),
  elab_scrut_sub: Calc.saved(Exp.t),
  scrut_ty: Calc.saved(Typ.t),
  scrut_co_ctx: Calc.saved(CoCtx.t),
  result: Calc.saved(Exp.t),
  join_exp: Calc.saved(Exp.t),
  is_exhaustive: Calc.saved(bool),
  validity: Calc.saved(option(bool)),
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type persistent'('stepper) = {
  scrut: CodeEditable.Model.persistent,
  cases: list(InductionCase.persistent'('stepper)),
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type action'('step) =
  | ScrutUpdate(CodeEditable.Update.t)
  | CaseUpdate(int, InductionCase.action'('step))
  | AddCase
  | RemoveCase(int);

[@deriving (show({ with_path: false }), sexp, yojson)]
type focus'('step) =
  | Scrut(CodeEditable.Selection.t)
  | Case(int, InductionCase.focus'('step));

let init = (~exp: option(Exp.t)=?, ()) => {
  let scrut =
    switch (exp) {
    | Some(e) =>
      CodeEditable.Model.mk(
        Editor.Model.mk(
          Zipper.unzip(
            ExpToSegment.exp_to_segment(
              ~ctx=ExpToSegment.in_scope_everywhere,
              ~settings=ExpToSegment.Settings.editable(~inline=true),
              e,
            )
            |> ExpToSegment.with_operand_holes,
          ),
          ~root=Exp,
        ),
      )
    | None =>
      CodeEditable.Model.mk(Editor.Model.mk(Zipper.init(), ~root=Exp))
    };
  {
    scrut,
    cases: [],
    elab_scrut_raw: Calc.Pending,
    elab_scrut_sub: Calc.Pending,
    scrut_ty: Calc.Pending,
    scrut_co_ctx: Calc.Pending,
    result: Calc.Pending,
    join_exp: Calc.Pending,
    is_exhaustive: Calc.Pending,
    validity: Calc.Pending,
  };
};

/* The methods in this file, like the other step files, are
   parameterized by a Stepper module that implements the
   stepper interface. This allows us to use steppers inside
   steps inside steppers. The lines below can be copied as
   boilerplate to other steps.*/
module F =
       (Stepper: STEPPER)

         : (
           STEP with
             type model = model'(Stepper.model) and
             type persistent = persistent'(Stepper.persistent) and
             type action = action'(Stepper.action) and
             type focus = focus'(Stepper.focus)
       ) => {
  module InductionCase = InductionCase.F(Stepper);

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type model = model'(Stepper.model);
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type persistent = persistent'(Stepper.persistent);
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type action = action'(Stepper.action);
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type focus = focus'(Stepper.focus);

  let persist = (model: model) => {
    {
      scrut: CodeEditable.Model.persist(model.scrut),
      cases: List.map(~f=InductionCase.persist, model.cases),
    };
  };

  let unpersist = (p: persistent) => {
    {
      scrut: CodeEditable.Model.unpersist(p.scrut),
      cases: List.map(~f=InductionCase.unpersist, p.cases),
      elab_scrut_raw: Calc.Pending,
      elab_scrut_sub: Calc.Pending,
      scrut_ty: Calc.Pending,
      scrut_co_ctx: Calc.Pending,
      result: Calc.Pending,
      join_exp: Calc.Pending,
      is_exhaustive: Calc.Pending,
      validity: Calc.Pending,
    };
  };

  let drop_caches = (model: model): model => {
    scrut: CodeEditable.Model.drop_caches(model.scrut),
    cases: List.map(~f=InductionCase.drop_caches, model.cases),
    elab_scrut_raw: Calc.Pending,
    elab_scrut_sub: Calc.Pending,
    scrut_ty: Calc.Pending,
    scrut_co_ctx: Calc.Pending,
    result: Calc.Pending,
    join_exp: Calc.Pending,
    is_exhaustive: Calc.Pending,
    validity: Calc.Pending,
  };

  let update = (~settings: Settings.t, action: action, model: model) => {
    Updated.(
      switch (action) {
      | ScrutUpdate(a) =>
        let* new_scrut =
          CodeEditable.Update.update(~settings, a, model.scrut);
        {
          ...model,
          scrut: new_scrut,
        };
      | CaseUpdate(i, a) =>
        switch (List.nth(model.cases, i)) {
        | Some(case) =>
          let* new_case = InductionCase.update(~settings, a, case);
          {
            ...model,
            cases: ListUtil.put_nth(i, new_case, model.cases),
          };
        | None => model |> raise_invalid_action
        }
      | AddCase =>
        let new_case = InductionCase.init;
        {
          ...model,
          cases: model.cases @ [new_case],
        }
        |> return;
      | RemoveCase(i) =>
        switch (ListUtil.remove_nth(i, model.cases)) {
        | Some(new_cases) =>
          {
            ...model,
            cases: new_cases,
            /* The cases that are left have not changed, so nothing else would
               ask for these again. */
            is_exhaustive: Calc.Pending,
            validity: Calc.Pending,
          }
          |> return
        | None => model |> raise_invalid_action
        }
      }
    );
  };

  let calculate =
      (
        ~settings: Calc.t(CoreSettings.t),
        ~hidden: Calc.saved(bool),
        ~exp: Calc.t(Exp.t),
        ~ctx: Calc.t(SemanticCtx.t),
        ~editor as _,
        ~info_map,
        ~ana: Calc.t(Typ.t),
        model: model,
      ) => {
    let {
      scrut,
      cases,
      elab_scrut_raw,
      elab_scrut_sub,
      scrut_ty,
      scrut_co_ctx,
      result: _,
      join_exp,
      is_exhaustive,
      validity,
    }: model = model;
    let scrut =
      CodeEditable.Update.calculate(
        ~settings=Calc.get_value(settings),
        ~ctx=Calc.get_value(ctx) |> SemanticCtx.ctx_for_new_term,
        ~dynamics=Dynamics.Map.empty,
        ~is_edited=true,
        ~stitch=Fn.id,
        ~is_dynamic_term=true,
        scrut,
      );
    let elab_scrut_raw =
      Calc.set(
        ~eq=Exp.fast_equal_with_annotations,
        CodeEditable.Model.get_statics(scrut).elaborated,
        elab_scrut_raw,
      );
    let elab_scrut_sub =
      elab_scrut_sub
      |> {
        let.calc raw = elab_scrut_raw
        and.calc sem_ctx = ctx;
        let env = SemanticCtx.get_env(sem_ctx);
        Substitution.in_exp(env, raw);
      };
    let scrut_statics = CodeEditable.Model.get_statics(scrut);
    let scrut_rep_id = Exp.rep_id(scrut_statics.elaborated);
    let scrut_ty = {
      let self_ty =
        switch (Statics.Map.ty_of(scrut_rep_id, scrut_statics.info_map)) {
        | Some(ty) => ty
        | None =>
          raise(Failure("Missing type info for induction step scrutinee"))
        };
      Calc.set(~eq=Typ.fast_equal_with_annotations, self_ty, scrut_ty);
    };
    let scrut_co_ctx = {
      let self_co_ctx =
        switch (Statics.Map.lookup_exp(scrut_rep_id, scrut_statics.info_map)) {
        | Some({ co_ctx, _ }) => co_ctx
        | None => CoCtx.empty
        };
      Calc.set(self_co_ctx, scrut_co_ctx);
    };
    let (cases, pattern_infos, validities) =
      List.map(
        ~f=
          InductionCase.calculate(
            ~settings,
            ~scrut_ty,
            ~scrut_co_ctx,
            ~elab_scrut=elab_scrut_sub,
            ~ctx,
            ~info_map,
            ~exp,
            ~ana,
          ),
        cases,
      )
      |> List.unzip3;

    let new_join_exp =
      List.fold_left(
        ~f=
          (acc, case: InductionCase.model) =>
            switch (acc, case.last_exp) {
            | (None, Calc.Pending) => None
            | (None, Calc.Calculated(last_exp)) => Some(last_exp)
            | (Some(acc), Calc.Pending) => Some(acc)
            | (Some(acc), Calc.Calculated(last_exp))
                when Exp.fast_equal_ignoring_list_types(acc, last_exp) =>
              Some(acc)
            | (Some(_), Calc.Calculated(_)) => Some(Exp.fresh(EmptyHole))
            },
        ~init=None,
        cases,
      );
    let join_exp =
      Calc.set(
        ~eq=Exp.fast_equal_with_annotations,
        new_join_exp |> Option.value(~default=Exp.fresh(EmptyHole)),
        join_exp,
      );

    let is_exhaustive =
      is_exhaustive
      |> {
        let.calc pattern_infos = Calc.combine_list(pattern_infos)
        and.calc ctx = ctx
        and.calc scrut_ty = scrut_ty;
        /* as the patterns were read (InductionCase), a `3` as a Float too */
        let ctx = SemanticCtx.ctx_for_new_term(ctx);
        Poly.equal(
          Statics.check_coverage(
            ~ctx,
            Typ.normalize(ctx, scrut_ty),
            List.filter_opt(pattern_infos),
          ).
            exhaustiveness,
          Exhaustive,
        );
      };

    let validity =
      validity
      |> {
        let.calc validities = Calc.combine_list(validities)
        and.calc is_exhaustive = is_exhaustive;
        List.fold_left(
          ~f=
            (v1, v2) =>
              switch (v1, v2) {
              | (Some(true), Some(true)) => Some(true)
              | (Some(false), Some(false)) => Some(false)
              | (_, _) => None
              },
          ~init=is_exhaustive ? Some(true) : None,
          validities,
        );
      };

    let result = exp |> Calc.save;

    Some((
      {
        scrut,
        cases,
        elab_scrut_raw: elab_scrut_raw |> Calc.save,
        elab_scrut_sub: elab_scrut_sub |> Calc.save,
        scrut_ty: scrut_ty |> Calc.save,
        scrut_co_ctx: scrut_co_ctx |> Calc.save,
        result,
        join_exp: join_exp |> Calc.save,
        is_exhaustive: is_exhaustive |> Calc.save,
        validity: validity |> Calc.save,
      },
      hidden |> Calc.set(false),
      Some(Calc.OldValue(Exp.fresh(Atom(Bool(true))))),
      validity,
    ));
  };

  let get_cursor_info = (~inject, ~focus: focus, model: model) =>
    Cursor.(
      switch (focus) {
      | Scrut(a) =>
        let+ ci =
          CodeEditable.Selection.get_cursor_info(
            ~inject=a => inject(ScrutUpdate(a)),
            ~selection=a,
            model.scrut,
          );
        ScrutUpdate(ci);
      | Case(i, a) =>
        switch (List.nth(model.cases, i)) {
        | Some(case) =>
          let+ ci =
            InductionCase.get_cursor_info(
              ~inject=x => inject(CaseUpdate(i, x)),
              ~focus=a,
              case,
            );
          CaseUpdate(i, ci);
        | None => Cursor.empty
        }
      }
    );

  let view_justification =
      (
        ~globals as _: Globals.t,
        ~focus as _: option(focus),
        ~inject as _: action => Ui_effect.t(unit),
        ~take_focus as _: focus => Ui_effect.t(unit),
        ~hide_stepper as _: Ui_effect.t(unit),
        ~undo as _: option(Ui_effect.t(unit)),
        ~is_toplevel as _: bool,
        _: model,
      ) =>
    WebUtil.Node.text("Induction");

  let view_content =
      (
        ~globals: Globals.t,
        ~focus: option(focus),
        ~inject: action => Ui_effect.t(unit),
        ~take_focus: focus => Ui_effect.t(unit),
        ~hide_stepper: Ui_effect.t(unit),
        ~undo as _: option(Ui_effect.t(unit)),
        ~is_toplevel as _: bool,
        model: model,
      ) => {
    let scrut_editor =
      CodeEditable.View.view(
        ~globals,
        ~shown=false,
        ~signal=
          fun
          | MakeActive => take_focus(Scrut()),
        ~edit_mode=
          EditMode.Editable({
            inject: x => inject(ScrutUpdate(x)),
            escape: _ => Ui_effect.Ignore,
            take_focus: _ => Ui_effect.Ignore,
            focus:
              switch (focus) {
              | Some(Scrut(_)) => Some()
              | Some(_)
              | None => None
              },
          }),
        ~lines=false,
        ~dynamics=Dynamics.Map.empty,
        model.scrut,
      );

    let add_case_button =
      Widgets.button(
        WebUtil.Node.text("Case ..."),
        ~tooltip="Add case",
        ~clss=["subtle-button", "add-case-button"],
        _ =>
        inject(AddCase)
      );

    let cases =
      List.mapi(
        ~f=
          (i, case) =>
            InductionCase.view(
              ~globals,
              ~inject=x => inject(CaseUpdate(i, x)),
              ~take_focus=x => take_focus(Case(i, x)),
              ~remove_case=inject(RemoveCase(i)),
              ~hide_stepper,
              ~focus=
                switch (focus) {
                | Some(Case(j, s)) when i == j => Some(s)
                | Some(_)
                | None => None
                },
              case,
            ),
        model.cases,
      );

    [
      WebUtil.div_c(
        "induction-scrut",
        [
          WebUtil.Node.text("Induction on: "),
          WebUtil.div_c("inline-editor-wrapper", [scrut_editor]),
        ],
      ),
    ]
    @ cases
    @ [add_case_button]
    @ [
      model.is_exhaustive |> Calc.get_saved_exc(~print="exhaustive")
        ? WebUtil.Node.text("exhaustive") : WebUtil.Node.text("inexhaustive"),
    ];
  };
};
