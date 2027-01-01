[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type step_kind =
  | InvalidStep
  | VarLookup
  | Seq
  | LetBind(list(string))
  | TheoremBind(list(string))
  | WrapClosure
  | FixUnwrap(list(string))
  | FixClosure
  | UpdateTest
  | TypFunAp(list(string))
  | FunAp(list(string))
  | DeferredAp
  | AscriptionAp
  | BuiltinWrap
  | BuiltinAp(string)
  | UnOp(Operators.op_un)
  | BinOp(Operators.op_bin)
  | MarkIncomparable
  | Dot
  | Conditional(bool)
  | Projection
  | TupleExtension
  | ListCons
  | ListConcat
  | CaseApply(list(string))
  | CompleteClosure
  | CompleteFilter
  | Ascription
  | RemoveTypeAlias
  | RemoveUse
  | RemoveParens
  | RemoveExplicitNonlabel
  | ModuleBind(list(string))
  | ModuleDiscardExp;
[@deriving (show({ with_path: false }), sexp, yojson)]
type again =
  | Nothing
  | Redex
  | Redex_and_operands;
[@deriving (show({ with_path: false }), sexp, yojson)]
type provenance =
  | Proper
  | Administrative(again);
let provenance_of_kind: step_kind => provenance;
let stays_in_place: step_kind => bool;
let pushed_ascription: (step_kind, DHExp.t) => option(Typ.t);
type rule =
  | Step({
      expr: DHExp.t,
      side_effects: list(EvaluatorState.effect),
      kind: step_kind,
      is_value: bool,
      /* The id the stepper anchors this step on, when it isn't the redex's:
         a module item's binding rewrites the whole module. */
      at: option(Id.t),
    })
  /* A module's item is done, in `Environment mode: [rest] is the module of the
     items after it, still to be evaluated, and [items] go in front of what that
     becomes (Substitution.with_items_in_front). No later step goes through them again,
     so a module runs in time linear in its members. */
  | ModuleStep({
      items: list(Mod.t),
      rest: DHExp.t,
      side_effects: list(EvaluatorState.effect),
      kind: step_kind,
    })
  | Constructor
  | Indet
  | Value;
let (let-unboxed): (Unboxing.unboxed('a), 'a => rule) => rule;
let (let-unbox): ((Unboxing.unbox_request('a), DHExp.t), 'a => rule) => rule;
module type EV_MODE = {
  type result;
  type inner_result;
  type requirement('a);
  type requirements('a, 'b);
  let req_final:
    (DHExp.t => inner_result, EvalCtx.t => EvalCtx.t, DHExp.t) =>
    requirement(DHExp.t);
  let req_all_final:
    (
      DHExp.t => inner_result,
      (EvalCtx.t, (list(DHExp.t), list(DHExp.t))) => EvalCtx.t,
      list(DHExp.t)
    ) =>
    requirement(list(DHExp.t));
  let (let.): (requirements('a, DHExp.t), 'a => rule) => result;
  let (and.):
    (requirements('a, 'c => 'b), requirement('c)) =>
    requirements(('a, 'c), 'b);
  let otherwise: (Environment.t(Exp.t), 'a) => requirements(unit, 'a);
};
module Transition:
  (EV: EV_MODE) =>
   {
    let wrap_closure_when_done:
      (
        ~in_closure: option(unit => unit),
        Grammar.exp_t(IdTagged.IdTag.t),
        Environment.t(Grammar.exp_t(IdTagged.IdTag.t)),
        rule
      ) =>
      rule;
    let get_fn_name_from_expr: DHExp.t => option(string);
    let get_fn_def_id_from_expr: DHExp.t => option(Util.Id.t);
    let drv_transition:
      (Environment.t(DHExp.t), IdTagged.FreshGrammar.Exp.t) =>
      IdTagged.FreshGrammar.Exp.t;
    let transition:
      (
        (~in_closure: unit => unit=?, Environment.t(Exp.t), DHExp.t) =>
        EV.inner_result,
        ~mode: [
          | `Environment
          | `Substitution
        ],
        ~targets: Sample.targets=?,
        ~in_closure: unit => unit=?,
        Environment.t(Exp.t),
        DHExp.t
      ) =>
      EV.result;
  };
let should_hide_step_kind:
  (~settings: CoreSettings.Evaluation.t, step_kind) => bool;
/* A step's label, the names it binds, to be shown after it, whether they fit in
   the line, and what stands above them if they do not. */
type justification = {
  label: string,
  names: list(string),
  names_fit: bool,
  heading: string,
};
let stepper_justification: step_kind => justification;
