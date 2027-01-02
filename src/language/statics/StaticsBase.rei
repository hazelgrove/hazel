module Info = Info;
module Map: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = Id.Map.t(Info.t);
  let empty: Id.Map.t('c);
  let lookup: (Util.Id.Key.t, Id.Map.t('a)) => option('a);
  let add_info: (list(Id.t), Info.t, t) => t;
  /* Move a fragment into the first map. Failure at any site discards
     the move, so the caller can check the fragment in place. */
  let map_ctx:
    (
      ~parents: Info.ancestors => option(Info.ancestors)=?,
      Ctx.t => option(Ctx.t),
      t,
      t
    ) =>
    option(t);
  let add_missing_info: (list(Id.t), Info.t, t) => t;
  /* Changes what is recorded of the expression with this id, at all of its ids.
     What is recorded is of the expression as written, also where a rule has put
     something around it. Without an entry, as in a pass for the type only,
     `default` is changed and recorded, if it is given. */
  let update_exp: (~default: Info.exp=?, Id.t, Info.exp => Info.exp, t) => t;
  /* The Info of an expression in place of an earlier one, whose `program` is
     kept: that may have been changed since `info` was made. */
  let replace_exp: (Id.t, Info.exp, t) => t;
  let error_ids: t => list(Id.t);
  let warning_ids: t => list(Id.t);
  let refs_in: (t, Id.t) => Binding.s;
  let bound_in: (t, Id.t) => Binding.s;
  /* Where the name INFO refers to is bound: Info.get_binding_site, or for
     the label of a qualified type access `M.T`, the alias definition in
     the module, found through the map. */
  let binding_site_of: (t, Info.t) => option(Id.t);
  let ids_referencing_binding: (t, Id.t) => Id.Set.t;
  let var_highlight_ids: (t, Info.t) => list(Id.t);
  let parent_ci_of: (t, Id.t) => option(Info.t);
  let parent_term_of: (t, Id.t) => option(Any.t);
  let enclosing_let_of_binding:
    (~statics: t, ~binding_id: Id.t) => option(Id.t);
  let lookup_exp: (Id.t, t) => option(Info.exp);
  let lookup_pat: (Id.t, t) => option(Info.pat);
  let lookup_typ: (Id.t, t) => option(Info.typ);

  /* The kind recorded of this very type, not of another with its id: a type
     made from a written one, by reducing it or renaming in it, can keep its
     ids. */
  let kind_found: (Id.t => option(Info.typ), Typ.t) => option(TypKind.t);
  let kind_of: (t, Typ.t) => option(TypKind.t);
  let ty_of: (Id.t, t) => option(Typ.t);
  let ctx_of: (Id.t, t) => option(Ctx.t);
  let ancestors_of: (Id.t, t) => list(Id.t);
};
let set_marks_exp: (Map.t, Exp.t, list(Mark.t)) => Map.t;
let append_mark_exp: (Map.t, Exp.t, list(Mark.t)) => Map.t;
let set_marks_pat: (Map.t, Pat.t, list(Mark.t)) => Map.t;
let set_marks_label: (Map.t, Label.t, list(Mark.t)) => Map.t;
/* append_mark_exp for whichever sort `any` is; sorts without marks on their
   info are left alone */
let append_mark_any: (Map.t, Any.t, list(Mark.t)) => Map.t;
/* append_mark_exp for a type; None if it has no info of its own */
let append_mark_typ: (Map.t, Typ.t, list(Mark.t)) => option(Map.t);

let map_m:
  (('a, Map.t) => Core.Tuple2.t('b, Map.t), list('a), Map.t) =>
  Core.Tuple2.t(list('b), Map.t);
let map_m2:
  (('a, 'b, Map.t) => ('c, Map.t), list('a), list('b), Map.t) =>
  (list('c), Map.t);
let syn: Typ.t;
let fixed_typ: (Ctx.t, Typ.t, Typ.t) => Typ.t;
/* Whether two callees of type applications are the same type function, though
   possibly at other arguments */
let same_type_function: (Ctx.t, Typ.t, Typ.t) => bool;
let refined_where_consistent:
  (~only_conflicts: bool=?, Ctx.t, Typ.t, Typ.t) => Typ.t;
let binder_typ: (Ctx.t, Map.t, Typ.t, Pat.t) => Typ.t;
let refined_by_binder: (Ctx.t, Map.t, Typ.t, Pat.t) => Typ.t;
let refined_by_ana: Info.exp => Typ.t;
let meet_syn_types:
  (~joining: Typ.joining=?, Ctx.t, ~settled: Typ.t, list(Typ.t)) => Typ.t;
let patch_syn_tys_exp: (Map.t, Exp.t, Typ.t) => Map.t;
let should_emit_nomeet_mark: (Ctx.t, Typ.t, Typ.t) => bool;
/* Three things that follow from how a node's type (the last) fits what is
   expected of it (the one before): the type it settles on, its message, and
   its mark if it does not fit. [met] is the Typ.meet of the two, which statics
   finds once for all three. A `?` meets every type. */
let settled_typ: (~met: option(Typ.t), Typ.t, Typ.t) => Typ.t;
let syn_ana_ok_common:
  (~met: option(Typ.t), Typ.t, Typ.t) => Message.ok_common;
let expectation_mismatch_mark:
  (
    ~written_size: int=?,
    ~is_undecided: bool=?,
    ~met: option(Typ.t),
    Typ.t,
    Typ.t
  ) =>
  option(Mark.t);
let prepend_pat_mark: (Info.pat, Mark.t) => Info.pat;
let embedded_typ: (Ctx.t, Typ.t) => Typ.t;
/* Whether [holds] is true of a type, or of what a name in it stands for. */
let holds_of_definitions: (Ctx.t, ~holds: Typ.t => bool, Typ.t) => bool;

let put_exp: (Id.t, Info.exp, Map.t) => Map.t;
let record_program:
  (
    ~co_ctx: CoCtx.t=?,
    ~probe_targets: SubexpProbeTargets.t=?,
    list(Exp.t),
    Map.t
  ) =>
  Map.t;
/* Changes the elaboration of an expression that has its Info, and records what
   the program then has there: the way for a rule to change what a rule below
   gave it. */
let in_program:
  (
    ~co_ctx: CoCtx.t=?,
    ~probe_targets: SubexpProbeTargets.t=?,
    Exp.t => Exp.t,
    Exp.t,
    Map.t
  ) =>
  (Exp.t, Map.t);
/* These expand the type at most once: apply to it, then to each part. */
let ascribe: (Ctx.t, option(Typ.t), Exp.t, Typ.t) => Exp.t;
let cast_unless_equal: (Ctx.t, Typ.t, Exp.t, Typ.t) => Exp.t;
/* An expression of the given type where [ana] is expected, if that leaves unknown
   what the members of a module are: the type it has there, and the expression cast
   to it, for evaluation to know. */
let at_unknown: (Ctx.t, ~ana: Typ.t, Exp.t, Typ.t) => option((Typ.t, Exp.t));
let ascribe_argument: (Ctx.t, Typ.t, Exp.t, Typ.t) => Exp.t;
let ascribe_argument_of: (Ctx.t, ~fn: Exp.t, Typ.t, Exp.t, Typ.t) => Exp.t;
let ascribe_element: (Ctx.t, Typ.t, Exp.t, Typ.t) => Exp.t;
let cast_in_program:
  ((Exp.t, Typ.t) => Exp.t, Exp.t, Typ.t, Map.t) => (Exp.t, Map.t);
let cast_arguments:
  (Ctx.t, list(Typ.t), list(Info.exp), list(Exp.t), Map.t) =>
  (list(Exp.t), Map.t);
let ascribe_constructor: Exp.t => Exp.t;
let ascribe_pat: (Ctx.t, Pat.t, Typ.t) => Pat.t;
/* The cast for an element or constructor argument after type application. */
let guarded_payload: (Ctx.t, Typ.t, Typ.t) => option(Typ.t);
/* The guards of at_unknown, as applied by a pattern to the incoming value. */
let guard_pattern: (Ctx.t, ~ana: Typ.t, Pat.t, Typ.t) => Pat.t;
let cast_param: (Ctx.t, Pat.t, Typ.t) => Pat.t;
let fixpoint:
  (
    Ctx.t,
    ~whole: Typ.t,
    Pat.t,
    Exp.t,
    Typ.t,
    option(Environment.t(Exp.t))
  ) =>
  Exp.term;
let carried_elem_typ: (Ctx.t, Typ.t, list(Typ.t)) => option(Typ.t);
let without_inserted_casts: Pat.t => Pat.t;
let ascribe_branch:
  (Ctx.t, ~marks: list(Mark.t), ~met: Typ.t, Exp.t, Typ.t) => Exp.t;
let with_casts: (Exp.t, list(Exp.t)) => Exp.t;
let add_cast: (Exp.t => Exp.t, Exp.t, list(Exp.t)) => list(Exp.t);
let without_inserted_ascription: Exp.t => Exp.t;
let fold_patterns_with_modes:
  (
    ~analyze:
      (~ctx: Ctx.t, ~ana: Typ.t, Pat.t, Map.t) => (Info.pat, Pat.t, Map.t),
    ~ctx: Ctx.t,
    list(Pat.t),
    list(Typ.t),
    Map.t
  ) =>
  (
    Ctx.t,
    list(Typ.t),
    list(Coverage.Constraint.t),
    Map.t,
    list(Info.pat),
    list(Pat.t),
  );
/* Whether a module's members that the expected signature does not list are left
   out ([ModuleHelpers.fits]). */
type leaves_out =
  | Nothing
  | At_signature
  | If_written_out(Sig.holes);

module type ExpressionStatics = {
  let uexp_to_info_map:
    (
      ~ctx: Ctx.t,
      ~ana: Typ.t=?,
      ~is_in_filter: bool=?,
      ~ancestors: Info.ancestors=?,
      Exp.t,
      Map.t
    ) =>
    (Info.exp, Exp.t, Map.t);
  let add:
    (
      ~user_term: Exp.t=?,
      ~elab_term: Exp.t,
      ~casts: Exp.t => list(Exp.t)=?,
      ~elab_syn_ty: Typ.t,
      ~syn_ty: Typ.t=?,
      ~marks: list(Mark.t)=?,
      ~warnings: list(Warning.list_item)=?,
      ~ctx: Ctx.t=?,
      ~ana: Typ.t=?,
      ~ancestors: Info.ancestors=?,
      ~co_ctx: CoCtx.t,
      ~probe_targets: SubexpProbeTargets.t=?,
      ~message: Message.t=?,
      ~label_inference: option(Info.label_inference(Info.exp))=?,
      ~inferred_label: option(string)=?,
      ~cls: Cls.t=?,
      ~mark_mismatch: bool=?,
      ~refined_by_ana: bool=?,
      ~written_size: int=?,
      ~leaves_out: leaves_out=?,
      Map.t
    ) =>
    (Info.exp, Exp.t, Map.t);
};
