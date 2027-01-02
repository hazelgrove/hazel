module IdTag: {
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type secondary_runs = (list(Secondary.t), list(Secondary.t));
  let empty_secondary: secondary_runs;
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type shard_prefix = {
    shard: int,
    len: int,
    token_id: Util.Id.t,
    debris: option(Util.Id.t),
  };
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type incomplete_mask = {
    present: list(int),
    prefixes: list(shard_prefix),
  };
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type incomplete_tiles = list((Util.Id.t, incomplete_mask));
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type t = {
    ids: list(Util.Id.t),
    secondary: secondary_runs,
    after_name: list(Secondary.t),
    incomplete: incomplete_tiles,
    lexeme: option(string),
    /* Evidence from checking module paths. No runtime test or
       representation is attached to the value itself. */
    [@default Unchecked]
    checked,
    /* The names a type was written by, before they were written out, for
       showing it. Comparison and hashing do not see them. */
    [@equal (_, _) => true]
    called: names,
  }
  and checked =
    | Unchecked
    /* A selection's receiver was a path before substitution. A
       constructor needs its qualified spelling for display. In a
       type, opening a sibling can put a signature at the root. */
    | Selected
    /* An alias may still be in scope after a step that removed
       the equation with its owner. Remember that owner too. */
    | SelectedAt(Grammar.typ_t(t))
    /* A binding can export one or more values at types relative to
       another member, e.g. x : I.T. Stepping x to 1 loses that path. */
    | Exports(list((string, Grammar.typ_t(t))))
  /* What a type was written by: names, or two that disagree, where types of
     different names met. */
  and names =
    | Names(list(called))
    | Disagree(list(Grammar.typ_t(t)))
  /* A name a type was written by, and the arguments given to it. */
  and called = {
    name: Grammar.typ_t(t),
    args: list(Grammar.typ_t(t)),
  };
  let selected: t => bool;
  let fresh: unit => t;
  let temp: unit => t;
  let mk_internal: list(Util.Id.t) => t;
  /* Copy value-level metadata onto new ids, discarding layout and masks. */
  let copy_value: (t, list(Util.Id.t)) => t;
  let mk:
    (
      ~incomplete: incomplete_tiles=?,
      ~lexeme: option(string)=?,
      ~after_name: list(Secondary.t)=?,
      list(Util.Id.t),
      secondary_runs
    ) =>
    t;
  /* Rename each tile and its mask together. */
  let rename_masks:
    (list(Util.Id.t), list(Util.Id.t), incomplete_tiles) => incomplete_tiles;
  let with_ids: (t, list(Util.Id.t)) => t;
  /* Replace an invalid temp id with a fresh id, preserving secondary */
  let replace_temp: t => t;
  let rep_id: t => Util.Id.t;
  /* A postfix in a hole keeps its opening token when ids are replaced. */
  let hole_parens: Util.Id.t => t;
  let is_hole_parens: t => bool;
  /* An empty call `f()` keeps its `()` spelling separately from its fresh id. */
  let nullary_ap: Util.Id.t => t;
  let is_nullary_ap: t => bool;
  [@deriving eq]
  type annotation_entry = {
    lexeme: option(string),
    masks: list((list(int), list((int, int)))),
    leading_plus: bool,
    evidence: checked,
  };
  let annotation_entry_of: (~leading_plus: bool, t) => annotation_entry;
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type t('a) = Annotated.t('a, IdTag.t);
/* Count of term nodes built (see IdTagged.re): bumped by the constructors
   here, by FreshGrammar and by TermBase's map_term, but not by `mk`,
   `replace_temp` or `derived` (statics' elaboration casts); read around one
   evaluation by Test_PerfBudgets. */
let built: ref(int);
let fresh: 'a => t('a);
let fresh_deterministic: (Util.Id.t, 'a) => t('a);
let mk_internal: (list(Util.Id.t), 'a) => t('a);
let mk:
  (
    ~incomplete: IdTag.incomplete_tiles=?,
    ~lexeme: option(string)=?,
    ~after_name: list(Secondary.t)=?,
    list(Util.Id.t),
    IdTag.secondary_runs,
    'a
  ) =>
  t('a);
let term_of: Annotated.t('a, 'b) => 'a;
let unwrap: t('a) => ('a, 'b => Annotated.t('b, IdTag.t));
let rep_id: Annotated.t('a, IdTag.t) => Util.Id.t;
let fast_copy: (Util.Id.t, t('a)) => t('a);
let ids: t('a) => list(Util.Id.t);

/* Marker on the value pattern of a module binding. It owns no tile. */
let module_name_id: Util.Id.t;
/* A binder that statics puts in has an implicit id (Id.derive_implicit), and can
   have a second, the place where the program writes its name. A temporary
   signature hole also retains its source site for casts. That is the id
   of another node, so it is not among the [own_ids], by which a node is found. */
let own_ids: list(Util.Id.t) => list(Util.Id.t);

/* Where the program writes the node: the place that an inserted one carries, and
   likewise a temporary signature hole. A written node gives its own id.
   Other temporary and inserted nodes have no source place. */
let place: t('a) => option(Util.Id.t);
/* The same for a node of which only the id is left. */
let place_of_id: Util.Id.t => option(Util.Id.t);
let replace_temp: t('a) => t('a);

/* Whether a term still needs an occurrence id. */
let is_temp: t('a) => bool;
/* Once bound, the unit argument no longer spells a particular call. */
let without_nullary_ap: t('a) => t('a);
/* Keep the selection's origin through substitution or opening a signature. */
let checked_selection: t('a) => t('a);
let names: Grammar.typ_t(IdTag.t) => IdTag.names;
let with_names:
  (IdTag.names, Grammar.typ_t(IdTag.t)) => Grammar.typ_t(IdTag.t);
/* The names, none where they disagree. */
let called: Grammar.typ_t(IdTag.t) => list(IdTag.called);
let with_called:
  (list(IdTag.called), Grammar.typ_t(IdTag.t)) => Grammar.typ_t(IdTag.t);
let derived: (~salt: string, Util.Id.t, 'a) => t('a);
/* A cast inserted by elaboration derives its id from the term it wraps. */
let elab_ascription: (t('a), 'a) => t('a);
let is_elab_ascription: (t('a), t('a)) => bool;
type annotation_entry = IdTag.annotation_entry;
/* What the nodes of a term are annotated with, in the order of a traversal.
   `annotated` has those with a lexeme, a mask or a leading plus, the latest
   first, each with
   the number of nodes before it. */
type annotation_trace = {
  nodes: int,
  annotated: list((int, annotation_entry)),
};
let equal_annotation_trace: (annotation_trace, annotation_trace) => bool;
let no_annotations: annotation_trace;
/* leading_plus: ConstructorMap.has_leading_plus, for a sum type */
let trace_node:
  (~leading_plus: bool, annotation_trace, t('a)) => annotation_trace;
let same_annotation_entry: (t('a), t('a)) => bool;
module FreshGrammar: {
  type exp = Grammar.exp_t(IdTag.t);
  type pat = Grammar.pat_t(IdTag.t);
  type typ = Grammar.typ_t(IdTag.t);
  type tpat = Grammar.tpat_t(IdTag.t);
  type typ_provenance = Grammar.type_provenance(IdTag.t);
  type mod_ = Grammar.mod_t(IdTag.t);
  let default_annotation: option(IdTag.t) => IdTag.t;
  module DrvGrammar: {
    let placeholder: (~ann: IdTag.t=?, unit) => DrvGrammar.any_t(IdTag.t);
  };
  module Label: {
    let invalid: (~ann: IdTag.t=?, string) => Grammar.label_t(IdTag.t);
    let label: (~ann: IdTag.t=?, string) => Grammar.label_t(IdTag.t);
    let explicit_non_label:
      (~ann: IdTag.t=?, unit) => Grammar.label_t(IdTag.t);
    let empty_hole: (~ann: IdTag.t=?, unit) => Grammar.label_t(IdTag.t);
    let multi_hole:
      (~ann: IdTag.t=?, list(Grammar.any_t(IdTag.t))) =>
      Grammar.label_t(IdTag.t);
  };
  module Exp: {
    type t = Grammar.exp_t(IdTag.t);
    let invalid: (~ann: IdTag.t=?, string) => Grammar.exp_t(IdTag.t);
    let empty_hole: (~ann: IdTag.t=?, unit) => Grammar.exp_t(IdTag.t);
    let multi_hole:
      (~ann: IdTag.t=?, list(Grammar.any_t(IdTag.t))) =>
      Grammar.exp_t(IdTag.t);
    let dynamic_error_hole:
      (~ann: IdTag.t=?, Grammar.exp_t(IdTag.t), InvalidOperationError.t) =>
      Grammar.exp_t(IdTag.t);
    let deferral:
      (~ann: IdTag.t=?, Grammar.deferral_position_t) => Grammar.exp_t(IdTag.t);
    let undefined: (~ann: IdTag.t=?, unit) => Grammar.exp_t(IdTag.t);
    let basic: (~ann: IdTag.t=?, Atom.t) => Grammar.exp_t(IdTag.t);
    let bool: (~ann: IdTag.t=?, bool) => Grammar.exp_t(IdTag.t);
    let big_int: (~ann: IdTag.t=?, Util.Bigint.t) => Grammar.exp_t(IdTag.t);
    let int: (~ann: IdTag.t=?, int) => Grammar.exp_t(IdTag.t);
    let sint: (~ann: IdTag.t=?, int) => Grammar.exp_t(IdTag.t);
    let float: (~ann: IdTag.t=?, float) => Grammar.exp_t(IdTag.t);
    let string: (~ann: IdTag.t=?, string) => Grammar.exp_t(IdTag.t);
    let nat: (~ann: IdTag.t=?, Util.Bigint.t) => Grammar.exp_t(IdTag.t);
    let drv_exp:
      (~ann: IdTag.t=?, Language__DrvGrammar.any_t(IdTag.t), DrvSort.t) =>
      Grammar.exp_t(IdTag.t);
    let list_lit:
      (
        ~ann: IdTag.t=?,
        ~ty: Grammar.typ_t(IdTag.t),
        list(Grammar.exp_t(IdTag.t))
      ) =>
      Grammar.exp_t(IdTag.t);
    let constructor:
      (~ann: IdTag.t=?, string, option(option(Grammar.typ_t(IdTag.t)))) =>
      Grammar.exp_t(IdTag.t);
    let fn:
      (
        ~ann: IdTag.t=?,
        Grammar.pat_t(IdTag.t),
        Grammar.exp_t(IdTag.t),
        option(Grammar.typ_t(IdTag.t)),
        option(Var.t)
      ) =>
      Grammar.exp_t(IdTag.t);
    let typ_fun:
      (
        ~ann: IdTag.t=?,
        Grammar.tpat_t(IdTag.t),
        Grammar.exp_t(IdTag.t),
        option(Var.t)
      ) =>
      Grammar.exp_t(IdTag.t);
    let tuple:
      (~ann: IdTag.t=?, list(Grammar.exp_t(IdTag.t))) =>
      Grammar.exp_t(IdTag.t);
    let tuple_entries:
      (
        ~ann: IdTag.t=?,
        list(Grammar.tuple_entry(IdTag.t, Grammar.exp_t(IdTag.t)))
      ) =>
      Grammar.exp_t(IdTag.t);
    let label_lit: (~ann: IdTag.t=?, string) => Grammar.exp_t(IdTag.t);
    let labeled:
      (
        ~ann: IdTag.t=?,
        ~label_ann: IdTag.t=?,
        string,
        Grammar.exp_t(IdTag.t)
      ) =>
      Grammar.tuple_entry(IdTag.t, Grammar.exp_t(IdTag.t));
    let labeled':
      (~ann: IdTag.t=?, Grammar.label_t(IdTag.t), Grammar.exp_t(IdTag.t)) =>
      Grammar.tuple_entry(IdTag.t, Grammar.exp_t(IdTag.t));
    let dot:
      (~ann: IdTag.t=?, Grammar.exp_t(IdTag.t), Grammar.label_t(IdTag.t)) =>
      Grammar.exp_t(IdTag.t);
    let tuple_extension:
      (~ann: IdTag.t=?, Grammar.exp_t(IdTag.t), Grammar.exp_t(IdTag.t)) =>
      Grammar.exp_t(IdTag.t);
    let var: (~ann: IdTag.t=?, Var.t) => Grammar.exp_t(IdTag.t);
    let livelit_name: (~ann: IdTag.t=?, string) => Grammar.exp_t(IdTag.t);
    let livelit_ap:
      (
        ~ann: IdTag.t=?,
        Operators.ap_direction,
        Grammar.exp_t(IdTag.t),
        Grammar.exp_t(IdTag.t)
      ) =>
      Grammar.exp_t(IdTag.t);
    let let_:
      (
        ~ann: IdTag.t=?,
        Grammar.pat_t(IdTag.t),
        Grammar.exp_t(IdTag.t),
        Grammar.exp_t(IdTag.t)
      ) =>
      Grammar.exp_t(IdTag.t);
    let theorem:
      (
        ~ann: IdTag.t=?,
        Grammar.hyp_t(IdTag.t),
        Grammar.exp_t(IdTag.t),
        Grammar.exp_t(IdTag.t)
      ) =>
      Grammar.exp_t(IdTag.t);
    let forall:
      (~ann: IdTag.t=?, Grammar.pat_t(IdTag.t), Grammar.exp_t(IdTag.t)) =>
      Grammar.exp_t(IdTag.t);
    let fix_f:
      (
        ~ann: IdTag.t=?,
        Grammar.pat_t(IdTag.t),
        Grammar.exp_t(IdTag.t),
        option(Environment.t(Grammar.exp_t(IdTag.t)))
      ) =>
      Grammar.exp_t(IdTag.t);
    let ty_alias:
      (
        ~ann: IdTag.t=?,
        Grammar.tpat_t(IdTag.t),
        Grammar.typ_t(IdTag.t),
        Grammar.exp_t(IdTag.t)
      ) =>
      Grammar.exp_t(IdTag.t);
    let use:
      (~ann: IdTag.t=?, Grammar.typ_t(IdTag.t), Grammar.exp_t(IdTag.t)) =>
      Grammar.exp_t(IdTag.t);
    let ap:
      (
        ~ann: IdTag.t=?,
        Operators.ap_direction,
        Grammar.exp_t(IdTag.t),
        Grammar.exp_t(IdTag.t)
      ) =>
      Grammar.exp_t(IdTag.t);
    let typ_ap:
      (~ann: IdTag.t=?, Grammar.exp_t(IdTag.t), Grammar.typ_t(IdTag.t)) =>
      Grammar.exp_t(IdTag.t);
    let deferred_ap:
      (
        ~ann: IdTag.t=?,
        Grammar.exp_t(IdTag.t),
        list(Grammar.exp_t(IdTag.t))
      ) =>
      Grammar.exp_t(IdTag.t);
    let if_:
      (
        ~ann: IdTag.t=?,
        Grammar.exp_t(IdTag.t),
        Grammar.exp_t(IdTag.t),
        Grammar.exp_t(IdTag.t)
      ) =>
      Grammar.exp_t(IdTag.t);
    let seq:
      (~ann: IdTag.t=?, Grammar.exp_t(IdTag.t), Grammar.exp_t(IdTag.t)) =>
      Grammar.exp_t(IdTag.t);
    let test:
      (~ann: IdTag.t=?, Grammar.exp_t(IdTag.t)) => Grammar.exp_t(IdTag.t);
    let hinted_test:
      (~ann: IdTag.t=?, Grammar.exp_t(IdTag.t), Grammar.exp_t(IdTag.t)) =>
      Grammar.exp_t(IdTag.t);
    let filter:
      (
        ~ann: IdTag.t=?,
        Grammar.stepper_filter_kind_t(IdTag.t),
        Grammar.exp_t(IdTag.t)
      ) =>
      Grammar.exp_t(IdTag.t);
    let closure:
      (
        ~ann: IdTag.t=?,
        Environment.t(Grammar.exp_t(IdTag.t)),
        Grammar.exp_t(IdTag.t)
      ) =>
      Grammar.exp_t(IdTag.t);
    let parens:
      (~ann: IdTag.t=?, Grammar.exp_t(IdTag.t)) => Grammar.exp_t(IdTag.t);
    let projector:
      (~ann: IdTag.t=?, Grammar.projector_data, Grammar.exp_t(IdTag.t)) =>
      Grammar.exp_t(IdTag.t);
    let cons:
      (
        ~ann: IdTag.t=?,
        ~ty: Grammar.typ_t(IdTag.t),
        Grammar.exp_t(IdTag.t),
        Grammar.exp_t(IdTag.t)
      ) =>
      Grammar.exp_t(IdTag.t);
    let list_concat:
      (
        ~ann: IdTag.t=?,
        ~ty: Grammar.typ_t(IdTag.t),
        Grammar.exp_t(IdTag.t),
        Grammar.exp_t(IdTag.t)
      ) =>
      Grammar.exp_t(IdTag.t);
    let un_op:
      (~ann: IdTag.t=?, Operators.op_un, Grammar.exp_t(IdTag.t)) =>
      Grammar.exp_t(IdTag.t);
    let bin_op:
      (
        ~ann: IdTag.t=?,
        Operators.op_bin,
        Grammar.exp_t(IdTag.t),
        Grammar.exp_t(IdTag.t)
      ) =>
      Grammar.exp_t(IdTag.t);
    let builtin_fun: (~ann: IdTag.t=?, string) => Grammar.exp_t(IdTag.t);
    let match:
      (
        ~ann: IdTag.t=?,
        Grammar.exp_t(IdTag.t),
        list((Grammar.pat_t(IdTag.t), Grammar.exp_t(IdTag.t)))
      ) =>
      Grammar.exp_t(IdTag.t);
    let asc:
      (~ann: IdTag.t=?, Grammar.exp_t(IdTag.t), Grammar.typ_t(IdTag.t)) =>
      Grammar.exp_t(IdTag.t);
    let module_:
      (~ann: IdTag.t=?, list(Grammar.mod_t(IdTag.t))) =>
      Grammar.exp_t(IdTag.t);
    let module_exp:
      (
        ~ann: IdTag.t=?,
        Grammar.mpat_t(IdTag.t),
        Grammar.exp_t(IdTag.t),
        Grammar.exp_t(IdTag.t)
      ) =>
      Grammar.exp_t(IdTag.t);
  };
  module Pat: {
    let invalid: (~ann: IdTag.t=?, string) => Grammar.pat_t(IdTag.t);
    let empty_hole: (~ann: IdTag.t=?, unit) => Grammar.pat_t(IdTag.t);
    let multi_hole:
      (~ann: IdTag.t=?, list(Grammar.any_t(IdTag.t))) =>
      Grammar.pat_t(IdTag.t);
    let wild: (~ann: IdTag.t=?, unit) => Grammar.pat_t(IdTag.t);
    let basic: (~ann: IdTag.t=?, Atom.t) => Grammar.pat_t(IdTag.t);
    let big_int: (~ann: IdTag.t=?, Util.Bigint.t) => Grammar.pat_t(IdTag.t);
    let int: (~ann: IdTag.t=?, int) => Grammar.pat_t(IdTag.t);
    let sint: (~ann: IdTag.t=?, int) => Grammar.pat_t(IdTag.t);
    let float: (~ann: IdTag.t=?, float) => Grammar.pat_t(IdTag.t);
    let bool: (~ann: IdTag.t=?, bool) => Grammar.pat_t(IdTag.t);
    let string: (~ann: IdTag.t=?, string) => Grammar.pat_t(IdTag.t);
    let nat: (~ann: IdTag.t=?, Util.Bigint.t) => Grammar.pat_t(IdTag.t);
    let list_lit:
      (~ann: IdTag.t=?, list(Grammar.pat_t(IdTag.t))) =>
      Grammar.pat_t(IdTag.t);
    let constructor:
      (~ann: IdTag.t=?, string, option(option(Grammar.typ_t(IdTag.t)))) =>
      Grammar.pat_t(IdTag.t);
    let cons:
      (~ann: IdTag.t=?, Grammar.pat_t(IdTag.t), Grammar.pat_t(IdTag.t)) =>
      Grammar.pat_t(IdTag.t);
    let var: (~ann: IdTag.t=?, Var.t) => Grammar.pat_t(IdTag.t);
    let tuple:
      (~ann: IdTag.t=?, list(Grammar.pat_t(IdTag.t))) =>
      Grammar.pat_t(IdTag.t);
    let tuple_entries:
      (
        ~ann: IdTag.t=?,
        list(Grammar.tuple_entry(IdTag.t, Grammar.pat_t(IdTag.t)))
      ) =>
      Grammar.pat_t(IdTag.t);
    let label_lit: (~ann: IdTag.t=?, string) => Grammar.pat_t(IdTag.t);
    let labeled:
      (
        ~ann: IdTag.t=?,
        ~label_ann: IdTag.t=?,
        string,
        Grammar.pat_t(IdTag.t)
      ) =>
      Grammar.tuple_entry(IdTag.t, Grammar.pat_t(IdTag.t));
    let labeled':
      (~ann: IdTag.t=?, Grammar.label_t(IdTag.t), Grammar.pat_t(IdTag.t)) =>
      Grammar.tuple_entry(IdTag.t, Grammar.pat_t(IdTag.t));
    let parens:
      (~ann: IdTag.t=?, Grammar.pat_t(IdTag.t)) => Grammar.pat_t(IdTag.t);
    let projector:
      (~ann: IdTag.t=?, Grammar.projector_data, Grammar.pat_t(IdTag.t)) =>
      Grammar.pat_t(IdTag.t);
    let ap:
      (~ann: IdTag.t=?, Grammar.pat_t(IdTag.t), Grammar.pat_t(IdTag.t)) =>
      Grammar.pat_t(IdTag.t);
    let asc:
      (~ann: IdTag.t=?, Grammar.pat_t(IdTag.t), Grammar.typ_t(IdTag.t)) =>
      Grammar.pat_t(IdTag.t);
  };
  module Typ: {
    let unknown:
      (~ann: IdTag.t=?, Grammar.type_provenance(IdTag.t)) =>
      Grammar.typ_t(IdTag.t);
    let int: (~ann: IdTag.t=?, unit) => Grammar.typ_t(IdTag.t);
    let sint: (~ann: IdTag.t=?, unit) => Grammar.typ_t(IdTag.t);
    let float: (~ann: IdTag.t=?, unit) => Grammar.typ_t(IdTag.t);
    let bool: (~ann: IdTag.t=?, unit) => Grammar.typ_t(IdTag.t);
    let string: (~ann: IdTag.t=?, unit) => Grammar.typ_t(IdTag.t);
    let nat: (~ann: IdTag.t=?, unit) => Grammar.typ_t(IdTag.t);
    let drv_typ: (~ann: IdTag.t=?, DrvSort.t) => Grammar.typ_t(IdTag.t);
    let var: (~ann: IdTag.t=?, string) => Grammar.typ_t(IdTag.t);
    let list:
      (~ann: IdTag.t=?, Grammar.typ_t(IdTag.t)) => Grammar.typ_t(IdTag.t);
    let arrow:
      (~ann: IdTag.t=?, Grammar.typ_t(IdTag.t), Grammar.typ_t(IdTag.t)) =>
      Grammar.typ_t(IdTag.t);
    let typ_abs:
      (~ann: IdTag.t=?, Grammar.tpat_t(IdTag.t), Grammar.typ_t(IdTag.t)) =>
      Grammar.typ_t(IdTag.t);
    let deferral: (~ann: IdTag.t=?, unit) => Grammar.typ_t(IdTag.t);
    let typ_param_ap:
      (~ann: IdTag.t=?, Grammar.typ_t(IdTag.t), Grammar.typ_t(IdTag.t)) =>
      Grammar.typ_t(IdTag.t);
    let typ_tuple:
      (~ann: IdTag.t=?, list(Grammar.typ_t(IdTag.t))) =>
      Grammar.typ_t(IdTag.t);
    let sum:
      (~ann: IdTag.t=?, ConstructorMap.t(Grammar.typ_t(IdTag.t))) =>
      Grammar.typ_t(IdTag.t);
    let prod:
      (~ann: IdTag.t=?, list(Grammar.typ_t(IdTag.t))) =>
      Grammar.typ_t(IdTag.t);
    let prod_entries:
      (
        ~ann: IdTag.t=?,
        list(Grammar.tuple_entry(IdTag.t, Grammar.typ_t(IdTag.t)))
      ) =>
      Grammar.typ_t(IdTag.t);
    let labeled:
      (
        ~ann: IdTag.t=?,
        ~label_ann: IdTag.t=?,
        string,
        Grammar.typ_t(IdTag.t)
      ) =>
      Grammar.tuple_entry(IdTag.t, Grammar.typ_t(IdTag.t));
    let labeled':
      (~ann: IdTag.t=?, Grammar.label_t(IdTag.t), Grammar.typ_t(IdTag.t)) =>
      Grammar.tuple_entry(IdTag.t, Grammar.typ_t(IdTag.t));
    let type_member:
      (~ann: IdTag.t=?, ~up: int=?, Grammar.member_root) =>
      Grammar.typ_t(IdTag.t);
    let sig_:
      (~ann: IdTag.t=?, list(Grammar.sig_t(IdTag.t))) =>
      Grammar.typ_t(IdTag.t);
    let prod_projection:
      (~ann: IdTag.t=?, Grammar.typ_t(IdTag.t), Grammar.label_t(IdTag.t)) =>
      Grammar.typ_t(IdTag.t);
    let prod_extension:
      (~ann: IdTag.t=?, Grammar.typ_t(IdTag.t), Grammar.typ_t(IdTag.t)) =>
      Grammar.typ_t(IdTag.t);
    let label: (~ann: IdTag.t=?, string) => Grammar.typ_t(IdTag.t);
    let parens:
      (~ann: IdTag.t=?, Grammar.typ_t(IdTag.t)) => Grammar.typ_t(IdTag.t);
    let projector:
      (~ann: IdTag.t=?, Grammar.projector_data, Grammar.typ_t(IdTag.t)) =>
      Grammar.typ_t(IdTag.t);
    let rec_:
      (~ann: IdTag.t=?, Grammar.tpat_t(IdTag.t), Grammar.typ_t(IdTag.t)) =>
      Grammar.typ_t(IdTag.t);
    let poly:
      (~ann: IdTag.t=?, Grammar.tpat_t(IdTag.t), Grammar.typ_t(IdTag.t)) =>
      Grammar.typ_t(IdTag.t);
    let empty_hole: (~ann: IdTag.t=?, unit) => Grammar.typ_t(IdTag.t);
  };
  module TPat: {
    let invalid: (~ann: IdTag.t=?, string) => Grammar.tpat_t(IdTag.t);
    let empty_hole: (~ann: IdTag.t=?, unit) => Grammar.tpat_t(IdTag.t);
    let multi_hole:
      (~ann: IdTag.t=?, list(Grammar.any_t(IdTag.t))) =>
      Grammar.tpat_t(IdTag.t);
    let var: (~ann: IdTag.t=?, string) => Grammar.tpat_t(IdTag.t);
    let param:
      (
        ~ann: IdTag.t=?,
        Grammar.tpat_t(IdTag.t),
        list(Grammar.tpat_t(IdTag.t))
      ) =>
      Grammar.tpat_t(IdTag.t);
    let tuple:
      (~ann: IdTag.t=?, list(Grammar.tpat_t(IdTag.t))) =>
      Grammar.tpat_t(IdTag.t);
    let parens:
      (~ann: IdTag.t=?, Grammar.tpat_t(IdTag.t)) => Grammar.tpat_t(IdTag.t);
  };
  module Rul: {
    let rul_invalid: (~ann: IdTag.t=?, string) => Grammar.rul_t(IdTag.t);
    let rul_hole:
      (~ann: IdTag.t=?, list(Grammar.any_t(IdTag.t))) =>
      Grammar.rul_t(IdTag.t);
    let rul_rules:
      (
        ~ann: IdTag.t=?,
        Grammar.exp_t(IdTag.t),
        list((Grammar.pat_t(IdTag.t), Grammar.exp_t(IdTag.t)))
      ) =>
      Grammar.rul_t(IdTag.t);
  };
  module Mod: {
    let invalid: (~ann: IdTag.t=?, string) => Grammar.mod_t(IdTag.t);
    let empty_hole: (~ann: IdTag.t=?, unit) => Grammar.mod_t(IdTag.t);
    let multi_hole:
      (~ann: IdTag.t=?, list(Grammar.any_t(IdTag.t))) =>
      Grammar.mod_t(IdTag.t);
    let mod_let:
      (~ann: IdTag.t=?, Grammar.pat_t(IdTag.t), Grammar.exp_t(IdTag.t)) =>
      Grammar.mod_t(IdTag.t);
    let mod_type:
      (~ann: IdTag.t=?, Grammar.tpat_t(IdTag.t), Grammar.typ_t(IdTag.t)) =>
      Grammar.mod_t(IdTag.t);
    let mod_exp:
      (~ann: IdTag.t=?, Grammar.exp_t(IdTag.t)) => Grammar.mod_t(IdTag.t);
    let module_mod:
      (~ann: IdTag.t=?, Grammar.mpat_t(IdTag.t), Grammar.exp_t(IdTag.t)) =>
      Grammar.mod_t(IdTag.t);
  };
  module Sig: {
    let invalid: (~ann: IdTag.t=?, string) => Grammar.sig_t(IdTag.t);
    let empty_hole: (~ann: IdTag.t=?, unit) => Grammar.sig_t(IdTag.t);
    let multi_hole:
      (~ann: IdTag.t=?, list(Grammar.any_t(IdTag.t))) =>
      Grammar.sig_t(IdTag.t);
    let sig_let:
      (~ann: IdTag.t=?, Grammar.pat_t(IdTag.t)) => Grammar.sig_t(IdTag.t);
    let sig_type:
      (~ann: IdTag.t=?, Grammar.tpat_t(IdTag.t), Grammar.typ_t(IdTag.t)) =>
      Grammar.sig_t(IdTag.t);
    let sig_module:
      (~ann: IdTag.t=?, Grammar.mpat_t(IdTag.t)) => Grammar.sig_t(IdTag.t);
  };
  module MPat: {
    let invalid: (~ann: IdTag.t=?, string) => Grammar.mpat_t(IdTag.t);
    let empty_hole: (~ann: IdTag.t=?, unit) => Grammar.mpat_t(IdTag.t);
    let multi_hole:
      (~ann: IdTag.t=?, list(Grammar.any_t(IdTag.t))) =>
      Grammar.mpat_t(IdTag.t);
    let var: (~ann: IdTag.t=?, Var.t) => Grammar.mpat_t(IdTag.t);
    let asc:
      (~ann: IdTag.t=?, Grammar.mpat_t(IdTag.t), Grammar.typ_t(IdTag.t)) =>
      Grammar.mpat_t(IdTag.t);
  };
  module Hyp: {
    let invalid: (~ann: IdTag.t=?, string) => Grammar.hyp_t(IdTag.t);
    let empty_hole: (~ann: IdTag.t=?, unit) => Grammar.hyp_t(IdTag.t);
    let multi_hole:
      (~ann: IdTag.t=?, list(Grammar.any_t(IdTag.t))) =>
      Grammar.hyp_t(IdTag.t);
    let var: (~ann: IdTag.t=?, Var.t) => Grammar.hyp_t(IdTag.t);
  };
  module StepperFilter: {
    let filter:
      Grammar.filter(IdTag.t) => Grammar.stepper_filter_kind_t(IdTag.t);
    let residue:
      (int, FilterAction.t) => Grammar.stepper_filter_kind_t(IdTag.t);
  };
  module TypeHole: {
    let invalid: string => Grammar.type_hole(IdTag.t);
    let empty_hole: unit => Grammar.type_hole(IdTag.t);
    let multi_hole:
      list(Grammar.any_t(IdTag.t)) => Grammar.type_hole(IdTag.t);
  };
  module TypeProvenance: {
    let syn_switch: unit => Grammar.type_provenance(IdTag.t);
    let hole: Grammar.type_hole(IdTag.t) => Grammar.type_provenance(IdTag.t);
    let internal: unit => Grammar.type_provenance(IdTag.t);
  };
};
