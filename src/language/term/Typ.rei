/* Hazel's types as statics reads them: the type terms of the grammar
   (TermBase.Typ), and what is done with them -- building and inspecting
   them, binding and resolving type variables, substitution, normalizing,
   meet and consistency, and showing them to the user. */

[@deriving (show({ with_path: false }), sexp, yojson, enumerate, eq)]
type cls =
  | Atom(Atom.cls)
  | DrvQuoteTy
  | Invalid
  | EmptyHole
  | MultiHole
  | SynSwitch
  | Internal
  | Arrow
  | Prod
  | Label
  | Sum
  | List
  | Var
  | Constructor // Constructor does not exist on Typ.term it's being used here as a hack for the cursors inspector
  | Parens
  | Projector
  | Rec
  | Poly
  | ProofOf
  | ProdProjection
  | ProdExtension
  | Sig;

include (module type of {
  include TermBase.Typ;
});

let term_of: t => term;

let unwrap: t => (term, term => t);

let rep_id: t => Id.t;

let fresh: term => t;

let fresh_atom: Atom.cls => t;

/* fresh assigns a random id, whereas temp assigns Id.invalid, which
   is a lot faster, and since we so often make types and throw them away
   shortly after, it makes sense to use it. */
let temp: term => t;

let all_ids_temp: t => t;

let replace_temp: t => t;

/* ty with each type, type pattern, label and `=` tile's ids its own: an id
   an earlier node holds is replaced by a fresh one, save that a singleton
   product's `=` keeps holding its product's ids. With it, the id each fresh id
   replaces. A type built from source repeats ids: statics puts one alias
   body in every position that mentions the alias, and instantiating a
   polymorphic type copies its nodes. */
let uniquify_ids: t => (t, Id.Map.t(Id.t));

let hole: list(TermBase.Any.t) => term;

let cls_of_term: Grammar.typ_term('a) => cls;

let show_cls: cls => string;

let is_arrow: t => bool;

let has_fun: t => bool;

let is_sig: t => bool;

let is_void: t => bool;

[@deriving (show({ with_path: false }), sexp, yojson)]
type source = {
  id: Id.t,
  ty: t,
};

let add_source: (list(Id.t), list(t)) => list(source);

/* Strip location information from a list of sources */
let of_source: list(source) => list(t);

/* Parens and Projector are transparent: code that inspects the head or
   shape of a type without normalizing it must look through them. */
let strip_wrappers: t => t;

/* What a product entry says about its label (TupleEntry.claim) */
let label_claim: TupleEntry.t(t) => TupleEntry.claim;

/* The entry, taking no label if that is asked: a bare `?` becomes `(?)`. */
let closed_if: (bool, TupleEntry.t(t)) => TupleEntry.t(t);
let is_closed: TupleEntry.t(t) => bool;

/* Whether two product entries' labels agree, or may once their label holes
   are filled (TupleEntry.line_up) */
let may_line_up: (TupleEntry.t(t), TupleEntry.t(t)) => bool;
/* Whether two products' entries fit each other in place, or may once their
   label holes are filled (TupleEntry.line_up_all) */
let may_line_up_all:
  (list(TupleEntry.t(t)), list(TupleEntry.t(t))) => bool;
/* Whether a tuple's entry may stand where the first entry is expected, as far
   as labels go; one whose label is marked, only where no label is expected */
let entry_may_fit:
  (~label_is_marked: bool, TupleEntry.t(t), TupleEntry.t('e)) => bool;

/* A tuple's entries in the order of the product's they go with
   (TupleEntry.arrange), an entry without a label with the name of its
   place, unless a label hole in the tuple could still be filled with it. A
   tuple of another size is left as it is. */
let align_entries:
  (list(TupleEntry.t(t)), list(TupleEntry.t('e))) =>
  list(TupleEntry.t('e));

let match_tup_optional_label:
  TupleEntry.t(t) => option((option(LabeledTuple.label), t));

/* Whether the label of the entry's values is not known yet: the entry has a
   label hole, or is `?` without a written label. One written with `_` is
   not open. */
let is_open_entry: TupleEntry.t(t) => bool;

/* What a type in weak head normal form says about its values being tuples:
   their entries, or that they may yet be tuples, or that none is one as the
   type stands. A recursive type has to be unrolled first
   (MatchedTyp.head). */
type tuple_type =
  | Entries(list(TupleEntry.t(t)))
  | MayBeTuple
  | NoTuple;
let tuple_type: t => tuple_type;

/* What the entry says about the label its values already have. The value of
   an open entry may have any label or none, so that is as unknown as a label
   hole, where label_claim says that the entry can take any. */
let value_label_claim: TupleEntry.t(t) => TupleEntry.claim;

/* A product entry's label and type, if it is labeled */
let match_tup_label: TupleEntry.t(t) => option((LabeledTuple.label, t));

/* match_tup_label in the shape LabeledTuple's helpers take */
let get_label:
  TupleEntry.t(t) => option((LabeledTuple.label, TupleEntry.t(t)));

let label_site: (list(TupleEntry.t(t)), string) => option(Id.t);

/* The ids ty's statics info is stored under: a product also owns its
   entries' `=` tiles */
let info_ids: t => list(Id.t);

/* A product entry labeled by statics rather than written by the user */
let labeled_entry: (LabeledTuple.label, t) => TupleEntry.t(t);

let free_vars: (~bound: list(TyVar.t)=?, t) => list(TyVar.t);

let contains_unknown: t => bool;

/* Capture-avoiding substitution of `s` for `x` in `ty`.

   When recursing under a type binder `Poly(tp2, body)` or `Rec(tp2, body)`
   whose name occurs free in `s`, naive substitution would let occurrences of
   that name introduced by substituting `s` be captured by the binder. To
   avoid this, we alpha-rename the clashing binder to a renaming of it
   (`TyVar.fresh`) that is neither `x` nor free in `s` or the body, so the
   substitution cannot reach it, before recursing. The inner subst used for
   renaming is itself capture-avoiding, so repeated collisions are handled
   naturally. */
let subst: (t, TPat.t, t) => t;

/* A recursive type whose body, under any binders, parentheses, projectors
   and non-labels, is one of its own bound variables: `rec x -> x`,
   `rec x -> (x)`, `rec x -> rec y -> x`. It has no unrolling and stands for
   no type. Some(binder) when [ty] is one, with [binder] the binder its body
   refers to: the innermost of that name, so the inner one in
   `rec x -> rec x -> x`. */
let non_contractive: t => option(TPat.t);

/* ty with each type name ctx does not bind replaced by the unknown type,
   so a binding added to ctx later cannot capture it. */
let unbound_to_unknown: (Ctx.t, t) => t;

/* ty as it is displayed: each unknown that keeps the token it was written
   as (an unbound type name, or an invalid one) made an unknown that keeps
   none. Displayed, the token would read as a type of that name, which a
   bound type shown beside it may be. Terms held as the user wrote them (a
   multihole's, a proof type's) keep theirs. */
let forget_tokens: t => t;

/* When `name` is bound in ctx, the renaming of it to bind it under
   instead, the first ctx does not bind (`TyVar.fresh`). No written name
   refers to a renaming, so it captures nothing in the binder's scope.
   None when the name binds as written. */
let unshadow: (Ctx.t, TyVar.t) => option(TyVar.t);

/* Bind the type variable [tp], a pattern naming [name], over a scope, as
   [kind]. Every binder statics reads binds through here, or through
   bind_named once it is named: when [name] is bound in ctx the binder is
   renamed (unshadow), so it captures nothing. Returns ctx extended, and
   the name and pattern it is bound as, which are what the scope's types
   name it by. */
let bind_tvar:
  (Ctx.t, ~name: TyVar.t, TPat.t, Ctx.kind) => (Ctx.t, TyVar.t, TPat.t);

/* ctx extended with [tp] bound as [name], a binder that is already named
   apart from ctx: by bind_tvar in this ctx, or by resolve_vars, which
   renamed it, and the types in its scope, as bind_tvar would. It is not
   renamed again, since its scope already names it [name]. */
let bind_named: (Ctx.t, ~name: TyVar.t, TPat.t, Ctx.kind) => Ctx.t;

/* ctx with [tp] bound as an abstract type variable, as it is. Only for a
   binder already named apart from ctx, such as shared_binder's. */
let bind_apart: (Ctx.t, TPat.t) => Ctx.t;

/* One binder to compare the bodies of two binding forms under where ctx is
   in scope, each form given as its binder and body, with both bodies renamed
   to it. The second form's binder is kept where it can be. */
let shared_binder: (Ctx.t, TPat.t, t, TPat.t, t) => (TPat.t, t, t);

/* ty, written where ctx is in scope, with each type variable named as the
   binding it refers to. A binder inside ty whose name is bound is renamed
   by `unshadow`, as statics binds it; a signature's type members keep
   their names, which are its labels. A name ctx does not bind is left as
   written. The expression of a ProofOf type is resolved when statics
   checks it. */
let resolve_vars: (Ctx.t, t) => t;

/* How a type variable in a type shown to the user reads. */
type shown_var = {
  /* The name the user wrote for it. */
  written: string,
  /* Set when [written], read where the variable occurs, would mean
     another binding: text to show after it, telling the two apart. For a
     variable with a site, `~` and the start of the site's id, as much of
     it as tells apart the sites of that name in the types shown together;
     otherwise primes, one more for each such binding of the name in the
     type. */
  tag: option(string),
  /* Where it is bound in the program: by a binder in the type, whose id is
     that of the `typfun`, alias or annotation it came from, or in the
     context. None for a builtin, for an unbound name, and for a binder
     whose id was lost (see all_ids_temp). */
  site: option(Id.t),
};

/* For types shown together, [tys], where [ctx] is in scope: how each type
   variable in one of them shows, by the id of each use and each binder. A
   use is read as written where it occurs, under ctx and the binders of the
   type around it, and is tagged when its written name means another
   binding there: one a later binding in ctx or a binder around it
   shadows. A binder is not tagged. A signature's type member is taken to
   scope over the whole signature. Of the names nothing binds that share a
   written name, all but the one written as is are tagged. Each node gets
   ids of its own first, in place of the temporary id, Id.invalid, as
   replace_temp gives them, and of ids an earlier node holds, as
   uniquify_ids does: the function returns the type with them, which the
   map names. */
let show_vars_in: (~ctx: Ctx.t=?, list(t), t) => (t, Id.Map.t(shown_var));

/* The variable a type is, if it is one. */
let var_of: t => option(TyVar.t);

/* [x], walked by [map], with each type variable printed as a written
   name, and no binder in [x] printed as a name it does not bind: a binder
   prints as written unless a variable free in its scope already prints
   so; then as TyVar.written_apart names it among all of [x]'s. A variable
   with no binder in [x] prints as written, so two such renamings of one
   name print alike: the names in scope where [x] is read are not known,
   and a number could make one of them. [exp_binder] gives the type binder
   an expression scopes over all of itself. For printing where no context
   tells renamings apart; a term with no renaming is returned as is. */
let written_apart_by:
  (
    ~exp_binder: TermBase.Exp.t => option(TPat.t),
    (
      ~f_exp:
        (TermBase.Exp.t => TermBase.Exp.t, TermBase.Exp.t) => TermBase.Exp.t,
      ~f_typ: (t => t, t) => t,
      ~f_tpat: (TPat.t => TPat.t, TPat.t) => TPat.t,
      'a
    ) =>
    'a,
    'a
  ) =>
  'a;

/* The type with its type variables printed apart (see written_apart_by). */
let written_apart: t => t;

/* ctx extended with alias [name], of id [id], for [ty], for a name that
   cannot be renamed apart, a module's: the types in ctx that mention
   [name] are rewritten to what it meant before, so they keep their
   meaning. Every other binder binds through bind_tvar. */
let extend_alias: (Ctx.t, TyVar.t, Id.t, t) => Ctx.t;

/* Unroll a recursive type until its head is not a Rec; None when it is
   non-contractive. */
let unroll: t => option(t);

/* Type Equality: This coincides with alpha equivalence for normalized types.
   Other types may be equivalent but this will not detect so if they are not normalized. */
let fast_equal: (t, t) => bool;

let fast_equal_with_annotations: (t, t) => bool;

let equal: (t, t) => bool;

let equal_with_annotations: (t, t) => bool;

/* The type of a product's field, or None if it has no such field. It is
   unknown while an open entry (is_open_entry) may be that field. */
let project_type: (list(TupleEntry.t(t)), string) => option(t);

let drop_explicit_nonlabel: list(TupleEntry.t(t)) => list(TupleEntry.t(t));

/* The type of a tuple of the first product extended with one of the second.
   None if it is not known: an open entry (is_open_entry) may have a label of
   the other side, and then the two are one entry. */
let product_extension:
  (list(TupleEntry.t(t)), list(TupleEntry.t(t))) => option(t);

/**
 * Removes duplicate labels from a given list of types inside a tuple.
 *
 * For each label in the list of duplicate labels, keeps only the first occurrence,
 * replacing its type with Unknown(Internal), and removes all subsequent occurrences.
 *
 * @param duplicate_labels - The list of duplicate labels.
 * @param tys - The list of types to remove duplicates from.
 * @return A new list of types where, for each duplicate label, only the first occurrence
 *         is kept (with type Unknown(Internal)), and all subsequent occurrences are removed.
 */
let remove_duplicate_labels:
  (~duplicate_labels: list(LabeledTuple.label), list(TupleEntry.t(t))) =>
  list(TupleEntry.t(t));

let weak_head_normalize: (~rec_counter: int=?, Ctx.t, t) => t;

/* ~expand restricts which alias names get expanded (default: all). Used
   by module lowering to expand only module-LOCAL aliases when a member
   type escapes its scope, keeping global/builtin aliases compact. */
let normalize:
  (~rec_counter: int=?, ~expand: TyVar.t => bool=?, Ctx.t, t) => t;

/* Targeted Sig desugaring: Only converts Sig nodes to Prod (labeled tuples),
   preserving Parens and everything else. Use this instead of normalize when
   you need to desugar Sig types without stripping Parens wrappers. */
let desugar_sig: (Ctx.t, t) => t;

/* [has_fun] with lazy alias resolution: resolves Var heads on demand
   instead of pre-normalizing the whole type. Rec binders shadow their
   name, so bound occurrences don't re-expand through the outer context. */
let has_fun_up_to_aliases: (Ctx.t, t) => bool;

/* Equality up to alias expansion, WITHOUT deep normalization: the decision
   procedure for `fast_equal(normalize(ctx, a), normalize(ctx, b))` that
   expands alias heads lazily, only where the comparison actually reaches
   them (the OCaml/GHC discipline: peel one layer on demand; a compact
   alias meeting itself or its own expansion never unrolls the body).
   Heads are resolved with weak_head_normalize; Rec/Poly binders shadow
   their name via a dummy tvar exactly as normalize does.
   Two conservative divergences from the normalize-then-compare original,
   both returning false where it might have said true (callers use the
   result to decide ascription-wrapping/marks, where a false negative is
   safe): alpha-differing binders are not renamed, and comparisons deeper
   than the recursion cap report unequal rather than failing. */
let equal_up_to_aliases: (Ctx.t, t, t) => bool;

/* Whether a type alias bound by [tpat] is recursive, given its definition
   [def]: Recursive(`rec tpat -> def`) when [def] mentions the alias's name,
   and Plain, with [def] standing as written, otherwise. The `rec` binds
   [tpat] itself, so the alias and its recursive type share one binder.
   `type T = T` is Recursive, with the non-contractive `rec T -> T`. Only
   [def]'s own free variables are read, so a definition reaching the alias
   through another alias, as in `type y = x in type x = y`, is Plain. */
[@deriving show({ with_path: false })]
type alias_def =
  | Plain
  | Recursive(t);

let recursive_def: (TPat.t, t) => alias_def;

/* Structural canonicalization WITHOUT alias expansion: desugars Sig,
   computes tuple projections/extensions, dedups labels, strips wrapper
   noise — but leaves every alias compact. This is the right form for
   types RECORDED by statics (elab_syn_ty): they only need to be
   resolvable in ctx, and expanding them is what made large-sum programs
   quadratically slow downstream. A type embedded in an elaborated term
   (an ascription, a constructor's type) must be fully normalized instead:
   the evaluator has no ctx to resolve an alias in. */
let canonicalize: (Ctx.t, t) => t;

/* [seen] holds the (recursive type, other type) pairs being met through an
   unrolling on the way here. With `labels_known`, there is no meet while it
   is not known whether the labels of two products fit: a label hole could be
   filled so that they do not. */
let meet:
  (~seen: list((t, t))=?, ~labels_known: bool=?, Ctx.t, t, t) => option(t);

/* Each `?` that asks for synthesis made one that is not known */
let synswitch_to_internal: t => t;

/* REQUIRES NORMALIZED TYPES
   Remove synswitches from t1 by matching against t2 */
let match_synswitch: (t, t) => t;

let meet_all: (~empty: t, Ctx.t, list(t)) => option(t);

let is_consistent: (Ctx.t, t, t) => bool;

/**
   * Determines if one type (`ty1`) is more precise than another type (`ty2`) within a given context (`ctx`).
   *
   * @return - `true` if `ty1` is more precise than `ty2`, otherwise `false`.
   */
let is_more_precise: (Ctx.t, t, t) => bool;

let get_sum_constructors: (Ctx.t, t) => option(sum_map);

let is_syn: t => bool;
/* Exactly Unknown(SynSwitch), without is_syn's look-through. */
let is_syn_switch: t => bool;

let is_ana_atom: t => option(Atom.cls);

let is_syn_plus: t => bool;

let is_arrow_like: t => bool;

/* A type statics worked out, ready to be shown to a reader. It tells an
   entry that takes no label, `(?)`, from one that may still get one, `?`; no
   reader can, so here both are `?`. Only for showing: read back, `((?), Int)`
   would be `(?, Int)`. */
let as_shown: t => t;

/* Essentially recreates web/view/Type.re's view_ty but with string output.
   Type variables print apart (see written_apart_by). */
let pretty_print: t => string;

/**
 * Converts a list of types (`tys`) into a product type.
 *
 * @param tys - A list of types to be combined into a product type.
 * @return A product type representing the combination of the input types
 */
let to_product: list(t) => t;

/* The ids of the nodes of [ty'] that [ty] does not account for -- what has
   to be marked to show how [ty'] differs. Ids in either type must be
   distinct, or the result names the wrong nodes.

   [expanded_aliases] names the aliases already expanded on the way here, so
   a cycle through the context (`type A = (B) in type B = (A)`) stops rather
   than expanding forever. Only the arms that see the same position again --
   alias expansion and the nodes that carry no meaning of their own -- thread
   it; descending into a component starts over. */
let diff:
  (~ctx: Ctx.t=?, ~expanded_aliases: list(TyVar.t)=?, t, t) => list(Id.t);
