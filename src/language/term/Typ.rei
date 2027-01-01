/* Hazel's types as statics reads them: the type terms of the grammar
   (TermBase.Typ), and what is done with them -- building and inspecting
   them, binding and resolving type variables, substitution, normalizing,
   meet and consistency, and showing them to the user. */

[@deriving (show({ with_path: false }), sexp, yojson, enumerate, eq)]
type cls =
  | Atom(Atom.cls)
  | DynamicType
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
  /* `_` in a type application's argument slot, `T(String, _)` */
  | Deferral
  /* Classes statics gives a module path's parts, not term forms: a path's
     root naming no type (`M` in `M.T`), a projection out of a module
     (`M.T`, `M.P`), and the label naming the member. */
  | ModuleRef
  | ModuleProjection
  | ModuleMember
  | Parens
  | Projector
  | Rec
  | Poly
  | TypAbs
  | TypParamAp
  | TypTuple
  | ProdProjection
  | ProdExtension
  | Sig
  | TypeMember;

include (module type of {
  include TermBase.Typ;
});

/* Walk the value occurrences of a type. In addition to expressions a
   written module path has a value for its root. An earlier signature
   member can bind a root. Resolved names are already bound by site. */
let map_values:
  (
    ~bind: ('s, string) => 's,
    ~root: ('s, string) => string,
    ~expression: ('s, TermBase.Exp.t) => TermBase.Exp.t,
    's,
    t
  ) =>
  t;

let fresh_atom: Atom.cls => t;

/* fresh assigns a random id, whereas temp assigns Id.invalid, which
   is a lot faster, and since we so often make types and throw them away
   shortly after, it makes sense to use it. */
let temp: term => t;

/* The element type of a list as the user writes it, which statics settles. */
let unsettled: t;

let name_token: term => option(TyVar.t);
let all_ids_temp: t => t;
let all_ids: t => list(Id.t);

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

/* The shape of a constructor schema built by statics. */
let written_arrow: (~under_polys: bool=?, t) => bool;

let has_fun: t => bool;

let written_sig: t => bool;

/* Whether a signature that is not closed yet is anywhere in the type
   (TypeDecl.close). */
let has_open_sig: t => bool;

let written_void: t => bool;

[@deriving (show({ with_path: false }), sexp, yojson)]
type source = {
  id: Id.t,
  ty: t,
};

let add_source: (list(Id.t), list(t)) => list(source);

/* Strip location information from a list of sources */
let of_source: list(source) => list(t);

/* What a product entry says about its label (TupleEntry.claim) */
let label_claim: TupleEntry.t(t) => TupleEntry.claim;

/* Close an entry conditionally, preserving an explicit nonlabel. */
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
   type stands. [tuple_type] unfolds definitions, including recursive ones.
   [written_tuple] inspects only the form supplied by its caller. */
type tuple_type =
  | Entries(list(TupleEntry.t(t)))
  | MayBeTuple
  | NoTuple;
let written_tuple: t => tuple_type;

/* What the entry says about the label its values already have. The value of
   an open entry may have any label or none, so that is as unknown as a label
   hole, where label_claim says that the entry can take any. */
let value_label_claim: TupleEntry.t(t) => TupleEntry.claim;

/* A product entry's label and type, if it is labeled */
let match_tup_label: TupleEntry.t(t) => option((LabeledTuple.label, t));

/* The ids ty's statics info is stored under: a product also owns its
   entries' `=` tiles */
let info_ids: t => list(Id.t);

/* A product entry labeled by statics rather than written by the user */
let labeled_entry: (LabeledTuple.label, t) => TupleEntry.t(t);

/* The free variables of [ty] but those of [bound], each once: type variables,
   and the values that root its paths (`m` in `m.T`). See TypWalk.free_vars. */
let free_vars:
  (~bound: list(TyVar.t)=?, ~types_only: bool=?, t) => list(TyVar.t);

/* Unknown(Dynamic) is an explicit answer, never a variable to solve. */
let is_dynamic: TermBase.type_provenance => bool;
let has_hole: t => bool;
/* Includes dynamic types, for consistency and runtime checks. */
let has_unknown: t => bool;

/* As free_vars, with those in the arguments of names (TypWalk). */
let mentioned_vars: (~bound: list(TyVar.t)=?, t) => list(TyVar.t);

/* [ty] without the names that it and its parts were written by. What is
   remembered for a type by its hash has none, as they are not in the hash. */
let nameless: t => t;

/* The visits of a pass over a type for which only the number of signatures around a
   part matters: those of each number. */
let visits_by_depth: (unit, int) => TypWalk.visits(t);

/* Whether a tuple in this type has an unsettled label. */
let has_label_hole: t => bool;

/* Whether a signature in it has a hole item, which could declare anything. */
let has_hole_item: t => bool;

/* [ty] with `?` for each signature in it that has one. */
let hole_signatures_to_unknown: t => t;

/* `{ ? }`, the type of a module of which nothing is known. */
let any_module: t;
let written_any_module: t => bool;

/* Whether a signature other than `{ ? }` is in it. */
let knows_a_module: t => bool;

/* A binder, or a group of them, and its scope, with each variable that would
   capture one free in what is substituted for [x] in the scope renamed. The
   scope is a type in [subst], and an expression in DHExp.ty_subst: [subst]
   and [free_vars] are the scope's. [beside]: the names bound beside it. */
let avoid_capture:
  (
    ~beside: list(TyVar.t)=?,
    ~x: TPat.t,
    ~free_in_s: Lazy.t(list(TyVar.t)),
    ~subst: (t, TPat.t, 'scope) => 'scope,
    ~free_vars: 'scope => list(TyVar.t),
    TPat.t,
    'scope
  ) =>
  (TPat.t, 'scope);

/* Capture-avoiding substitution of `s` for `x` in `ty`.

   A closed signature's items refer to each other by where they are, never by
   name, so they are substituted into one by one, and capture no name. A
   reference in [s] to a member leads out of them to where it did. */
let subst: (t, TPat.t, t) => t;

/* Substitute `args` for the corresponding `binders` of a multi-binder
   form (`TPat.binders_of`) in one step. The lists must have equal length;
   callers check the arity first. */
let subst_many: (list(t), list(TPat.t), t) => t;

/* An unknown that can still tell a constructor where it was declared.
   Its declaration supplies the payload type without constraining the
   type of the whole expression. */
let unknown_with_constructors: t => t;

/* The `?` that statics checks against in place of an ill-kinded type
   (Kinding.erase_kind_errors). It holds the type function that was written,
   at unknown arguments: any type is consistent with it, but the function
   still says which constructors its values have. */
let ill_kinded: t => t;

/* ty with each name ctx does not bind, as a type or as a value that roots a
   path, replaced by the unknown type, so a binding added to ctx later cannot
   capture it. */
let unbound_to_unknown: (Ctx.t, t) => t;

/* Whether ctx binds the name, as a type or as a value. */
let is_bound: (Ctx.t, TyVar.t) => bool;

/* What a type was written by before it was written out (IdTagged.called): an
   application of a type with names is that of each name. */
let names_of: t => list(IdTagged.IdTag.called);

/* ty as it is displayed: each unknown that keeps the token it was written
   as (an unbound type name, or an invalid one) made an unknown that keeps
   none. Displayed, the token would read as a type of that name, which a
   bound type shown beside it may be. One that stands for an ill-kinded
   type (ill_kinded) no longer says for which. Terms held in a multi-hole as the user
   wrote them keep theirs. */
/* Report just the broken fragments whose tokens are still shown. */
let forget_tokens: (~on_multi: t => unit=?, t) => t;

/* [ty] without the projectors (a fold, say) wrapping any part of it: a
   projector is how the editor shows a written type, not part of the type
   it stands for. Parentheses stay. */
let forget_projectors: t => t;

/* Bind the type variable [tp], a pattern naming [name], over a scope, as
   [kind]. Every binder in a program binds through here, or through bind_named
   once it is named: it is named by its site, the id of [tp], so no type naming
   another binding of its written name comes to mean this one, and no type
   naming this one comes to mean another. A name it was given before it keeps;
   inside another copy of the binder it is renamed. Returns ctx extended, and
   the name and pattern it is bound as, which are what the scope's types name
   it by. */
let bind_tvar:
  (Ctx.t, ~name: TyVar.t, ~typ_kind: TypKind.t=?, TPat.t, Ctx.kind) =>
  (Ctx.t, TyVar.t, TPat.t);

/* ctx extended with [tp] bound as [name], a binder that is already named: by
   bind_tvar in this ctx, or by resolve_vars, which names it, and the types in
   its scope, apart from ctx. What of the program is in its scope and not yet
   resolved, as the body of a type alias, calls it by its written name. */
let bind_named:
  (Ctx.t, ~name: TyVar.t, ~typ_kind: TypKind.t=?, TPat.t, Ctx.kind) => Ctx.t;

/* ctx extended with each of [binders] as a type of [kind], abstract by default,
   by bind_named, that is
   under its id, which links go to, and its written name (bind_apart keeps
   neither). [skip_base]: but not one with the name of a base type. */
let bind_binders:
  (
    ~skip_base: bool=?,
    ~typ_kind: TypKind.t=?,
    ~kind: Ctx.kind=?,
    Ctx.t,
    list(TPat.t)
  ) =>
  Ctx.t;

/* Bind each variable in [tp] (single, parenthesized, or multi-binder
   tuple) as an abstract type parameter. With [site] it is a binder of
   the program (a `typfun` or type declaration parameter).
   A binder local to a type (`poly`, `rec`, `abs`) can keep its written
   name unless ctx binds it, in which case it gets a renaming.
   With [skip_base] a base type's name binds nothing. */
let bind_tpat_abstract:
  (~site: bool, ~skip_base: bool=?, Ctx.t, TPat.t) => (Ctx.t, TPat.t);

/* ctx extended with [tp]'s variables as abstract types, of kind Type by
   default, for a binder already named apart from ctx. */
let bind_apart: (~typ_kind: TypKind.t=?, Ctx.t, TPat.t) => Ctx.t;
/* [x], or if ctx binds that already, as inside a copy of the same binder, a
   fresh variable that is written the same. */
let unshadowed: (Ctx.t, TyVar.t) => TyVar.t;

/* Bind a value written as [name], named by its site, [id], as a type
   variable is, so a type's path root (`m` in `m.T`) names one binding
   wherever it is read. An expression still finds it by its written name.
   Returns ctx extended and the name it is bound as. */
let bind_var:
  (
    Ctx.t,
    ~name: string,
    ~id: Id.t,
    ~typ: t,
    ~custom_statics: option(Ctx.custom_statics)=?,
    unit
  ) =>
  (Ctx.t, TyVar.t);
/* The same by a name that is already made. */
let bind_value:
  (
    Ctx.t,
    ~name: TyVar.t,
    ~id: Id.t,
    ~typ: t,
    ~custom_statics: option(Ctx.custom_statics)
  ) =>
  (Ctx.t, TyVar.t);

/* The value or abstract type that a signature item binds in the items
   after it. A manifest type gets its binding from its definition. */
let bind_sig_item: (Ctx.t, Sig.t) => Ctx.t;

/* Bind a pattern or an evaluated member, keeping the original site of
   a copy. With [path_only], only a type path can use the binding. */
let bind_local:
  (
    Ctx.t,
    ~name: string,
    ~binder: IdTagged.t('a),
    ~path_only: bool,
    ~typ: t
  ) =>
  (Ctx.t, TyVar.t);

/* One binder list to compare the bodies of two binding forms under where ctx is
   in scope, each form given as its binder and body, with both bodies renamed to
   it. The second form's binders are kept where they can be. None when the forms
   bind different numbers of variables; a single hole takes the other form's. */
let shared_binders: (Ctx.t, TPat.t, t, TPat.t, t) => option((TPat.t, t, t));

/* ty, part of a term where ctx is in scope, with each type variable named as
   the binding it refers to: the innermost whose binder the term calls by that
   name (Ctx.lookup_in_term). Before a single dot the newest value of the name is used. A binder inside ty whose name is bound is renamed
   ([bind_tpat_abstract]). A mention of a member of a signature as written
   around it is named by the site that declares the member ([Sig.declarations]);
   the member itself keeps its name, which is its label. A name ctx does not
   bind is left as written. [on_line] is first given each `let` line of a signature,
   where the ctx is in scope that it is read in: a type that the user wrote is
   resolved by ImplicitQuantification.resolve_written. Resolving a resolved
   type changes nothing. */
let resolve_vars: (~on_line: (Ctx.t, Pat.t) => Pat.t=?, Ctx.t, t) => t;

/* Resolve a built-in alias in the assembled prelude. Its own recursive
   binder denotes the existing declaration. */
let resolve_builtin_alias: (Ctx.t, Ctx.tvar_entry, t) => t;

/* Whether a value checked at `poly tp -> body` is put under a `typfun` for it:
   each binder can be named, and the body says something. */
let puts_under_typfun: (TPat.t, t) => bool;

/* How a type variable in a type shown to the user reads. */
type shown_var = {
  var: TyVar.t,
  /* The name the user wrote for it. */
  written: string,
  /* Set when [written], read where the variable occurs, would mean
     another binding: text to show after it, telling the two apart. For a
     variable with a site, `~` and the start of the site's id, as much of
     it as tells apart the sites of that name in the types shown together, and
     `/2` for the second variable that has the same site there (two inserted
     `typfun`s for one `poly`, one in the other); otherwise primes, one more for
     each such binding of the name in the type, and as many as make a name that
     nothing there has. */
  tag: option(string),
  /* Where the program writes its name, if it is bound around the type: at its
     binder, or, if that was inserted, where the annotation first has it
     (Ctx.tvar_entry's written_at). Also for what a `rec`, an `abs` or a `type`
     in the type binds. None for what a `poly` binds, in the type or left out
     of it: that name is arbitrary, and stands for no place. None too for a
     builtin, for an unbound name, and for a binder whose id was lost (see
     all_ids_temp). */
  site: option(Id.t),
};

/* A module path ending at a type (`m.I.T`), or another module. */
let project: (~last: Grammar.selection=?, t, list(string)) => t;

/* Read a spelling in the value namespace at a module root, otherwise
   in the type namespace. */
let read_in: (~as_root: bool, Ctx.t, TyVar.t) => option(TyVar.t);

/* The ctx of the definition of the alias [tp], and that below the
   declaration, for reading the types there as they are. */
let forward_scope: (~by_site: bool=?, list(TPat.t), Ctx.t, t) => Ctx.t;
let bind_alias:
  (~forward: Ctx.t => Ctx.t, Ctx.t, TPat.t, option(t)) => (Ctx.t, Ctx.t);

/* What is done with the types in an expression, each where ctx has the names
   that the expression itself binds above it: [f_binder] gives ctx in the scope
   of a `typfun`'s name, and [f_decl] a declaration `type tp = def` with ctx
   below it. */
type in_exp = {
  f_typ: (Ctx.t, t) => t,
  f_binder: (Ctx.t, TPat.t) => Ctx.t,
  f_decl: (~forward: Ctx.t => Ctx.t, Ctx.t, TPat.t, t) => (Ctx.t, TPat.t, t),
};
let map_types_in_exp: (in_exp, Ctx.t, TermBase.Exp.t) => TermBase.Exp.t;

/* The written signature hides members, or supplies a transparent view
   of a value path. The latter can be needed to check its spelling. */
let hides_members: (~by_a_hole: bool=?, Ctx.t, t) => bool;
/* Whether the labels around a value of this type come to an end: they do not in
   `type R = (x=R)`. */
let labels_end: (Ctx.t, t) => bool;
/* Follow `poly` bodies and report an arrow, an unknown, or None for neither. */
let function_form:
  (Ctx.t, t) =>
  option(
    [
      | `Arrow
      | `Unknown
    ],
  );
let is_function: (Ctx.t, t) => bool;
/* Whether it leads to a definition that calls itself at more and more, as
   `type P(a) = (a, [P((a, a))])` does, so that there is no end of types in it. */
let grows: (Ctx.t, t) => bool;
/* Whether a module is in a value of this type, or in what a function of it gives:
   only then can a type depend on which value it is. */
let may_have_module: (Ctx.t, t) => bool;
let value_view: (Ctx.t, t, t) => t;
/* The type of a stable value, including the maker in an application.
   This need not itself be a module. */
let path_value_type: (Ctx.t, t) => option(t);

/* The name a declaration binds, and its parameters. */
let head_and_params: TPat.t => (TPat.t, list(TPat.t));

/* The variable a type path (`m.T`, `m.P.T`) is rooted at. */
let long_path_root: t => option(TyVar.t);
/* Whether a path in this type applies a function. */
let has_call: t => bool;
/* A path by the first name of each module in it, `A.I` for `B.I` after
   `module B = A` (Ctx.var_entry's known). Two paths to one thing are one then. */
let canonical_path: (Ctx.t, t) => t;
/* A path as it was written, where the names in that can still be read. */
let written_spelling: (Ctx.t, t) => t;
/* The same for reading it back [at] another scope: with the views that its
   arguments need to be passed. */
let spelled_path: (~at: Ctx.t, Ctx.t, t) => t;
/* RULE (the page, §3 on holes). Each hidden name in a path by the first place in
   scope that is it: the name that was bound first, and in one thing a shorter way
   first, then by the names, as `A.I` for the `I` that ended in
   `module A = {module I : S = E}`. One that has none stays. */
let hidden_in_scope: (Ctx.t, t) => t;
/* Whether two paths are one, by what they are made of. */
let same_path: (~same_type: (t, t) => bool, t, t) => bool;

/* Change a prefix. A caller closing a path over local bindings
   can close the types inside its remaining steps at the same time. */
let rebase: (~find: t => option(t), t) => option(t);
/* The places of a name that are other modules, itself first if it is one, each with
   that one's path. */
let aliases_of: Ctx.var_entry => list((t, t));
/* What is known of a thing, with this path to it for [This]. */
let resolved: (~this: t, Known.t) => Known.t;

/* A name or a path as written (`T`, `M.T`), without its tokens; None for any
   other type. */
let name_of: t => option(t);
/* The names of the type variables in types that are shown near each other
   (names_beside). */
type names;

/* [ty] as it is shown to somebody, in an error message, the inspector, a probe or
   a result: with `…` in place of what lies deep in it, if it is far longer
   written out than what is held of it. A type is held as a graph, and one that
   uses itself at a larger argument, `type Nest(T) = + End(T) + More(Nest((T, T)))`,
   has an argument of d objects after d steps that written out is 2^d parts. A
   type that was written is about as long as what is held of it, and so is shown
   whole, however long. Types shown together, [among], are cut at one level.

   Never for a type that goes into a program: with `…` in it, that is another
   program. See ExpToSegment.Settings.cut_types. */
let cut_to_show: (~among: list(t)=?, t) => t;

/* The `…`. What is copied has `?` for it: see CutTypes. */
let cut_mark: TyVar.t;

/* For types shown together, [tys], where [ctx] is in scope: how each type
   variable in one of them shows, by the id of each use and each binder. A
   use is read as written where it occurs, under ctx and the binders of the
   type around it, and is tagged when its written name means another
   binding there: one a later binding in ctx or a binder around it
   shadows. A binder is not tagged. Of the names nothing binds that share a
   written name in one type, all but the one written as is are tagged; so are
   those of a written binder that is in another of the types. The types are
   taken as displayed (as_displayed, cut_to_show), and each node then gets ids
   of its own, in place of the temporary id, Id.invalid, as
   replace_temp gives them, and of ids an earlier node holds, as
   uniquify_ids does: the function returns the type with them, which the
   map names. No two variables of ctx look alike in [tys], nor one of them and one
   that nothing binds. A variable that nothing binds is tagged everywhere in a
   type if it is anywhere in it. [beside]: the names of all that is shown near
   them, and of [tys], which the variables are told apart from as well. Given [tys], it works that out
   once for all the types that it then shows. */
let show_vars_in:
  (~ctx: Ctx.t=?, ~beside: names=?, list(t), t) => (t, Id.Map.t(shown_var));

/* The names of types that are shown near each other where the ctx is in scope,
   each by itself, as the rows of the context panel: they are not cut at one
   level, but a variable is told apart from those of the others, and alike in
   each. Worked out once, when a type first needs it. */
let names_beside: (Ctx.t, list(t)) => names;

/* The variable a type is, if it is one. */
let var_of: t => option(TyVar.t);

/* The type with binders and their uses named apart for printing.
   A signature member keeps its name. */
let written_apart: t => t;

/* ctx extended to read [body] under its binder [tp], with the binder and
   body to read: a binder that shadows is first renamed apart from ctx and
   from the body. */
let under_binder: (Ctx.t, TPat.t, t) => (Ctx.t, TPat.t, t);

/* Beta-reduce the type-level application `fn(arg)` when `fn` is a type
   function (looking through parens). */
let beta: (t, t) => option(t);

/* ty as it is displayed: each application of a written type function
   reduced, so that `(abs a -> [a])(Int)` reads `[Int]`. A module's types have
   such applications where a family is spelled out
   on leaving the body. This needs no
   context and expands no name: `Option(Int)`, `M.T(Int)` and a recursive
   family's application stay as they are. Where there is none, it is ty. */
let apply_written_abs: t => t;

/* ty as it is displayed: a projector shows what it holds, then
   apply_written_abs. */
let as_displayed: t => t;

/* What a type application is of, under all its arguments, and these, the first
   given first: `T` and `[(a, b), c]` for `T(a, b)(c)`, with argument groups
   whole. A type that is no application is its own head. Parentheses and folds
   around a callee are looked through. */
let head_and_args: t => (t, list(t));
/* The head alone. */
let callee: t => t;

/* Substitute the judged receiver at the same dot, preserving its selection. */
let reproject: (t, t, Label.t) => t;

/* Type Equality: This coincides with alpha equivalence for normalized types.
   Other types may be equivalent but this will not detect so if they are not normalized. */
let fast_equal: (t, t) => bool;

let fast_equal_with_annotations: (t, t) => bool;

/* Written equality retains provenance, including the explicit dynamic type. */
let equal: (t, t) => bool;

let equal_with_annotations: (t, t) => bool;

/* The named field of a reduced product, with the label that declares it. */
let project_entry:
  (list(TupleEntry.t(t)), string) => option(TupleEntry.t(t));

/* The type of a product's field, or None if it has no such field. It is
   unknown while an open entry (is_open_entry) may be that field. */
let project_type: (list(TupleEntry.t(t)), string) => option(t);
/* Also give the field's position when its label is known. */
let project_type_at:
  (list(TupleEntry.t(t)), string) => option((option(int), t));

let drop_explicit_nonlabel: list(TupleEntry.t(t)) => list(TupleEntry.t(t));

/* The type of a tuple of the first product extended with one of the second.
   None if it is not known: an open entry (is_open_entry) may have a label of
   the other side, and then the two are one entry. */
let product_extension:
  (list(TupleEntry.t(t)), list(TupleEntry.t(t))) => option(t);

/* RULE. `τ ⇓ ω`, the only normal form: [ty] reduced until no rule applies at the
   head, with its parts as they are. Never a name, a call or a recursive type
   (`rec`): it is seen through those, so whatever asks for the shape of a type
   asks here. `?` for a type whose definition is not contractive, which is an
   error where it is written. A type variable, an abstract type `P.T` and a
   reference to a member of the signature around ([TypeMember]) are heads. */
let head: (Ctx.t, t) => t;

/* A parameter and a hidden member can themselves take type arguments.
   Only these rigid heads retain the groups of arguments. A hidden type
   carries its path (P.T), or its reference inside a closed signature.
   TypTuple groups arguments of a single application, distinct from a
   product supplied as one argument. Definition unfolds rec on the way to a head. */
module View: {
  type nonrec t =
    | Unknown(TermBase.type_provenance)
    | Atom(Atom.cls)
    | DrvQuoteTy(DrvSort.t)
    | Label(string)
    | List(t)
    | Arrow(t, t)
    | Prod(list(TupleEntry.t(t)))
    | Sum(ConstructorMap.ordered(t))
    | TypAbs(TPat.t, t)
    | Poly(TPat.t, t)
    | Sig(TermBase.signature)
    | TypTuple(list(t))
    | Variable(TyVar.t, list(t))
    | Hidden(t, list(t));
};
let view: (Ctx.t, t) => View.t;
let is_unknown: (Ctx.t, t) => bool;
let is_arrow: (Ctx.t, t) => bool;
let tuple_type: (Ctx.t, t) => tuple_type;

/* The last call of a definition on the way to the head, `Option(Int)` for a type
   `type T = Option(Int)`: what it is called, by which constructors are looked
   up. The head if there is none. */
let last_call: (Ctx.t, t) => t;
/* The calls on the way to the head of a type, the first first. */
let calls: (Ctx.t, t) => list(t);
/* The first call that comes back to itself (Question.recursive_call), None if none
   does: a type that is written out no further than that ([normalize]). */
let folded: (Ctx.t, t) => option(t);
/* The one or, if there is none, the head. */
let folded_head: (Ctx.t, t) => t;
/* Where the definition is written that a type comes back to, None if it does
   not. It is the same at whatever arguments. */
let recursive_site: (Ctx.t, t) => option(Id.t);
/* The head as the definition of a type writes it, through names and projections
   only: None if a type function is applied on the way, as in `type T = Option(Int)`,
   which declares no constructors of its own. */
let written_head: (Ctx.t, t) => option(t);

/* The operands of `..l` and of extensions, on the way to the head of a type, that
   come to this type variable, and that head. Each as the use of the variable that
   it comes to, if it is written, and as the operand that it is. */
let operands_of_variable: (Ctx.t, TyVar.t, t) => (list(list(t)), t);

/* How many normal forms this scope keeps by name or by hash, in tables that let go
   of nothing. For the test that they do not grow with each type that comes by. */
let forms_held: Ctx.t => int;

/* The members of a closed signature, each read on its own: a reference to a
   sibling (`this.T`, `this.I.T`) is replaced by the member's definition or,
   given the module path [self] the signature is read through, by the member of
   that path (`self.T`, `self.I.T`). Every reading of a member's type goes
   through here. */
let sig_members:
  (~ctx: Ctx.t=?, ~self: t=?, Grammar.signature(IdTagged.IdTag.t)) =>
  list(Sig.member);

/* One declaration with the same reading of its siblings. */
let sig_member:
  (
    ~ctx: Ctx.t=?,
    ~self: t=?,
    Grammar.signature(IdTagged.IdTag.t),
    Grammar.member_root
  ) =>
  Sig.meaning;

/* The same declarations read with the siblings supplied by an implementation. */
let supplied_members:
  (
    ~ctx: Ctx.t,
    ~by: list(Sig.member),
    Grammar.signature(IdTagged.IdTag.t)
  ) =>
  list(Sig.member);

/* [ty], the type of an item of a signature, with [f] of each reference to another
   member of that signature in its place, given the reference itself as a type. */
let map_member_refs: (~f: (Grammar.member_ref, t) => t, t) => t;

/* The items of a closed signature, each so read. */
let resolved_items:
  (~ctx: Ctx.t=?, ~self: t=?, Grammar.signature(IdTagged.IdTag.t)) =>
  list(Sig.t);

/* [to_member_refs(~siblings, ty)]: [ty], the type of an item of a signature,
   with each mention of a type or a module in [siblings], given as the name it
   is bound as and what it is called, made a reference to the member by where it
   is:
   `T` is `this.T`, and a path `I.T` from the module `I` is `this.I.T`. */
let bind_paths: (~siblings: Ctx.TyVarMap.t(Grammar.member_root), t) => t;
let to_member_refs: (~siblings: Ctx.TyVarMap.t(Grammar.member_root), t) => t;
/* The inverse: [ty] with each reference to a member of [siblings] as the
   mention of the name it is bound as. */
let of_member_refs: (~siblings: Ctx.TyVarMap.t(Grammar.member_root), t) => t;

/* The root of a sibling reference as it reads in the signature. */
let member_as_written: (~id: Id.t=?, Grammar.member_ref) => t;
/* Open signatures for display, giving each printed path a node per token. */
let members_as_written: t => t;

/* Read calls as long as their local makers still have bindings. */
let signature_member: (Ctx.t, t) => t;

/* What an item still needs from its owner when read on its own.
   [out] counts the signatures beyond the one that binds the item. */
let map_dependencies:
  (~f: (~out: int, ~call: bool, list(string), t) => t, t) => t;
/* A member reference free of the signatures inside this type, even
   in the argument of a path that has yet to be applied. */
let needs_owner: t => bool;
let dependency: t => option(string);
/* The abstract type of a signature that its entry of this name needs, which no
   type can name without a module (Definition.hidden_by). */
let hidden_by: (~through: bool=?, Ctx.t, t, string) => option(string);
let has_projection: t => bool;
let erase_hidden: (Ctx.t, t) => t;
/* An abstract type `P.T`: its module, its name and how many types it takes. */
let hidden_path: (Ctx.t, t) => option((t, string, int));
/* A type of a module that comes back to itself and needs the module: the module, its
   signature and the name. */
let folded_member: (Ctx.t, t) => option((t, t, string));
/* [ty] with [f] of the arguments of the names that it was written by, and with
   [paths] of the names, those that [keep] holds of. */
let map_names:
  (~paths: bool=?, ~keep: (t, list(t)) => bool=?, ~f: t => t, t) => t;

/* The signature of a module path, its items read on their own. */
let path_sig: (Ctx.t, t) => option(ClosedSig.t(Sig.t));

/* Whether a value of type [ty] is a module: whether its type is a signature. */
let is_module: (Ctx.t, t) => bool;

/* The definition of the type member the path [ty] names (`M.T`), as its
   signature gives it, read on its own. None if it is no path to one. */
let member_definition: (Ctx.t, t) => option(t);

/* RULE. [ty] written out: by its head, with its parts written out, unless a call
   comes back to itself ([folded]). Then it stays that call, with its
   arguments and its definition written out. For a program that runs, which has
   no names of types, and for what is shown; no judgment asks for it.

   What each name stands for is one object in the result, however often the name
   is used, and a type written out twice is one object. Records of records are
   small as such objects, and huge as a tree: what goes through a type that is
   written out should take each object once (TypWalk), or look no further than it
   has to. */
let normalize: (Ctx.t, t) => t;
/* The head of the left operand of a projection. A value can stand for
   its signature here, including a submodule within a longer path. */
let projection_head: (Ctx.t, t) => t;

let as_sig: (Ctx.t, t) => option(ClosedSig.t(Sig.t));

/* The signature [ty] is, if it is one, its items as they are. */
let head_sig: (Ctx.t, t) => option(Grammar.signature(IdTagged.IdTag.t));

/* What is found where [inner] is in scope, as read where [outer] is, [inner] being
   [outer] with some values and type aliases bound: a type, and what is known of
   a thing. No name of [inner] is left in it but those that [keep] holds of, which
   a signature binds. A type of a module that has ended still names that
   (Grammar.hidden), and this is where such names are made. */
type leaving = {
  typ: t => t,
  known: Known.t => Known.t,
};
let leave_scope:
  (~keep: TyVar.t => bool=?, ~inner: Ctx.t, ~outer: Ctx.t, unit) => leaving;

/* In a signature, a module step selects a value and a type step
   selects a manifest type. A type projection first looks for a
   type then a module's signature. */
let selection: t => option(Grammar.selection);
let signature_selection:
  (option(Grammar.selection), list(Sig.member), string) => Grammar.selection;

/* Value members that a module path can continue through. */
let sig_module_member_names:
  (~allow_unknown: bool=?, Ctx.t, list(Sig.t)) => list(Var.t);

/* A function inside a type: its type, and the signature members it is
   found under, outermost first (none when the type itself is a function,
   or the function sits in a tuple, list or sum). */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type fun_in = {
  members: list(Var.t),
  ty: t,
};

type comparison_error =
  | FunctionValue(fun_in)
  | HiddenPath(t)
  | AbstractMember(string);

/* The first part that cannot be compared by a checked client. */
let comparison_error: (Ctx.t, t) => option(comparison_error);

/* [has_fun] with lazy alias resolution: resolves Var heads on demand
   instead of pre-normalizing the whole type. Rec binders shadow their
   name, so bound occurrences don't re-expand through the outer context. */
let has_fun_up_to_aliases: (Ctx.t, t) => bool;
/* The first function in [ty], looked for as [has_fun_up_to_aliases] does.
   Functions have no equality, so a type with one in it cannot be compared. */
let fun_in: (Ctx.t, t) => option(fun_in);

/* Type equality, including through aliases, projections, renamed binders
   and recursive unfolding. All unknowns make the same demands,
   including the explicit dynamic type. False where the comparison was stopped (Compare). */
let equal_up_to_aliases: (Ctx.t, t, t) => bool;

/* The type function `abs a, b -> body` that the head parameters of a type
   declaration `type T(a, b) = body` make of its definition; [body] itself
   without parameters. */
let type_function: (list(TPat.t), t) => t;

/* Whether a type alias bound by [tpat] is recursive, given its definition
   [def]: Recursive(`rec x -> def`) when [def] mentions the alias's name,
   and Plain, with [def] standing as written, otherwise. The `rec` binds the
   very name the alias has, so a mention means the same type either way.
   `type T = T` is Recursive, with the non-contractive `rec T -> T`. Only
   [def]'s own free variables are read, so a definition reaching the alias
   through another alias, as in `type y = x in type x = y`, is Plain. */
[@deriving show({ with_path: false })]
type alias_def =
  | Plain
  | Recursive(t);

let recursive_def: (TPat.t, t) => alias_def;

/* Whether two types are consistent, or the comparison was stopped (Compare), or
   the making of their meet was, which there is no use without ([meet]).
   With [labels_known] it is not yes while it is not known whether the labels of
   two tuples fit, as a label hole could be filled so that they do not: a hole
   at the same source site on both sides is one hole (TupleEntry.line_up_all,
   `shared_holes`), and a hole of a signature fits only a copy of that one. */
let compare: (~labels_known: bool=?, Ctx.t, t, t) => Compare.answer;

/* What two things that branches hid are joined to if they agree (the page, §6, and
   [Thing.union]). The same two give one object. [known]: how what is known of them is
   joined, where their types are joined to the one given. Without it nothing is known of
   the parts of a vector that a meet makes. [branching]: whose branches they are of. */
type joining;
let joining:
  (
    ~branching: Id.t=?,
    ~known: (~joining: joining, Ctx.t, t, Known.t, Known.t) => Known.t=?,
    Ctx.t
  ) =>
  joining;
/* Whether a path is made of a thing with a gap ([Thing]). */
let has_a_gap: (~of_other: Id.t=?, t) => bool;
let is_some_hidden: t => bool;
/* `[·]` for the thing at a path: a hidden thing, not known which, with the type that
   this one has there, of which [ended] is what is left. */
let some_hidden: (~ended: t => t=?, Ctx.t, t) => t;
/* The path that two are joined to, where they are ([Compare.paths]). */
let join_paths: (~part: (t, t) => t, ~joining: joining, Ctx.t, t, t) => t;

/* The most precise type that both stand for, if they are consistent, and None
   too where the comparison was stopped. A message that they are not says which
   ([compare]). A signature has the members of the first in their order.
   [beside_a_hole]: what is left of a type where the other has a `?`, all of it if this
   is not given. */
let meet:
  (
    ~labels_known: bool=?,
    ~joining: joining=?,
    ~beside_a_hole: t => t=?,
    Ctx.t,
    t,
    t
  ) =>
  option(t);

/* Fill unknowns in a public definition from the checked private
   instance. The definition keeps its own abstract sibling references. */
let refine_member: (Ctx.t, t, t) => t;

/* A checked payload type with the requested signature restored at
   each signature hole. An open module passing through an unknown
   forgets its members. Other parts keep their refinements. */
let guarded_payload: (~beside_a_hole: t => t, Ctx.t, t, t) => option(t);

/* As TypHash.hash, distinguishing signature and label holes by site as a cast does. */
let hash_for_cast: t => option(TypHash.t);

/* Each `?` that asks for synthesis made one that is not known */
let synswitch_to_internal: t => t;

/* Fill synthesis requests from corresponding parts of the second type.
   Supply ctx when its structure can be hidden by a name. */
let match_synswitch: (~ctx: Ctx.t=?, t, t) => t;

/* [met], the meet of the two, by the names that both were written by, or by those
   of the one that has any, at each place; the order of the two does not matter. */
let shared_names: (Ctx.t, ~met: t, t, t) => t;
/* Put the members of closed signatures in the order used when
   comparing types from different branches. */
let in_message_order: t => t;
/* The first type, by the names it shares with the second, unless it says less. */
let called_as: (Ctx.t, t, t) => t;
/* The meet of all, by the names they share. */
let meet_all: (~joining: joining=?, ~empty: t, Ctx.t, list(t)) => option(t);

/* Whether all of them meet. */
let all_consistent: (Ctx.t, list(t)) => bool;
/* If they do not, whether that is because a comparison or a meet was stopped
   ([compare]), and not because two of them differ. */
let is_meet_stopped: (Ctx.t, list(t)) => bool;
let is_consistent: (Ctx.t, t, t) => bool;

/* Whether the first type says all that the second does: it is their meet. As
   types, however the two are written. False too where the comparison was
   stopped. */
let is_more_precise: (Ctx.t, t, t) => bool;

/* The arguments of the family [owner], by the call of it on the way to the head of
   [ty]; None if that way does not go through it. */
let called_by_family: (Ctx.t, ~owner: t, t) => option(list(t));

/* The first family on the way to the head of [ty] that [f] finds something of,
   by its name, before its arguments are put in. */
let find_family: (Ctx.t, t, ~f: t => option('a)) => option('a);

/* Whether [ty] is certain, by its form alone, to be its own [head]. False for a
   tuple, which can have repeated labels to take away. */
let is_own_head: t => bool;

let get_sum_constructors: (Ctx.t, t) => option(sum_map);

let is_syn: t => bool;
/* Exactly Unknown(SynSwitch), without is_syn's look-through. */
let is_syn_switch: t => bool;
let written_unknown: t => bool;
/* TypWalk.somewhere */
let somewhere: (~in_names: bool=?, t => bool, t) => bool;

/* Whether an expected type is only what the form around asks for, and holds
   nothing that the program says: none, a function (of an application), or what
   takes types (of a type application). */
let is_syn_plus: t => bool;

let pretty_print_tvar: TPat.t => string;

/* A type statics worked out, ready to be shown to a reader. It tells an
   entry that takes no label, `(?)`, from one that may still get one, `?`; no
   reader can, so here both are `?`. Only for showing: read back, `((?), Int)`
   would be `(?, Int)`. */
let as_shown: t => t;

/* On normalized types, names refused by an entry shown as `?`, on the
   earlier and later sides of a meet. Empty if anything else differs. */
let mismatched_labels: (Ctx.t, list(t)) => (String.Set.t, String.Set.t);

/* Essentially recreates web/view/Type.re's view_ty but with string output.
   Type variables print apart (see written_apart). For showing to somebody,
   as a type can be cut in it (cut_to_show). */
let pretty_print: t => string;
/* The same for a name given to something: `…` for a type that is long. */
let pretty_print_short: t => string;

/* The elements of a tuple of two or more. Written bare as an argument, in
   `T(a, b)` or `e@<a, b>`, they are that many arguments, so a single tuple
   argument is written in its own parentheses: `T((a, b))`. */
let tuple_elements: t => option(list(TupleEntry.t(t)));

/* Recover the labeled entry from a single-entry tuple argument. */
let entry_of_arg: t => TupleEntry.t(t);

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
