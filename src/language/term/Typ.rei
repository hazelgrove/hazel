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
  | TupLabel
  | Label
  | ExplicitNonlabel
  | Sum
  | List
  | Var
  | Constructor // Constructor does not exist on Typ.term it's being used here as a hack for the cursors inspector
  /* `_` in a type application's argument slot, `T(String, _)`; like
     Constructor, a cls of ExplicitNonlabel by its position */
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
  | ProofOf
  | ProdProjection
  | ProdExtension
  | Sig
  | TypeMember;

include (module type of {
  include TermBase.Typ;
});

let term_of: t => term;

let unwrap: t => (term, term => t);

/* Parens and Projector are transparent: code that inspects the head or
   shape of a type without normalizing it must look through them. */
let strip_wrappers: t => t;

/* The variable that roots a path, such as `M` in `M.T`. */
type path_root = {
  name: TyVar.t,
  /* the left of the path with a type, or another name, in its place */
  replace: t => t,
  rename: TyVar.t => t,
};

/* The root of the path that projects out of the type given, if that is a
   variable, wrapped or not: `M` and `(M)` root `M.T` and `(M).T`. In a
   longer path (`M.P.T`) the left is itself a projection, whose own left is
   asked. Code that treats a path's root apart from a type asks here. */
let path_root: t => option(path_root);

let rep_id: t => Id.t;

let fresh: term => t;

let fresh_atom: Atom.cls => t;

/* fresh assigns a random id, whereas temp assigns Id.invalid, which
   is a lot faster, and since we so often make types and throw them away
   shortly after, it makes sense to use it. */
let temp: term => t;

let all_ids_temp: t => t;

let replace_temp: t => t;

/* ty with each type and type pattern node's ids its own: an id an earlier
   node holds is replaced by a fresh one. With it, the id each fresh id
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

/* Whether a signature that is not closed yet is anywhere in the type
   (TypeDecl.close). */
let has_open_sig: t => bool;

let is_void: t => bool;

[@deriving (show({ with_path: false }), sexp, yojson)]
type source = {
  id: Id.t,
  ty: t,
};

let add_source: (list(Id.t), list(t)) => list(source);

/* Strip location information from a list of sources */
let of_source: list(source) => list(t);

/* Whether a type in a label's place is one: a name or a hole. Anything
   else there is a sort error, left as written. */
let is_label_form: t => bool;
let match_tup_optional_label: t => option((option(string), t));

let match_tup_label: t => option((string, t));

/* The free variables of [ty] but those of [bound], each once: type variables,
   and the values that root its paths (`m` in `m.T`). A binding is named by its
   site, so one name never means both. A closed signature's members bind
   nothing. */
let free_vars: (~bound: list(TyVar.t)=?, t) => list(TyVar.t);

/* The variables free in [ty], or in the arguments of a name that it or a part
   of it was written by (IdTagged.IdTag.called). A binder is chosen apart from
   these, as a substitution goes into such arguments too. */
let mentioned_vars: (~bound: list(TyVar.t)=?, t) => list(TyVar.t);

/* All that how [ty] is shown can depend on: mentioned_vars, and those of the
   names themselves (`M` of `M.T`). */
let shown_vars: (~bound: list(TyVar.t)=?, t) => list(TyVar.t);

/* What [ty] was written by before it was written out: an application of a type
   with names is that of each name. */
let earlier_names: t => list(IdTagged.IdTag.called);

/* What a signature hides shows by its name outside the module, where the
   program still works with its definition: in the casts and the code that are
   left of the module when it runs. So the definition is marked
   (IdTagged.IdTag.called), and what evaluation makes of it stays so. */

/* [def], what a module defines as the type [name] that its signature hides. */
let hidden_as: (t, t) => t;
/* [ty], another form of [from], marked as that is. */
let as_hidden_as: (~from: t, t) => t;
/* Whether [ty] or a type in it is so marked. */
let has_hidden_name: t => bool;
/* [ty] with each type in it that was written by the name [x] marked, where a
   signature now hides what that name is. */
let hide_name: (TyVar.t, t) => t;
/* [ty] where it is the definition itself, in the module that has it. */
let not_hidden: t => t;
/* [ty], a head normal form. If it is marked, so are its parts. */
let with_hidden_parts: t => t;

/* [ty] without the names that it and its parts were written by. What is
   remembered for a type by its hash has none, as they are not in the hash. */
let nameless: t => t;

/* Whether a `?` is in the type, or a hole among the items of a signature, which
   could declare anything. */
let has_unknown: t => bool;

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

/* ty as it is displayed: each unknown that keeps the token it was written
   as (an unbound type name, or an invalid one) made an unknown that keeps
   none. Displayed, the token would read as a type of that name, which a
   bound type shown beside it may be. One that stands for an ill-kinded
   type (ill_kinded) no longer says for which. Terms held as the user wrote
   them (a multihole's, a proof type's) keep theirs. */
let forget_tokens: t => t;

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
   its scope, as bind_tvar would. What still calls it as the term does is the
   expression of a ProofOf type, which resolve_vars leaves: there it has its
   written name. */
let bind_named:
  (Ctx.t, ~name: TyVar.t, ~typ_kind: TypKind.t=?, TPat.t, Ctx.kind) => Ctx.t;

/* Bind each variable in [tp] (single, parenthesized, or multi-binder
   tuple) as an abstract type parameter. With [site] (off by default) it is a
   binder of the program, a `typfun`'s, named by its site as [bind_tvar] names
   one; otherwise it is one of a type's own (`poly`, `rec`, `abs`), which keeps
   the name it is written with, unless ctx binds that: then it is a renaming.
   With [skip_base] a base type's name binds nothing. */
let bind_tpat_abstract:
  (~site: bool=?, ~skip_base: bool=?, Ctx.t, TPat.t) => (Ctx.t, TPat.t);

/* ctx extended with [tp]'s variables as abstract types, of kind Type by
   default, for a binder already named apart from ctx. */
let bind_apart: (~typ_kind: TypKind.t=?, Ctx.t, TPat.t) => Ctx.t;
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

/* One binder list to compare the bodies of two binding forms under where ctx is
   in scope, each form given as its binder and body, with both bodies renamed to
   it. The second form's binders are kept where they can be. None when the forms
   bind different numbers of variables; a single hole takes the other form's. */
let shared_binders: (Ctx.t, TPat.t, t, TPat.t, t) => option((TPat.t, t, t));

/* What the parameters in a type member's name (`Box(a, b)`) bind in its
   definition: ctx extended with them, and the pattern with the names they are
   bound as. */
let bind_member_params: (Ctx.t, TPat.t) => (Ctx.t, TPat.t);

/* The items of a signature as written, each with what it declares for those
   after it: its label, and the name [resolve_vars] gives its mentions. A type
   is declared at its name's pattern, as an alias is, and a value at the item.
   The first item of a name and kind is the member; a later one declares
   nothing. */
let declarations: list(Sig.t) => list((Sig.t, option((string, TyVar.t))));

/* ty, part of a term where ctx is in scope, with each type variable named as
   the binding it refers to: the innermost whose binder the term calls by that
   name (Ctx.lookup_in_term). A path's root may be a value too, and is the
   newest of either kind. A binder inside ty whose name is bound is renamed
   ([bind_tpat_abstract]). A mention of a member of a signature as written
   around it is named by the site that declares the member ([declarations]);
   the member itself keeps its name, which is its label. A name ctx does not
   bind is left as written. The expression of a ProofOf type is resolved when
   statics checks it. Resolving a resolved type changes nothing. */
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
     context, as a type or, for a path's root (`m` in `m.T`), a value. None
     for a builtin, for an unbound name, and for a binder whose id was lost
     (see all_ids_temp). */
  site: option(Id.t),
};

/* [ty], the type of an item of a signature, as it is read inside [by] more
   signatures: its references to members lead as much further out. */
let further_in: (~by: int, t) => t;

/* Whether the written name of a variable means it where a ctx is in scope: a
   later binding can have that name. [root]: read as the root of a path (`M` in
   `M.T`), where a value has the name as well, and not as a type. All that shows
   a type by a name asks this, in the scope of the place it is shown at. */
let reads_as_itself: (Ctx.t, ~root: bool, TyVar.t) => bool;

/* A ctx with the variables a binder binds, for reading the type under it. */
let bind_shown: (Ctx.t, TPat.t) => Ctx.t;

/* An item of a signature, with the scope its types are read in, and the
   variable that mentions of the member it declares are shown as. */
type item_scope = {
  item: Sig.t,
  ctx: Ctx.t,
  member: option(TyVar.t),
};

/* The items of a signature shown where a ctx is in scope. A type is taken to be
   in scope in all of them, so that no name outside is read next to a member of
   that name. A value, which can root a path, is in scope after its own item. A
   member of a closed signature, the [depth]th around the item in the type
   shown, is a variable of its own. */
let item_scopes:
  (~depth: int, Ctx.t, Grammar.signature(IdTagged.IdTag.t)) =>
  list(item_scope);

/* The item that declares the member that a reference with this path starts at. */
let find_declared: (list(item_scope), list(string)) => option(item_scope);

/* A name or a path as written (`T`, `M.T`), without its tokens; None for any
   other type. */
let name_of: t => option(t);

/* For types shown together, [tys], where [ctx] is in scope: how each type
   variable in one of them shows, by the id of each use and each binder. A
   use is read as written where it occurs, under ctx and the binders of the
   type around it, and is tagged when its written name means another
   binding there: one a later binding in ctx or a binder around it
   shadows. A binder is not tagged. A signature's type member is taken to
   scope over the whole signature. Of the names nothing binds that share a
   written name, all but the one written as is are tagged. The types are
   taken as displayed (apply_written_abs), and each node then gets ids of
   its own, in place of the temporary id, Id.invalid, as
   replace_temp gives them, and of ids an earlier node holds, as
   uniquify_ids does: the function returns the type with them, which the
   map names. */
let show_vars_in: (~ctx: Ctx.t=?, list(t), t) => (t, Id.Map.t(shown_var));

/* The variable a type is, if it is one. */
let var_of: t => option(TyVar.t);

/* [x], walked by [map], with each type variable printed as a written
   name, and no binder in [x] printed as a name it does not bind. A type
   member of a signature prints as written. Any other binder does unless a
   variable free in its scope already prints so, or a member of a signature
   where it is used does; then as TyVar.written_apart names it among all of
   [x]'s. A variable with no binder in [x] prints as written, so two such
   renamings of one name print alike: the names in scope where [x] is read
   are not known, and a number could make one of them. Only where a member
   has its name does it print apart, as does an outer signature's member. [exp_binder] gives the type binder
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

/* Whether [ty] is a loop: a recursive type that reduces only to itself, so
   that it stands for no type and no value has it.

   A recursive type is contractive when the head of its definition, with its
   own binder abstract, reduces to a type former or to another variable. The
   reductions are those of [weak_head_normalize] (aliases, projections, beta)
   and the unfolding of recursive families, so writing a loop through an alias
   hides nothing: `type F = F`, `type F(a) = F([a])`, `type F(a) = Id(F(a))`
   and `type G(a) = Fst(a, G(a)) in type F = G(F)` all define loops, while
   that G is contractive, as its head is its parameter.

   Only a contractive type unrolls or unfolds. So [meet], which compares
   recursive types through their unrollings and takes a pair it returns to as
   consistent, has always matched a type former in between, and a loop is
   consistent only with holes and loops.

   Some(binder) when [ty] is a loop, with [binder] the binder its head
   reduces to: the innermost of that name, so the inner one in
   `rec x -> rec x -> x`. A family still unfolding after a fixed number of
   steps counts as a loop. */
let non_contractive: (Ctx.t, t) => option(TPat.t);

/* ctx extended to read [body] under its binder [tp], with the binder and
   body to read: a binder that shadows is first renamed apart from ctx and
   from the body. */
let under_binder: (Ctx.t, TPat.t, t) => (Ctx.t, TPat.t, t);

/* A recursive type by its definition, not reduced: `type T = Either(T, Int)`
   unrolls to `Either(T, Int)`. For what has to see the definition as written;
   to see what a type is, use unfold_recursive. None when it is a loop
   ([non_contractive]). */
let unroll: (Ctx.t, t) => option(t);

/* Beta-reduce the type-level application `fn(arg)` when `fn` is a type
   function (looking through parens). */
let beta: (t, t) => option(t);

/* ty as it is displayed: each application of a written type function
   reduced, so that `(abs a -> [a])(Int)` reads `[Int]`. A module's types have
   such applications where a family is spelled out
   (ModuleHelpers.exported_type). This needs no
   context and expands no name: `Option(Int)`, `M.T(Int)` and a recursive
   family's application stay as they are. */
let apply_written_abs: t => t;

/* The Rec at the head of zero or more type applications. */
let recursive_head: t => option(t);

/* [ty], a recursive type or a recursive family at arguments, unfolded once and
   reduced to its head, which may be recursive again: `F(T(Int), _)` at `Bool`
   unfolds to `F(T(Int), Bool)`. None for a loop ([non_contractive]), which
   does not unfold, and for a type that is not recursive.

   A recursive type is its definition with the type itself for the binder, so
   any type equal to it may stand there. Where [ty] reaches it by a name, the
   name does: `Tree(Int)` unfolds to `+ Leaf + Node(Tree(Int), Int, Tree(Int))`
   and not to its `rec`. The name is ctx's, so it means there what it means in
   a type written there, and leaves its scope as that would. This is not so of
   a member of a module: `M.Tree` unfolds to its `rec`. */
let unfold_once: (Ctx.t, t) => option(t);

/* Type Equality: This coincides with alpha equivalence for normalized types.
   Other types may be equivalent but this will not detect so if they are not normalized. */
let fast_equal: (t, t) => bool;

let fast_equal_with_annotations: (t, t) => bool;

let equal: (t, t) => bool;

let equal_with_annotations: (t, t) => bool;

let project_type: (list(t), string) => option(t);

let product_extension: (list(t), list(t)) => term;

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
  (~duplicate_labels: list(string), list(t)) => list(t);

/* The normal forms found on one way through types in one ctx, to be passed on
   where many types there are reduced: reducing one that takes an entry of a
   recursive tuple type normalizes what is in it. Under a binder of these
   names, [under_names] are those to pass. */
type normal_forms;
let new_normal_forms: unit => normal_forms;
let under_names: (list(TyVar.t), normal_forms) => normal_forms;

/* With [apply] false, only names and projections are followed to the head:
   a type application is left as written, and so is a projection from one.
   A projection `M.T` from a module, or from a type that is a signature, is the
   definition of its type member `T`, read on its own ([sig_members]); from a
   tuple type it is the entry. A reference to a member of the signature around
   ([TypeMember]) is itself a head: nothing here says what it refers to.
   With [recursive_names] true, a name for a recursive type is itself a head,
   so `Tree(Int)` is left as it is. [on_variable] is called where a projection
   from a type variable is taken for `?`: another type can come of it once the
   variable is known. */
let weak_head_normalize:
  (
    ~rec_counter: int=?,
    ~apply: bool=?,
    ~recursive_names: bool=?,
    ~on_variable: unit => unit=?,
    ~forms: normal_forms=?,
    Ctx.t,
    t
  ) =>
  t;
/* The members of a closed signature, each read on its own: a reference to a
   sibling (`this.T`, `this.I.T`) is replaced by the member's definition or,
   given the module path [self] the signature is read through, by the member of
   that path (`self.T`, `self.I.T`). A type the signature hides (`type T`) is
   unknown without [self]: only the path from a module names it. Every reading
   of a member's type goes through here. */
let sig_members:
  (~self: t=?, Grammar.signature(IdTagged.IdTag.t)) => list(Sig.member);

/* The items of a closed signature, each so read. */
let resolved_items:
  (~self: t=?, Grammar.signature(IdTagged.IdTag.t)) => list(Sig.t);

/* A member of a signature: the name it is bound as, and its label. */
type sibling = {
  name: TyVar.t,
  label: string,
  is_type: bool,
};

/* [to_member_refs(~siblings, ty)]: [ty], the type of an item of a signature,
   with each mention of a type or a module in [siblings] made a reference to the
   member by where it is: `T` is `this.T`, and a path `I.T` from the module `I`
   is `this.I.T`. */
let to_member_refs: (~siblings: list(sibling), t) => t;

/* What a type is projected from, itself if it is no projection, and the labels. */
let projected_from_labels:
  (~labels: list(string)=?, t) => (t, list(string));

/* A reference to a sibling member as it reads in the signature: `T`, `I.T`. */
let member_as_written: Grammar.member_ref => t;

/* The signature items a module path denotes, if any, each read on its own. A
   type alias whose expansion is a signature also counts, so `S.T` resolves on
   `type S = { type T = Int }`. */
let path_sig: (Ctx.t, t) => option(ClosedSig.t(Sig.t));

/* That signature as a type, its items as they are: a hidden type is by its name
   in the types of the other items. */
let path_signature: (Ctx.t, t) => option(t);

/* The definition of the type member the path [ty] names (`M.T`), as its
   signature gives it, read on its own. None if it is no path to one. */
let member_definition: (Ctx.t, t) => option(t);

/* What the path [ty] denotes: the definition of the type member it names, or,
   for a path into a tuple type or to nothing, its weak head normal form,
   unknown for nothing. */
let path_definition: (Ctx.t, t) => t;

/* ~expand restricts which alias names get expanded (default: all). Used
   by module lowering to expand only module-LOCAL aliases when a member
   type escapes its scope, keeping global/builtin aliases compact.
   With ~apply false a type application is kept, though not those inside it:
   its callee and arguments are normalized in full.

   Without it, what each name stands for is one object in the result, however
   often the name is used. Records of records are small as such objects, and
   huge as a tree: what goes through a normalized type should take each object
   once (TypWalk), or look no further than it has to. */
let normalize: (~expand: TyVar.t => bool=?, ~apply: bool=?, Ctx.t, t) => t;
/* The labeled tuple type the left of a projection denotes, if any, with
   its root read as [projection] reads it: `P.x` projects a tuple alias `P`
   only while no value named `P` was bound after it. */
let path_prod: (Ctx.t, t) => option(list(t));

let as_sig: (Ctx.t, t) => option(ClosedSig.t(Sig.t));

/* A type that a signature hides, where the signature is what a module is
   checked against: within the module it is the one that the items so far
   define. Until that is asked at an item (define_awaited), the variable
   [stand_in] stands for it. [path]: the labels that lead to it from the
   signature. [arity]: how many parameters it takes. */
type awaited = {
  stand_in: TyVar.t,
  path: list(string),
  arity: int,
};
let awaited_equal: (awaited, awaited) => bool;

/* The items of the signature [ty] is, if it is one, each read on its own within
   a module checked against it, and the hidden types that they mention. */
let sig_in_body: (Ctx.t, t) => option((list(Sig.t), list(awaited)));

/* The type of such an item, read where [ctx] is in scope in the module, with
   what [member], given a label, says that the items so far bind in place of what
   it awaits; unknown where they bind nothing that fits, and then it still
   [awaits] a type. Only what [ty] mentions is asked for. */
type in_body = {
  ty: t,
  awaits: bool,
};
let define_awaited:
  (
    Ctx.t,
    ~member: (~is_type: bool, string) => option(TyVar.t),
    list(awaited),
    t
  ) =>
  in_body;

/* The signature [ty] is, if it is one, its items as they are. */
let head_sig: (Ctx.t, t) => option(Grammar.signature(IdTagged.IdTag.t));

/* The member at the end of the labels, projected from [ty] one by one:
   `ty.I.T`. */
let project: (t, list(string)) => t;

/* The variable a path (`m`, `m.P.T`) starts from; None if [ty] is no path. */
let long_path_root: t => option(TyVar.t);

/* Whether a value of type [ty] is a module: whether its type is a signature. */
let is_module: (Ctx.t, t) => bool;

/* [path], the path of a module (`B.I`), as the module it leads to is named
   where it is a module of its own: `A.I` after `module B = A`. Two paths lead
   to one module if they are equal in this form. */
let canonical_path: (Ctx.t, t) => t;

/* The path of the hidden type [ty] is (`A.T`, where the signature of `A` has
   `type T`), in canonical form; None if it is none. Such a type is a head
   normal form that equals only itself. */
let hidden_path: (Ctx.t, t) => option(t);

/* The parameters of the type function [ty] is as written, a recursive one too;
   none for any other type. */
let written_params: t => list(TPat.t);

/* The parameters of the hidden type [ty] is; None if it is none. */
let hidden_type_params: (Ctx.t, t) => option(list(TPat.t));

/* Whether [path] leads to a module: a variable or a member of one. */
let is_module_path: (Ctx.t, t) => bool;

/* Whether [ty] stands for a recursive type. */
let is_recursive: (Ctx.t, t) => bool;

/* The type of a module, with the types it hides, also in its sub-modules,
   defined where [define] has a definition for the labels that lead to them and
   the parameters they take. A type with none to define is as it was. */
let define_hidden:
  (~define: (~params: list(TPat.t), list(string)) => option(t), Ctx.t, t) =>
  t;

/* Whether [ty] is the type of a module that hides a type, itself or in a
   sub-module. */
let hides: (Ctx.t, t) => bool;

/* The normal form of [ty] with each hidden type unknown, as it is when a program
   runs: then a module has no name, and `type T` is `type T = ?`. */
let erase_hidden: (Ctx.t, t) => t;

/* How the type of a value is made another where the program says so: an
   annotation may leave members out of a module's signature, and hide the
   definitions of its types. */
type coercion = {
  /* The expected type, the types it hides defined as the module defines them.
     The value is cast to it first at run time: its members are checked against
     the definitions before those are hidden. */
  filled: t,
  /* The type the value then has: the expected one, or, if it is not sealed by
     it, [filled]. */
  ty: t,
};

/* [ty], to which a module is cast before it is cast to [hidden_by], with the
   definitions of the types that this hides marked (hidden_as). */
let mark_hidden: (Ctx.t, ~hidden_by: t, t) => t;

/* The coercion of a value of type [from] to [to_], if there is one: of a module,
   or of a tuple of them. Types that meet need none. */
let coerce: (Ctx.t, ~seal: bool, ~from: t, t) => option(coercion);

/* The signature [ty], each type it hides defined as a module of type [from]
   defines it, if that has a definition with as many parameters. */
let fill_hidden: (Ctx.t, ~from: t, t) => t;

/* Whether a signature is written anywhere in the type. */
let has_signature: t => bool;

/* The type of the module [path] leads to, with each type it hides defined as
   its own path, `type T = A.T`, so it is known wherever the module goes. */
let name_hidden: (Ctx.t, ~path: t, t) => t;

/* [ty], found where [inner] is in scope, as read where [outer] is, [inner]
   being [outer] with some values bound: each type path rooted at one of
   those values (`m` in `m.T`) is replaced by what it denotes in [inner], or
   by `?` where it denotes nothing there, so no type names a value outside
   its scope. One to a hidden type denotes only itself (own_hidden). */
let leave_scope: (~inner: Ctx.t, ~outer: Ctx.t, t) => t;

/* leave_scope for a part of a type, where the scope left is that of the values
   the predicate holds of: the paths to hidden types stay, as another part may
   be what gives them a place. */
let reduce_paths_from: (TyVar.t => bool, ~inner: Ctx.t, t) => t;

/* The rest of leave_scope, for the whole type: a hidden type goes with the last
   name of its module. The first type member defined as it then hides it, and
   the other items refer to the member, in whatever order they are, as in
   `{ let x = A.start; module B = A }` where `A` is gone. Anywhere else it is
   `?`. */
let own_hidden: (~inner: Ctx.t, ~outer: Ctx.t, t) => t;

/* Members of a signature a type-level path may continue through
   (`M.P.T`), as a path is read: value members whose type is a
   signature, type members defined as a signature or a labeled tuple, and
   either kind when its type is unknown. */
let sig_module_member_names: (Ctx.t, list(Sig.t)) => list(Var.t);

/* A function inside a type: its type, and the signature members it is
   found under, outermost first (none when the type itself is a function,
   or the function sits in a tuple, list or sum). */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type fun_in = {
  members: list(Var.t),
  ty: t,
};

/* [has_fun] with lazy alias resolution: resolves Var heads on demand
   instead of pre-normalizing the whole type. Rec binders shadow their
   name, so bound occurrences don't re-expand through the outer context. */
let has_fun_up_to_aliases: (~on_visit: t => unit=?, Ctx.t, t) => bool;
/* The first function in [ty], looked for as [has_fun_up_to_aliases] does.
   Functions have no equality, so a type with one in it cannot be compared. */
let fun_in: (~on_visit: t => unit=?, Ctx.t, t) => option(fun_in);

/* Equality up to alias expansion, WITHOUT deep normalization: the decision
   procedure for `fast_equal(normalize(ctx, a), normalize(ctx, b))` that
   expands alias heads lazily, only where the comparison actually reaches
   them (the OCaml/GHC discipline: peel one layer on demand; a compact
   alias meeting itself or its own expansion never unrolls the body).
   Heads are resolved with weak_head_normalize; Rec/Poly binders are
   opened abstract exactly as normalize does, both sides under one
   variable, so what either binder is called does not matter.
   One conservative divergence from the normalize-then-compare original,
   returning false where it might have said true (callers use the result
   to decide ascription-wrapping/marks, where a false negative is safe):
   comparisons deeper than the recursion cap report unequal rather than
   failing. */
let equal_up_to_aliases: (Ctx.t, t, t) => bool;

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

/* The most precise type both denote, if they are consistent. Bounded work:
   two recursive families whose comparison does not end within it do not
   meet. Two signatures meet when they have the same members, in any order,
   but for those a hole among the other's items stands for, and the types of
   each meet, read on their own; the meet lists the first one's members in
   its order. */
let meet: (Ctx.t, t, t) => option(t);

/* REQUIRES NORMALIZED TYPES
   Remove synswitches from t1 by matching against t2 */
let match_synswitch: (t, t) => t;

let meet_all: (~empty: t, Ctx.t, list(t)) => option(t);

let is_consistent: (Ctx.t, t, t) => bool;

/* Whether the first type says all that the second does: it is their meet. As
   types, however the two are written. True is always right; two types whose
   comparison does not end within its limit can be missed. */
let is_more_precise: (Ctx.t, t, t) => bool;

/* What [ty] is once it is seen through recursion: [ty] reduced to its head and
   unfolded (unfold_once) until it is neither a recursive type nor a recursive
   family at arguments, within a bound shared by statics and dynamics. None for
   a loop or past the bound.

   INVARIANT: the head of the result is never recursive, and never an
   application that reduces. Whatever asks for the shape of a type asks here,
   statics through MatchedTyp.head, so that no place decides for itself how far
   to unfold. */
let unfold_recursive: (Ctx.t, t) => option(t);

/* Whether [ty] is certain, by its form alone, to be its own weak head normal
   form and not recursive, so that there is nothing to unfold. False for a
   tuple, which can have duplicate labels to remove. */
let is_own_head: t => bool;

let get_sum_constructors: (Ctx.t, t) => option(sum_map);

let is_syn: t => bool;
/* Exactly Unknown(SynSwitch), without is_syn's look-through. */
let is_syn_switch: t => bool;
let is_unknown: t => bool;

let is_ana_atom: t => option(Atom.cls);

let is_syn_plus: t => bool;

let is_arrow_like: t => bool;

let pretty_print_tvar: TPat.t => string;

/* Essentially recreates web/view/Type.re's view_ty but with string output.
   Type variables print apart (see written_apart_by). */
let pretty_print: t => string;
/* The same for a name given to something: `…` for a type that is long. */
let pretty_print_short: t => string;

/* The elements of a tuple of two or more. Written bare as an argument, in
   `T(a, b)` or `e@<a, b>`, they are that many arguments, so a single tuple
   argument is written in its own parentheses: `T((a, b))`. */
let tuple_elements: t => option(list(t));

/* A labeled argument `a=Int` of `T(a=Int, b)` is the tuple of one label that
   it is in `T(a=Int)`: [arg_of_entry] makes it one, and [entry_of_arg] gives
   the entry back, for the places that list entries. Any other argument is
   returned as it is, also `_=Int`, which is an `Int` as it is in a tuple. */
let arg_of_entry: t => t;
let entry_of_arg: t => t;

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
