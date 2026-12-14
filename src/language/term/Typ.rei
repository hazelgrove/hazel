/* Hazel's types as statics reads them: the type terms of the grammar
   (TermBase.Typ), and what is done with them -- building and inspecting
   them, binding and resolving type variables, substitution, normalizing,
   meet and consistency, and showing them to the user. */

[@deriving (show({with_path: false}), sexp, yojson, enumerate, eq)]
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
  | ProofOf
  | ProdProjection
  | ProdExtension
  | Sig
  | TypeMember
  | Escaped
  | Implicit;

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

let is_void: t => bool;

[@deriving (show({with_path: false}), sexp, yojson)]
type source = {
  id: Id.t,
  ty: t,
};

let add_source: (list(Id.t), list(t)) => list(source);

/* Strip location information from a list of sources */
let of_source: list(source) => list(t);

let match_tup_optional_label: t => option((option(string), t));

let match_tup_label: t => option((string, t));

/* What a substituted name is bound as: a type variable, replaced wherever it
   occurs; a module, replaced only where it roots a path (`m.T`); a
   signature's type member, replaced at its `TypeMember` leaves. [`Type] is
   a name replaced only where it is a type, not where it roots a path. */
type binder = [
  | `TVar
  | `Var
  | `Type
  | `TypeMember
];

/* The free variables of [ty] that substituting for a [binder] would
   replace: every one for a type variable, only path roots for a module,
   only types for [`Type], only `TypeMember` leaves for a type member. A
   closed signature's members bind nothing: see [close]. A path root is
   bound by a written signature's value member, named as written, or by an
   implicit binder, named by its site. */
let free_vars:
  (
    ~binder: binder=?,
    ~bound: list(TyVar.t)=?,
    ~bound_roots: list(TyVar.t)=?,
    t
  ) =>
  list(TyVar.t);

/* Number of Unknown constructors in type AST */
let count_unknowns: t => int;

let contains_unknown: t => bool;

/* Substitution of `s` for the variable `x` names in `ty`: a binding of a
   context, never a binder inside `ty`, which no name refers to (see
   [open_with]). A binder inside `ty` binds no name, so it can capture
   nothing of `s`, and none is renamed.

   A closed signature's items name each other only by `TypeMember` leaves
   (see [close]), which only a `TypeMember` substitution touches, and that
   stops at a nested signature's item declaring the name: the leaves after
   it are that item's. Otherwise the items are substituted into
   independently. */
let subst: (~binder: binder=?, t, TPat.t, t) => t;

/* [ty] with the paths rooted at the module [from] rooted at [to_]
   instead: one binder's mentions read as another's. */
let rename_root: (~from: TyVar.t, ~to_: TyVar.t, t) => t;

/* A type's own binders (rec, forall) are referred to by number, not name
   (TyVar.bound), wherever statics holds the type, so two types that differ
   only in what their binders are called are the same type, and nothing
   put under a binder can be captured by it. The binder keeps its pattern,
   for display.

   [open_with(s, body)]: [body], taken from under its binder, with [s] for
   each reference to that binder: a polymorphic type's body at an argument,
   a recursive type's body at the type itself. Neither [s] nor the type
   [body] came from may refer to a binder outside itself; no type statics
   holds does. */
let open_with: (t, t) => t;

/* [close_over(x, body)]: [body] to go under a binder, with each mention of
   the variable [x] a reference to that binder. */
let close_over: (TyVar.t, t) => t;

/* A binder of a type, opened to walk the body it scopes over with a
   context: in [ctx] the binder's variable is bound, under a name no other
   open binder has; [enter] gives a body of the binder with its references
   to it by that name, so each is looked up in [ctx] as any variable is;
   [leave] gives a type made under the binder its references back, to go
   under the binder again. A binder that names no variable opens to
   nothing. */
type opening =
  pri {
    ctx: Ctx.t,
    enter: t => t,
    leave: t => t,
  };

/* Every walk that carries a context opens each binder it goes under, so
   that no reference by number is ever looked up in a context or moved from
   under its binder. The variable is bound as [kind], abstract unless
   given. */
let open_binder: (~kind: Ctx.kind=?, Ctx.t, TPat.t) => opening;

/* [ty] with its own binders' references by name, as it is displayed: each
   binder keeps the name it is written with, unless a variable free in its
   scope has that name; then it is a renaming of it (TyVar.fresh). */
let named: t => t;

/* A recursive type whose body, under any binders, parentheses, projectors
   and non-labels, is one of its own bound variables: `rec x -> x`,
   `rec x -> (x)`, `rec x -> rec y -> x`. It has no unrolling and stands for
   no type. Some(binder) when [ty] is one, with [binder] the binder its body
   refers to: the innermost of that name, so the inner one in
   `rec x -> rec x -> x`. */
let non_contractive: t => option(TPat.t);

/* ty with each name ctx does not bind replaced by the unknown type, so a
   binding added to ctx later cannot capture it: a type that names no type
   (a value of its name roots paths, but is not a type), and a path root
   that names neither a type nor a value. */
let unbound_to_unknown: (Ctx.t, t) => t;

/* ty as it is displayed: each unknown that keeps the token it was written
   as (an unbound type name, or an invalid one) made an unknown that keeps
   none. Displayed, the token would read as a type of that name, which a
   bound type shown beside it may be. Terms held as the user wrote them (a
   multihole's, a proof type's) keep theirs. */
let forget_tokens: t => t;

/* The name a type binder, written `name` at the pattern `id`, gives its
   mentions: `name` at that site, unless it already names one. */
let named_at: (TyVar.t, Id.t) => TyVar.t;

/* Bind the type variable [tp], a pattern naming [name], over a scope, as
   [kind]. Every binder of an expression binds through here, or through
   bind_named once it is named: it is named by its site (TyVar.at), the
   id of [tp], so no type naming another binding of its written name comes
   to mean this one, and no type naming this one comes to mean another.
   Returns ctx extended, and the name and pattern it is bound as, which
   are what the scope's types name it by. */
let bind_tvar:
  (Ctx.t, ~name: TyVar.t, TPat.t, Ctx.kind) => (Ctx.t, TyVar.t, TPat.t);

/* ctx extended with [tp] bound as [name]: a binder bind_tvar has already
   named. */
let bind_named: (Ctx.t, ~name: TyVar.t, TPat.t, Ctx.kind) => Ctx.t;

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

/* ty, written where ctx is in scope, with each type variable named as the
   binding it refers to. A reference to a binder inside ty, of a `rec` or a
   `forall`, becomes a reference by number (TyVar.bound): the nearest
   binder of that name around it, unless a signature member of the name is
   written nearer. The binder keeps its pattern. A mention of a member of
   a signature written around it is named by the site that declares the
   member, the first of its name and kind in that signature, which is what
   closing the signature binds it as (sig_item_scopes); the member itself
   keeps its name, which is its label. A path's root names a type variable
   only when the newest binding of its name is one. A name nothing binds
   is left as written. The expression of a ProofOf type is resolved when
   statics checks it. Resolving a resolved type changes nothing. */
let resolve_vars: (Ctx.t, t) => t;

/* The binding that `x`, written where ctx is in scope as the root of a
   path (`x` in `x.T`), refers to: the newest type or value of its name,
   as it is bound. None for a name nothing binds. A renaming refers to
   itself. */
let lookup_root: (Ctx.t, TyVar.t) => option(TyVar.t);

/* The type variable that `x`, written where ctx is in scope, refers to:
   the latest one bound under that written name. A renaming refers to
   itself. None when nothing in ctx is bound under `x`. */
let lookup_written: (Ctx.t, TyVar.t) => option(TyVar.t);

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

/* Unroll a recursive type until its head is not a Rec, each body opened
   with the type it is the body of; None when it is non-contractive. */
let unroll: t => option(t);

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

/* The signature items a module path denotes, if any, each independent of
   the others (see `sig_members`). A type alias whose expansion is a
   signature also counts, so `S.T` resolves on `type S = { type T = Int }`. */
let path_sig: (Ctx.t, t) => option(ClosedSig.t(Sig.t));

/* The labeled tuple type the left of a projection denotes, if any, with
   its root read as path_head reads it: `P.x` projects a tuple alias `P`
   only while no value named `P` was bound after it. */
let path_prod: (Ctx.t, t) => option(list(t));

let as_sig: (Ctx.t, t) => option(ClosedSig.t(Sig.t));

/* The signature [ty] is, if it is one, its items as they are. */
let head_sig: (Ctx.t, t) => option(Grammar.signature(IdTagged.IdTag.t));

/* A closed signature's item refers to an earlier type member of the
   signature only by a `TypeMember` leaf; everything else in it is written in
   terms of the context outside the signature. [resolve_type_members(sub)]
   substitutes for the leaves [sub] names. */
let resolve_type_members: (list((string, t)), t) => t;

/* A closed signature's items with their own `TypeMember` leaves resolved:
   to each member's definition, so the items are independent of one another,
   or, given the module path [self] the signature is read through, to the
   member of that path (`self.T`). An abstract member has no definition: it
   is the path's member, [abstract] of its name where given, else `?`. */
let resolved_items:
  (
    ~self: t=?,
    ~abstract: string => t=?,
    ~value: string => option(t)=?,
    Grammar.signature(IdTagged.IdTag.t)
  ) =>
  list(Sig.t);

/* The members of a closed signature, each typed independently of the others
   (or through [self], see `resolved_items`). Every reading of a member's
   type goes through here. */
let sig_members:
  (
    ~self: t=?,
    ~abstract: string => t=?,
    ~value: string => option(t)=?,
    Grammar.signature(IdTagged.IdTag.t)
  ) =>
  list(Sig.member);

/* [ty] read as the type of the module [path]: an abstract type member T of
   its signature is the path's member `path.T`, so that an alias of the
   module shares its abstract types (`module N = M` gives `N.T = M.T`) and a
   member typed by T reads as `path.T`. A signature with no abstract member
   is unchanged. */
let strengthen: (t, ~path: t) => t;

/* Whether a type path is rooted at a module value, as against a signature
   alias or nothing: only such a path names a module whose abstract member
   it could be. */
let module_rooted: (Ctx.t, t) => bool;

/* The roots of every type path in [ty]: the modules, named as written,
   the paths are rooted at. */
let path_roots: t => list(string);

/* What an escaping abstract path becomes where nothing names it: an escaped
   abstract type whose identity comes from a site, or plain unknown, which is
   what a failed implicit resolution wants, since the failure is already
   reported and opacity would only cascade. */
type escape_to =
  | EscapesAt(Id.t)
  | ErasesToUnknown;

/* [ty] read outside the scope of the values [escaping] bind, named as they
   are bound: a type path rooted at one of them (`m.T`) is replaced by what
   it denotes in [ctx], the scope's context, or, where it denotes nothing
   there, by what [escape_to] says: an escaped abstract type identified by
   that site and the path, or plain unknown. */
let avoid: (Ctx.t, ~escape_to: escape_to, ~escaping: list(TyVar.t), t) => t;

/* Give every distinct escaped abstract type in [ty] an id derived from
   [site] and its old id, so each application site sees its own abstract
   types (the generative reading: two calls of the same function return
   incomparable types) while the same site stays stable across statics
   passes, which is what keeps re-checking an elaboration type-equal. */
let freshen_escaped: (~site: Id.t, t) => t;

/* [ty], found where [inner] is in scope, as read where [outer] is, [inner]
   being [outer] with some values bound: no type names one of those values
   outside its scope (avoid), except those [keep] names, which the type
   itself binds (an arrow's implicit binders). */
let leave_scope:
  (
    ~escape_to: escape_to,
    ~keep: list(TyVar.t)=?,
    ~inner: Ctx.t,
    ~outer: Ctx.t,
    t
  ) =>
  t;

/* [ty], read where ctx is in scope, with every path rooted at one of the
   value or module members [roots], bound in ctx, rooted at that member's
   leaf instead: in a closed signature the name means the sibling, and a
   closed item names no sibling by a variable. Such a path survives
   normalization only when the member it reaches is abstract. */
let to_member_roots: (Ctx.t, list(string), t) => t;

/* ==================== Implicit module binders ====================
   `Implicit(mp)` is a component of an arrow domain that binds a module
   variable, with the signature the MPat carries (`?` when unannotated), in
   the later components of the domain and in the codomain. Everywhere else
   the component behaves as its signature. */

/* The signature an implicit binder's pattern carries, `?` when it is
   unannotated or no binder. */
let implicit_sig: MPat.t => t;

let strip_parens: t => t;

/* The binder a domain component introduces, if it is an implicit one:
   named by its site, as the pattern binds it and as resolve_vars names
   its mentions. */
let component_binder: t => option((TyVar.t, t));

/* The top-level components of an arrow domain: a tuple's items, else the
   domain itself. */
let dom_items: t => list(t);

/* The implicit binders of an arrow domain, in order. */
let implicit_binders: t => list((TyVar.t, t));

let has_implicit_binders: t => bool;

let binder_names: list((TyVar.t, t)) => list(TyVar.t);

/* An implicit binder binds its site-named variable as a module of its
   signature for the later components of the domain and the codomain. */
let bind_implicit: (Ctx.t, (TyVar.t, t)) => Ctx.t;

/* [bs] bound in order. */
let bind_implicits: (Ctx.t, list((TyVar.t, t))) => Ctx.t;

/* Members of a signature a type-level path may continue through
   (`M.P.T`), as path_head reads them: value members whose type is a
   signature, type members defined as a signature or a labeled tuple, and
   either kind when its type is unknown. */
let sig_module_member_names: (Ctx.t, list(Sig.t)) => list(Var.t);

let weak_head_normalize: (Ctx.t, t) => t;

/* ~expand restricts which alias names get expanded (default: all): a
   signature's expectations expand only the type names the module body
   declares, keeping outer aliases as written. */
let normalize:
  (~rec_counter: int=?, ~expand: TyVar.t => bool=?, Ctx.t, t) => t;

/* A function inside a type: its type, and the signature members it is
   found under, outermost first (none when the type itself is a function,
   or the function sits in a tuple, list or sum). */
[@deriving (show({with_path: false}), sexp, yojson, eq)]
type fun_in = {
  members: list(Var.t),
  ty: t,
};

/* The first function in [ty], resolving aliases on demand rather than
   normalizing the whole type. A Rec binder is opened abstract, so bound
   occurrences don't re-expand. Functions have no equality, so a type with
   one in it cannot be compared. */
let fun_in: (Ctx.t, t) => option(fun_in);

/* A signature item's closed form, or why it has none and binds nothing. */
type sig_item_closed =
  | Item(Sig.t)
  /* Repeats an earlier member's name and kind; the first is the member. */
  | Duplicate(Sig.member)
  /* A `let` whose pattern names no member. */
  | NotAName;

/* An item of a signature as written, its closed form, and the context it is
   read in: the one outside the signature extended with the earlier members,
   closed. */
type sig_item_scope =
  pri {
    written: Sig.t,
    closed: sig_item_closed,
    ctx: Ctx.t,
  };

/* The closed items of [scopes], as a closed signature. */
let closed_of_scopes: list(sig_item_scope) => ClosedSig.t(Sig.t);

/* [ty] with every signature in it closed: each member's type written in
   terms of the context outside its signature, except for an earlier type
   member, which it names by a `TypeMember` leaf. Signature items are
   written sequentially: a later item may mention an earlier type member by
   name or root a path at an earlier module member, and a type member's
   name is in scope in its own definition. Closing turns a mention of an
   earlier type member into its leaf, resolves paths rooted at earlier
   module members, makes a self-mentioning type member recursive, and
   expands an outer alias named like a later type member, so no `Var` in a
   member type means a sibling and no substitution can capture one. Every
   signature type statics works with is closed, here, when it is read from
   the syntax. */
let close: (Ctx.t, t) => t;

/* [ty], read where ctx is in scope, with each type member [labels] names,
   declared earlier in a signature or module and bound in ctx, read as its
   `TypeMember` leaf. */
let to_type_members: (Ctx.t, list(string), t) => t;

/* The type an alias [tp] defined as [def] stands for: [def] closed with
   the alias's own name abstract, then recursive as recursive_def says. */
let alias_def: (Ctx.t, TPat.t, t) => t;

/* Each item of a signature written where ctx is in scope, read in order:
   see sig_item_scope. */
let sig_item_scopes: (Ctx.t, list(Sig.t)) => list(sig_item_scope);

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
   and Plain, with [def] standing as written, otherwise. The `rec` binds
   a variable of its own, written as the alias is, which [def]'s mentions
   of the alias become: the alias is a binding in the context and the
   `rec` a binder in a type, and a type under that binder may still name
   the alias.
   `type T = T` is Recursive, with the non-contractive `rec T -> T`. Only
   [def]'s own free variables are read, so a definition reaching the alias
   through another alias, as in `type y = x in type x = y`, is Plain. */
[@deriving show({with_path: false})]
type alias_def =
  | Plain
  | Recursive(t);

let recursive_def: (TPat.t, t) => alias_def;

/* Structural canonicalization WITHOUT alias expansion: desugars Sig,
   computes tuple projections/extensions, dedups labels, strips wrapper
   noise — but leaves every alias compact. This is the right form for
   types EMBEDDED into elaborations (ascriptions, recorded elab_syn_ty):
   they only need to be resolvable in ctx, and expanding them is what
   made large-sum programs quadratically slow downstream. */
let canonicalize: (Ctx.t, t) => t;

/* [seen] holds the (recursive type, other type) pairs being met through an
   unrolling on the way here. */
let meet: (~seen: list((t, t))=?, Ctx.t, t, t) => option(t);

/* Coercive subtyping `from ≲ to_`, checked only at coercion sites: an
   ascription, an annotated binder, an application argument. Consistency, or,
   structurally through tuple components, a signature with more members than
   `to_` declares; the runtime coercion is the sealing cast in Ascriptions.re.
   Returns the coerced expression's type: the meet, or the sealed signature.
   Everywhere else the relation is `meet`. */
let coercion: (Ctx.t, ~from: t, ~to_: t) => option(t);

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

let is_ana_atom: t => option(Atom.cls);

let is_syn_plus: t => bool;

let is_arrow_like: t => bool;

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
