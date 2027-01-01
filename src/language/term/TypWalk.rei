/* Going through a type.

   A type can hold one object in many places: a name's definition is one object
   wherever a normal form has it, and an argument wherever it was put. So a type
   written in a few lines, `type R1 = (R0, R0) in type R2 = (R1, R1) in …`, can
   be a few objects and stand for more than there is memory for.

   RULE. What goes through a type takes each object once, and gives one object
   for one. A function of a type is written with one of these, and not as a
   recursion of its own:

   - [somewhere], [free_vars], [each]: a question about a type, or a walk.
   - [once]: a map (TermBase.Typ.map_term), if what [f] makes of a type depends
     on the type only.
   - [visits]: any other recursion, also under binders ([under]).

   A map of expressions leaves their types alone if it is given nothing for them
   (TermBase.Typ.map_term).

   WHAT GOES THROUGH TYPES. test/Test_TypWalk.re counts how often each of these
   looks at a type, at two sizes.

   - Questions, by [somewhere] or a table of their own that lasts: free_vars,
     Typ.has_unknown, may_project, holds_sig, has_synswitch, TypHash.hash,
     TermBase's holds_others (also what FloatLitBits asks first).
   - Walks, by [each]: LabeledTupleStaticsHelpers.labels_in.
   - Maps, by [once]: Typ.all_ids_temp, replace_temp, forget_tokens,
     apply_written_abs, as_shown, resolve_vars (once under each binder, as it names
     binders apart from those around them), TyDiForms.normalize_unknowns.
   - Maps of a term's types, by [once_in_term]: Exp.replace_all_ids,
     DHExp.ty_subst and embedded_ty_vars, ExpToSegment.collect_shard_masks.
     A walk by it: Exp.each_tag.
   - Recursions, by [visits]: Typ.subst, normalize, usage,
     has_fun_up_to_aliases, Kinding.kind_of_typ and erase_kind_errors, Equality,
     with annotations and without, and Typ.match_synswitch
     (what each pair became), Typ.to_member_refs and of_member_refs,
     Naming.called_here (each scope inside a type has a table), the types of a
     program in Statics (resolved_utyp_to_info_map), and by a table
     of theirs size_up_to.
   - What of a module goes through `?`: StaticsBase.at_unknown, by a table that
     lasts and [visits] for each nesting level.
   - Two types side by side, by the hash of each (TypHash): Typ.meet. And one,
     by its hash: LabeledTupleStaticsHelpers.asks_for_labels.
   - The head: Definition.look, which keeps what it found with each part and its
     arguments and goes into no part that is not on the way to the head. Typ.head,
     last_call, folded and get_sum_constructors, MatchedTyp and
     ConstructorStaticsHelpers ask it. What is made of the answer for reading is a
     type again, kept for each scope (TypNormal.normal_forms_in). Finding the kind of an
     application also takes the kinds of all its arguments.
   - All parts of a type, reduced, each part once for each of its arguments:
     Definition.needs, obstacle and hides, and Question.
   - One substitution: Typ.beta, and TypDeferral.expand, which looks for the names
     in the arguments.
   - Written text, on purpose place by place, as each place has ids or a name of
     its own and the text is as long as that: Typ.uniquify_ids, all_ids, diff,
     show_vars_in, written_apart (which passes over a type that names no
     variable), pretty_print, resolve_vars's signatures, Abbreviate,
     TypToSegment and ExpToSegment. What is shown to somebody is cut first
     (Typ.cut_to_show), and what goes into a program is as it was written. For a
     name given to something at run time
     there is Typ.pretty_print_short. */

type t = TermBase.Typ.t;

/* The types [ty] is made of, those of a signature's items among them. A label
   is no such part. */
let parts: t => list(t);
/* A stable expression in a type. The continuation descends through
   its value positions. [in_type] handles embedded type annotations.
   [written] reads applications in a receiver before name resolution. */
let map_value_path:
  (~written: bool=?, ~in_type: t => t=?, (t => t, t) => t, t) => t;
/* [dot] chooses the node whose annotation a module selection receives, and [view]
   the same for an ascription. [other] says what stands for a part that is no path;
   without it there is no expression. */
let as_expression:
  (
    ~dot: t => t=?,
    ~view: t => t=?,
    ~other: t => result(TermBase.Exp.t, t)=?,
    ~root: TyVar.t => string=?,
    ~in_type: t => t=?,
    ~annotation: t => IdTagged.IdTag.t=?,
    t
  ) =>
  result(TermBase.Exp.t, t);
let find_root: (~f: TyVar.t => bool, t) => option(TyVar.t);
/* Whether what is known of a thing speaks of the thing itself in it (Grammar's
   [This]). */
let holds_this: t => bool;
/* [f] of what each path in a type or a path starts at, and of the variables. */
let map_roots: (t => t, t) => t;

/* Type arguments and signatures written in a module path. */
let path_types: t => list(t);
let map_path_types: (t => t, t) => t;

/* [ty] with [f] of each of its [parts]; [ty] itself if that changes none. */
let map_parts: (~made: Known.made=?, t => t, t) => t;

/* Number of outer signatures needed to bind the type's member
   references. -1 means there are no references, even local ones. */
let member_depth: t => int;

/* Whether [holds] of [ty] or of a type in it; with [in_names], or in the
   names and arguments these were written by (IdTagged.names).
   Apply once to [holds], then reuse the returned function. */
let somewhere: (~in_names: bool=?, t => bool, t) => bool;

/* A variable, with any number of parentheses or projectors. */
let is_name: t => bool;
let has_module_path: t => bool;

/* The things whose names have ended that a type speaks of, each once, but for
   those that only an entry of one speaks of. */
let hidden_in: t => list(Grammar.hidden(IdTagged.IdTag.t));
/* These and all that their entries speak of. */
let with_entries:
  list(Grammar.hidden(IdTagged.IdTag.t)) =>
  list(Grammar.hidden(IdTagged.IdTag.t));

/* The free variables of [ty], each once, in the order in which they first occur:
   type variables, and the values that root its paths (`m` in `m.T`). A binding is
   named by its site, so one name never means both. In a written signature a type
   equation can also use later types. Closed members bind nothing.

   With [types_only], just those that are types themselves, which can be
   quantified: not the type function `f` in `f(a)` and the module `m` in `m.t`,
   nor any in a type that is displayed as `?` (Typ.ill_kinded). */
let free_vars:
  (~bound: list(TyVar.t)=?, ~types_only: bool=?, t) => list(TyVar.t);

/* The free type names including callees, excluding value path roots. */
let type_dependencies: t => list(TyVar.t);

/* Those of the type of a thing that has ended, and of all that is known of it. */
let free_vars_of_ended: Grammar.hidden(IdTagged.IdTag.t) => list(TyVar.t);

/* Substitution also reaches the arguments of a name. The path by which
   a type was called, unlike an argument, is not itself substituted. */
let substitution_vars: t => list(TyVar.t);

/* The variables free in [ty], or in the paths and arguments of its
   names and those of its parts (IdTagged.names): what a substitution or a
   renaming has to look at, as it goes into such arguments too, where a variable
   can be that the type itself has not, as in `Tag(c)` where
   `type Tag(a) = Int`. */
let mentioned_vars: (~bound: list(TyVar.t)=?, t) => list(TyVar.t);
/* The same in all that is known of the parts of a thing. It is kept with them, so it
   says without a walk whether there is something in them for one that is for some
   names. */
let mentioned_vars_in_parts: Known.parts => list(TyVar.t);
/* Those of [free_vars], [types_only], each with its first use. */
let first_uses: t => list((TyVar.t, t));

/* What was found of each object, on one way through a type. Nothing is kept
   for the first few, as most types are small.

   VALID on that way, in the scope of the names in the object. A name can mean
   one thing outside a binder and another under it: an alias, and the variable
   its own definition binds. So what is found under a binder is kept apart for
   the types its names are in ([under]). For a pair, both types count.

   [visits_keeping]: keeps after that many, from the first with 0, for a map
   that is made anew for each part of a type, such as each signature in it. Each
   would take an object in two places apart, and the parts of the two again. */
type visits('a);
let visits: unit => visits('a);
let visits_keeping: (~after: int) => visits('a);

/* What [find] gives for the type, found once. It may depend on the type, on what
   is the same all the way, and on the variables of [under]. */
let visit: (visits('a), t, unit => 'a) => 'a;

/* The same for a type with another beside it: what each pair gives, found once.
   Most types are beside few others. */
let visit_pair: (visits(list((t, 'a))), t, t, unit => 'a) => 'a;

/* Tables of their own, on the same way: for one with many scopes, each of them
   small. */
let beside: visits('a) => visits('a);
/* For the scope of a binder of these names. What was found of a type without
   them holds inside as outside, and is found once for both. */
let under: (list(TyVar.t), visits('a)) => visits('a);

/* The two halves of [visit], where something else than that is kept: one more
   step, and whether there were enough to keep things; and the table for types
   that are looked at together. */
let is_long: visits('a) => bool;
let table_for: (list(t), visits('a)) => ObjectTable.t(t, 'a);

/* How many types were looked at so far: a step of any [visits], of a
   normalization, of a meet, or of the statics of a written type. Two sizes of one input tell by it how the work
   grows, on any machine alike (test/Test_TypWalk.re). */
let work: ref(int);

/* [f], for Typ.map_term's [f_typ], done once for each object. */
let once: ((t => t, t) => t, t => t, t) => t;
/* As [once], for the types of a whole term, where many casts and lists hold one
   object: each is kept from the first on, and so stays one. */
let once_in_term: ((t => t, t) => t, t => t, t) => t;

/* [f] of [ty] and of each type in it, by [parts]. Visit a tuple entry
   just before its type, even when that type is shared with an earlier entry. */
let each: (~before_entry: TupleEntry.t(t) => unit=?, t => unit, t) => unit;
