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

   What makes a new object of a part that it has nothing to change in takes that
   from whoever goes through the type next. So the reading of a signature's items
   on their own (Typ.resolved_items) goes through all of them as one, keeps what
   refers to nothing outside it as it is (Typ.furthest_ref), and is done once for
   each signature.

   A map of expressions leaves their types alone if it is given nothing for them
   (TermBase.Typ.map_term).

   WHAT GOES THROUGH TYPES. test/Test_TypWalk.re counts how often each of these
   looks at a type, at two sizes.

   - Questions, by [somewhere] or a table of their own that lasts: free_vars,
     Typ.has_unknown, may_project, holds_sig, has_synswitch, TypHash.hash,
     TermBase's holds_others.
   - Maps, by [once]: Typ.all_ids_temp, replace_temp, forget_tokens,
     apply_written_abs, resolve_vars (once under each binder, as it names
     binders apart from those around them), Exp.replace_all_ids,
     TyDiForms.normalize_unknowns.
   - Recursions, by [visits]: Typ.subst, normalize, usage,
     has_fun_up_to_aliases, Kinding.kind_of_typ and erase_kind_errors, Equality
     and Typ.equal_up_to_aliases (what was found equal, in
     the items of a signature too), Typ.match_synswitch
     (what each pair became), Typ.to_member_refs and of_member_refs,
     Naming.called_here (each scope inside a type has a table), and by a table
     of theirs Typ.reduce_within and size_up_to.
   - What of a module goes through `?`: StaticsBase.at_unknown, by a table that
     lasts and [visits] for each nesting level.
   - Two types side by side, by the hash of each (TypHash): Typ.meet. And one,
     by its hash: LabeledTupleStaticsHelpers.asks_for_labels.
   - The head, step by step: Typ.weak_head_normalize, beta, unfold, unroll,
     unfold_recursive, non_contractive, get_sum_constructors, recursive_spine,
     TypDeferral.expand, MatchedTyp, ConstructorStaticsHelpers. A step can still
     go through a whole type, by one of those above: beta, unfold and unroll
     substitute, expand looks for the names in the arguments, and taking an
     entry of a recursive tuple type normalizes it (Typ.pick_entries). Who
     reduces many types in one ctx passes on what that found
     (Typ.normal_forms). The kind of an application is no such thing: it takes
     those of all its arguments.
   - Written text, on purpose place by place, as each place has ids or a name of
     its own and the text is as long as that: Typ.uniquify_ids, all_ids, diff,
     show_vars_in, written_apart, pretty_print, resolve_vars's signatures,
     Abbreviate, TypToSegment and ExpToSegment, Equality.annotation_trace (two
     terms are compared by Equality.same_annotations, and types with the names
     they were written by by same_with_names: each pair once, [visit_pair]), the
     types of a program in Statics. For a name given to something at run time
     there is Typ.pretty_print_short. */

type t = TermBase.Typ.t;

/* The types [ty] is made of, those of a signature's items among them. A label
   is no such part, and neither are the types in a proof's expression, which
   substitution leaves alone. */
let parts: t => list(t);

/* [ty] with [f] of each of its [parts]; [ty] itself if that changes none. */
let map_parts: (t => t, t) => t;

/* Whether [holds] of [ty] or of a type in it; with [in_names], or in the
   arguments of the names that these were written by (IdTagged.called). Kept for
   good: apply it to [holds] once, and not at each use. */
let somewhere: (~in_names: bool=?, t => bool, t) => bool;

/* The free variables of [ty], each once: type variables, and the values that root
   its paths (`m` in `m.T`). A binding is named by its site, so one name never
   means both. The items of a signature as written scope sequentially; the
   members of a closed one bind nothing. */
let free_vars: (~bound: list(TyVar.t)=?, t) => list(TyVar.t);

/* The variables free in [ty], or in the arguments of a name that it or a part
   of it was written by (IdTagged.IdTag.called): what a substitution or a
   renaming has to look at, as it goes into such arguments too, where a variable
   can be that the type itself has not, as in `Tag(c)` where
   `type Tag(a) = Int`. */
let mentioned_vars: (~bound: list(TyVar.t)=?, t) => list(TyVar.t);

/* What was found of each object, on one way through a type. Nothing is kept
   for the first few, as most types are small.

   VALID on that way, in the scope of the names in the object. A name can mean
   one thing outside a binder and another under it: an alias, and the variable
   its own definition binds. So what is found under a binder is kept apart for
   the types its names are in ([under]). For a pair, both types count.

   [from_the_first]: for a map that is made anew for each part of a type, such
   as each signature in it. Each would take an object in two places apart, and
   the parts of the two again. */
type visits('a);
let visits: (~from_the_first: bool=?, unit) => visits('a);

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
   normalization, or of a meet. Two sizes of one input tell by it how the work
   grows, on any machine alike (test/Test_TypWalk.re). */
let work: ref(int);

/* [f], for Typ.map_term's [f_typ], done once for each object. */
let once: ((t => t, t) => t, t => t, t) => t;

/* [f] of [ty] and of each type in it, by [parts]. */
let each: (t => unit, t) => unit;
