/* Printing a type as a segment, and naming the tokens it printed as.

   A type is first put into the form it prints in -- when a context is
   given, `rec` types matching an in-scope alias are abbreviated to that
   alias (see abstract_rec_types), an unknown written as a token made a
   plain unknown (Typ.forget_tokens), Sig desugared to labeled tuples,
   parens inserted as real nodes, every node carrying the ids PadIds says
   printing it consumes, each naming one node. Preparing adds nodes that
   carry tokens of their own, so the ids here name that form, not the type
   passed in. */

open Language;

/* Replaces each `rec X -> ...` with the name of a type alias in scope in
   [ctx] that stands for that exact type (equal up to alpha), so type
   printers show a recursive alias by name (`(Int, List) -> List`) rather
   than unrolled, while keeping hand-written or out-of-scope `rec` types
   in full. For printing only. */
let abstract_rec_types: (Ctx.t, Typ.t) => Typ.t;

/* Like [abstract_rec_types], except that an outermost `rec` is kept whole
   (with recursive types in its body abstracted under its binder). Used
   when showing what a type alias is equal to (`List is equal to rec List
   -> ...` or `List :: rec List -> ...`), which would otherwise collapse
   to `List`. */
let abstract_inner_rec_types: (Ctx.t, Typ.t) => Typ.t;

/* Print [typ] as a segment. When [~ctx] is given, recursive types matching
   an alias in scope are abbreviated (unless [~keep_outer_rec] keeps an
   outermost `rec` whole, for alias definitions). */
let typ_to_segment:
  (
    ~settings: ExpToSegment.Settings.t,
    ~ctx: Ctx.t=?,
    ~keep_outer_rec: bool=?,
    Typ.t
  ) =>
  Base.segment;

/* Print [typ], with how each type variable token it printed shows, by
   the token's id (see Typ.show_vars_in). When [~ctx] is given, recursive
   types matching an alias in scope are abbreviated first (both in [typ]
   and in [~together]), with [~keep_outer_rec] keeping an outermost `rec`
   whole for alias definitions. */
let typ_to_segment_shown:
  (
    ~settings: ExpToSegment.Settings.t,
    ~ctx: Ctx.t=?,
    ~keep_outer_rec: bool=?,
    ~together: list(Typ.t)=?,
    Typ.t
  ) =>
  (Base.segment, Id.Map.t(Typ.shown_var));

/* Print [typ], and report which of its tokens [against] does not account
   for. The segment is the one printing those ids describe: preparing mints
   fresh paren ids, so printing again would not answer to them. When [~ctx]
   is given, recursive types matching an alias in scope are abbreviated. */
let typ_to_segment_with_diff_ids:
  (
    ~settings: ExpToSegment.Settings.t,
    ~ctx: Ctx.t=?,
    ~against: Typ.t,
    Typ.t
  ) =>
  (Base.segment, Id.Set.t);

/* Whether preparing [typ] gives every node the ids printing it consumes, so
   the printer never mints one. Preparing guarantees this. */
let ids_sufficient: (~settings: ExpToSegment.Settings.t, Typ.t) => bool;
