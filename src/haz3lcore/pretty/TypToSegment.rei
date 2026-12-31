/* Printing a type as a segment, and naming the tokens it printed as.

   A type is first put into the form it prints in -- called by the names it has
   where it is shown (Naming.called_applied), written type functions applied
   (Typ.as_displayed), then an outermost implicit `poly` removed if the
   settings hide it and the type does not read as another one without it in
   the [ctx] given, one far too long to show cut (Typ.cut_to_show, whatever
   the settings, as a type printed here is shown to somebody), an unknown
   written as a token made a plain unknown (Typ.forget_tokens), parens
   inserted as real nodes, every node carrying the ids PadIds says printing it
   consumes, each naming one node. Preparing adds nodes that carry tokens of
   their own, so the ids here name that form, not the type passed in.

   [ctx], what is in scope where the type is shown, says what it is called
   there (Naming.called_here).

   typ_to_segment prints a type so that it reads back. The others are for
   showing a type to a reader (see Typ.as_shown). */

open Language;

let typ_to_segment:
  (~settings: ExpToSegment.Settings.t, ~ctx: Ctx.t, Typ.t) => Base.segment;

/* typ_to_segment of [typ] as shown. */
let typ_to_segment_for_view:
  (~settings: ExpToSegment.Settings.t, ~ctx: Ctx.t, Typ.t) => Base.segment;

/* Print [typ], with how each type variable token it printed shows, by
   the token's id, as [show] (see Naming.show) says: [show] chooses names and gives
   each node ids of its own, which the tokens printing it keep. */
let typ_to_segment_shown:
  (
    ~settings: ExpToSegment.Settings.t,
    ~show: Typ.t => (Typ.t, Id.Map.t(Typ.shown_var)),
    Typ.t
  ) =>
  (Base.segment, Id.Map.t(Typ.shown_var));

/* Print [typ], and report which of its tokens [against] does not account
   for. The segment is the one printing those ids describe: preparing mints
   fresh paren ids, so printing again would not answer to them. */
let typ_to_segment_with_diff_ids:
  (~settings: ExpToSegment.Settings.t, ~ctx: Ctx.t, ~against: Typ.t, Typ.t) =>
  (Base.segment, Id.Set.t);

/* As above, also naming the tokens that [against] does not account for.
   Preparing mints ids, so the diff and the names must use the same segment. */
let shown_with_diff_ids:
  (
    ~against: option((Ctx.t, Typ.t)),
    ~settings: ExpToSegment.Settings.t,
    ~show: Typ.t => (Typ.t, Id.Map.t(Typ.shown_var)),
    Typ.t
  ) =>
  (Base.segment, Id.Map.t(Typ.shown_var), Id.Set.t);

/* Whether preparing [typ] gives every node the ids printing it consumes, so
   the printer never mints one. Preparing guarantees this. */
let ids_sufficient: (~settings: ExpToSegment.Settings.t, Typ.t) => bool;

/* A part of an outline, already named in the scope of the whole. */
let named_to_segment:
  (~already_paren: bool=?, ~settings: ExpToSegment.Settings.t, Typ.t) =>
  Base.segment;
