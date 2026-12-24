/* Printing a type as a segment, and naming the tokens it printed as.

   A type is first put into the form it prints in -- applications of written
   type functions reduced (Typ.apply_written_abs), one far
   too long to show cut (Typ.cut_to_show, whatever the settings, as a type
   printed here is shown to somebody), an unknown written as a
   token made a plain unknown (Typ.forget_tokens), Sig desugared to labeled
   tuples, parens inserted as real nodes, every node carrying the ids PadIds
   says printing it consumes, each naming one node. Preparing adds nodes that
   carry tokens of their own, so the ids here name that form, not the type
   passed in. */

open Language;

let typ_to_segment:
  (~settings: ExpToSegment.Settings.t, Typ.t) => Base.segment;

/* Print [typ], with how each type variable token it printed shows, by
   the token's id, as [show] (see Typ.show_vars_in) says: [show] gives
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
