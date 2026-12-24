/* The syntax of actions, as calls of the action builtins (BuiltinsAct); see
   ActSugar.re. */

/* m is an action by its form: a call of an action builtin, by its name or
   the syntax's, or one in parentheses */
let is_action: Exp.t => bool;

/* let p <- m in e */
let let_bind: (Pat.t, Exp.t, Exp.t) => Exp.term;

/* m; e, m an action */
let seq_bind: (Exp.t, Exp.t) => Exp.term;

/* a[i], read */
let index: (Exp.t, Exp.t) => Exp.term;

/* c := v */
let assign: (Exp.t, Exp.t) => Exp.term;

/* a[i] read: its cell, which a[i] := v writes */
let cell_of_index: Exp.t => option(Exp.t);

/* A term as the syntax that builds it */
type view =
  | LetBind(Pat.t, Exp.t, Exp.t) /* p, m, e */
  | SeqBind(Exp.t, Exp.t) /* m, e */
  | Index(Exp.t, Exp.t) /* a, i */
  | AssignIndex(Exp.t, Exp.t, Exp.t, Exp.t) /* the cell a[i] names, a, i, v */
  | Assign(Exp.t, Exp.t); /* c, v */

let view: Exp.t => option(view);

/* The places of the syntax's parts, for a printer's parentheses */
type place =
  | LetDef
  | LetBody
  | SeqLeft
  | SeqRight
  | IndexArray
  | IndexIndex
  | AssignLeft
  | AssignRight;

/* e (view(e) is Some) with its parts mapped, each told its place */
let map_parts:
  (~exp: (place, Exp.t) => Exp.t, ~pat: Pat.t => Pat.t, Exp.t) => Exp.t;
