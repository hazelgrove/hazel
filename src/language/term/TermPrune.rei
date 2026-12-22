/* Budget-pruning of runtime values for shipping and display: a value can be a
   giant shared graph (a module value embeds every member's syntax).
   Within-budget values come back physically intact; elisions are holes. */

/* Node count if within [budget], else None. */
let size_within: (int, Exp.t) => option(int);

/* Whether [prune] elided something in the value. */
let has_elision: Exp.t => bool;

/* (pruned, truncated): truncated just when something was elided. */
let prune: (~budget: int, Exp.t) => (Exp.t, bool);

/* [prune], noted in the console when it truncates. */
let prune_noting:
  (~prefix: string=?, ~budget: int, ~purpose: string, Exp.t) => Exp.t;

/* The value with its closures' environments, which are never displayed,
   emptied. */
let prune_closure_envs: Exp.t => Exp.t;
