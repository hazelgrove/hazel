/* Mutable arrays, cells, objects and actions: the builtins, their store, and
   its transactions. See BuiltinsAct.re. */

/* the arrays' kinds: a Float32Array, a Uint8Array, an Int32Array */
type kind =
  | F32
  | U8
  | I32;

/* the interpreter's arrays and objects, by handle */
/* Bound or index, if representable as a machine integer. */
let int_of: DHExp.t => option(int);

let arrays: Stdlib.Hashtbl.t(int, (kind, array(float)));
let objects: Stdlib.Hashtbl.t(int, array((string, DHExp.t)));

/* counts each change to the store's tables; an evaluation that saw it change
   keeps no cache entry */
let touches: ref(int);

/* a run of an action stopped (at a hole, or cut off) in the innermost
   transaction */
let note_stop: unit => unit;
/* the store as it was when the innermost transaction began, if a run in it
   stopped. For the host API (#2859) */
let undo_if_stopped: unit => unit;
/* f run with every write it makes put back when it ends */
let dry_run: (unit => 'a) => 'a;
/* a new evaluation's store: empty */
let reset: unit => unit;
/* Number of suspended run_in actions strongly retaining private copies. */
let suspended_scopes: unit => int;
/* Carry private stepper handles across clicks on one cached expression. */
let with_stepper_store: (DHExp.t, unit => 'a) => 'a;
/* f run as a transaction: if a run of an action stops in it, the store is
   left as it was */
let transaction: (unit => 'a) => 'a;

/* the abstract type names the builtins use, for the initial context */
let ctx_entries: list(Ctx.entry);

/* an array handed to the interpreter: its handle and the term naming it */
let adopt: (kind, array(float)) => (int, DHExp.t);

let fns: list(BuiltinsUtil.fn);

/* the builtin that runs a JS(T), a step at a time; no program can name it
   (`%` is not lexable): only the livelit runner calls it, in init and update */
let run_js_name: string;

/* the builtins whose types have type variables, each quantified over them in
   this order */
let poly_vars: list((string, list(string)));
let quantify: Ctx.entry => Ctx.entry;
