/* The work of typing a text, counted by the walks that do it: pieces visited,
   not time. Parser stops the assistant's edits by it. */
let total: ref(int);
let add: int => unit;

/* Included in total. Count separately so other typing work cannot hide
   repeated checks of saved pieces on short inputs. */
let cut_checks: ref(int);
let check_cut: unit => unit;

/* The reference reader never skips work saved by an earlier edit. */
let incremental: unit => bool;
let from_scratch: (unit => 'a) => 'a;

/* Last lookup in a particular immutable map. */
let by_id: ((Util.Id.t, 'map) => 'a, Util.Id.t, 'map) => 'a;
