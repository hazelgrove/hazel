/* What the page says of a run, given what the user chose (Sample.Focus): which
   sample each line shows, whether the focus is on it, where a click or an arrow
   on it goes, and the calls on the focus bar. Worked out once for all of them,
   by the table WHAT A LINE SHOWS in ProbeFocus.re; nothing else reads samples to
   answer such a question. */

[@deriving (show({ with_path: false }), sexp, yojson)]
type line = {
  /* the samples that the pin leaves, in the order they were taken */
  samples: list(Sample.t),
  /* which of them the line shows; None is ⊖, or ⍟ if there are none */
  index: option(int),
  /* that one, or if it shows ⊖, the one that a click or an arrow goes to */
  goes_to: option(Sample.t),
  /* it shows the sample that the user chose */
  has_focus: bool,
  /* the up and down arrows stop here */
  is_reachable: bool,
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  focus: Sample.Focus.t,
  /* of each probe with samples */
  lines: Util.Id.Map.t(line),
  /* the call where the user is, under a pin at least the pinned one */
  here: list(Util.Id.t),
  /* the sample that the user chose, if this run has it */
  chosen: option(Sample.t),
  /* Sample.Focus.calls with the functions of this run, and how many of them,
     from the outermost, ran */
  bar: CallStack.t,
  n_ran: int,
  /* the focused call ran: the clicked one, or the one where the bar stands */
  has_focused_call: bool,
  /* the pinned call ran, if there is one */
  has_pinned_call: bool,
};

/* Kept by the identity of the samples, for as long as they are in use. */
let of_run: (Sample.Focus.t, Util.Id.Map.t(list(Sample.t))) => t;

let line: (Util.Id.t, t) => option(line);
let has_focus: (Util.Id.t, t) => bool;

/* How many frames of the samples' stacks have been gone through, for tests. */
let work: ref(int);
