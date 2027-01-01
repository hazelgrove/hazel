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
  /* the call where the user is, under a pin the pinned one or one inside it or
     its arguments */
  here: list(Util.Id.t),
  /* the call that they clicked where it is called, which is here */
  clicked: option(list(Util.Id.t)),
  /* the sample that the user chose, if this run has it */
  chosen: option(Sample.t),
  /* the steps of that sample, or else those that ran here */
  steps: option((int, int)),
  /* the focus bar: the path to here and beyond, with the functions of this run,
     innermost first, and counted from the outermost, 0, the first call that the
     user can be in (-1 is the top level) and the pinned one, if it is on it */
  bar: CallStack.t,
  bar_from: int,
  bar_pin: option(int),
  /* how many of Sample.Focus.calls ran, from the outermost */
  n_ran: int,
  /* the focus has the chosen sample, or a call that ran: the clicked one, or the
     one where the bar stands, or at the top level one that is remembered */
  is_on_something: bool,
  /* the pinned call ran, if there is one: by a sample, or by the run's word
     (Sample.mk_pinned) */
  has_pinned_call: bool,
};

/* Kept by the identity of the samples, for as long as they are in use. */
let of_run: (Sample.Focus.t, Util.Id.Map.t(list(Sample.t))) => t;

let line: (Util.Id.t, t) => option(line);
let has_focus: (Util.Id.t, t) => bool;

/* How many frames of the samples' stacks and calls of the paths to the focus
   and the pin have been gone through, for tests. */
let work: ref(int);
