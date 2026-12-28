/* A probe sits on a whole term, whose own ids say which that is. */

/* Put each probe where the term that has its piece is known, as a list has the
   commas between its brackets. The editor keeps no samples under another id. Of
   two that meet, the one that was on the term stays. */
let settle: Zipper.t => Zipper.t;

/* `seg` as it was read from a text, and its probes. The brackets that reading put
   around the argument of a probe (Segment.probe_argument) stay only where the
   argument would come apart without them. */
let open_groups:
  (~root: Sort.t, Segment.t, list((Id.t, 'a))) =>
  (Segment.t, list((Id.t, 'a)));
