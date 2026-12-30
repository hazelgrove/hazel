/* The load's phases and their times (index.html keeps the list, and shows it
   under the loading screen's hazelnut when the load is slow). */

/* Ends the running phase and starts this one. Nothing happens outside the
   page. */
let phase: string => unit;

/* One phase of a load that is over; [size] is what "downloading" shows beside
   its name, where the browser tells. */
type step = {
  name: string,
  time: Core.Time_ns.Span.t,
  size: option(string),
};

type finished = {
  steps: list(step),
  total: Core.Time_ns.Span.t /* from navigation to the editor's first frame */
};

/* [None] until the first frame, and outside the page. */
let finished: unit => option(finished);
