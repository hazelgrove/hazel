/* One selection of siblings, in source order regardless of click order.
   Into appends to a module literal, including {}. A result can mark the
   end of a block but cannot be taken out of it. */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type place =
  | Before(Id.t)
  | After(Id.t)
  | Into(Id.t);
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type op =
  | Move(place)
  | Duplicate
  | Delete;
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type refusal =
  | Missing
  | NotSiblings
  | Result
  | InsideSelection
  | NoMemberForm
  | NotModule
  | AlreadyThere
  | Incomplete;
let describe: refusal => string;
type change = {
  program: Segment.t,
  focus: option(Id.t),
};
let apply:
  (~root: Sort.t, Segment.t, list(Id.t), op) => Core.result(change, refusal);
/* The next apply can consume an unchanged preview. */
let preview:
  (~root: Sort.t, Segment.t, list(Id.t), op) => Core.result(change, refusal);
