let snapshot_text: Segment.t => string;
let migrate_snapshots:
  (list((string, string, bool)), Sexplib.Sexp.t) => Sexplib.Sexp.t;
[@deriving (show({with_path: false}), sexp, yojson)]
type diff = {
  old_text: string,
  new_text: option(string),
};
let skipped_due_to_prior_failure_message: string;
[@deriving (show({with_path: false}), sexp, yojson)]
type tool_result = {
  tool_call: Util.OpenRouter.Reply.Model.tool_call,
  success: bool,
  skipped: bool,
  expanded: bool,
  diff: option(diff),
  before_text: option(string),
  after_text: option(string),
  content: string,
  content_is_payload: bool,
};
let mk_skipped: Util.OpenRouter.Reply.Model.tool_call => tool_result;
let segment_of_text: string => Segment.t;
let segment_of_diff_text: string => Segment.t;
