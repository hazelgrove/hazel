/* A definition at its declared model, action and expansion types. */
let def:
  (
    ~name: string=?,
    ~types: string=?,
    ~init: string=?,
    ~update: string=?,
    ~view: string=?,
    ~expand: string=?,
    string
  ) =>
  string;

/* Source before the edit. Only expand contains old_literal. The two
   answers are for the whole program. When has_stable, editing the unique
   47 to 48 changes the result by one without changing the livelit. */
type edit = {
  src: string,
  name: string,
  old_literal: int,
  new_literal: int,
  before: string,
  after: string,
  has_stable: bool,
};
let edits: QCheck.Gen.t(edit);

/* Keep the existing source generator for nineteen draws in twenty. */
let among: QCheck.Gen.t(string) => QCheck.Gen.t(string);
