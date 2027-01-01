[@deriving (show({ with_path: false }), sexp, yojson)]
type scroll =
  | Never
  | Always
  | IfCaretVisible
  | NewStep(Haz3lcore.CachedSyntax.owner);
let merge_scroll: (scroll, scroll) => scroll;
/* A drag's change of a projector's model. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type drag = {
  id: Util.Id.t,
  before: string,
  after: string,
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type t('a) = {
  model: 'a,
  is_edit: bool,
  recalculate: bool,
  scroll,
  logged: bool,
  historic: bool,
  /* what a historic action is part of, if a drag */
  drag: option(drag),
};
let ( let* ): (t('a), 'a => 'b) => t('b);
let return:
  (
    ~is_edit: bool=?,
    ~recalculate: bool=?,
    ~scroll: scroll=?,
    ~logged: bool=?,
    ~historic: bool=?,
    'a
  ) =>
  t('a);
let return_quiet:
  (
    ~is_edit: bool=?,
    ~recalculate: bool=?,
    ~scroll: scroll=?,
    ~logged: bool=?,
    ~historic: bool=?,
    'a
  ) =>
  t('a);
/* The update as an undo step exactly if what undo would take back, `before` and
   `after` the update, differs. */
let step_if_changed: (('b, 'b) => bool, 'b, 'b, t('a)) => t('a);
exception InvalidAction;
let raise_invalid_action: 'a => 'b;
