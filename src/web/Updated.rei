[@deriving (show({ with_path: false }), sexp, yojson)]
type scroll =
  | Never
  | Always
  | Jump
  | IfCaretVisible;
let merge_scroll: (scroll, scroll) => scroll;
[@deriving (show({ with_path: false }), sexp, yojson)]
type t('a) = {
  model: 'a,
  is_edit: bool,
  recalculate: bool,
  scroll,
  logged: bool,
  historic: bool,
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
