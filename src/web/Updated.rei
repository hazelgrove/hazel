[@deriving (show({ with_path: false }), sexp, yojson)]
type scroll =
  | Never
  | Always
  | IfCaretVisible;
let merge_scroll: (scroll, scroll) => scroll;
[@deriving (show({ with_path: false }), sexp, yojson)]
type t('a) = {
  model: 'a,
  is_edit: bool, // Did this action change program semantics?
  save: bool, // Should the editor autosave? (defaults to is_edit)
  recalculate: bool,
  scroll,
  logged: bool,
  historic: bool,
};
let ( let* ): (t('a), 'a => 'b) => t('b);
let return:
  (
    ~is_edit: bool=?,
    ~save: bool=?,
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
    ~save: bool=?,
    ~recalculate: bool=?,
    ~scroll: scroll=?,
    ~logged: bool=?,
    ~historic: bool=?,
    'a
  ) =>
  t('a);
exception InvalidAction;
let raise_invalid_action: 'a => 'b;
