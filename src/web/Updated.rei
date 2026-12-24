[@deriving (show({ with_path: false }), sexp, yojson)]
type scroll =
  | Never
  | Always
  | IfCaretVisible;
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
  edit: option(UndoStep.edit),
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
    ~edit: option(UndoStep.edit)=?,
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
exception InvalidAction;
let raise_invalid_action: 'a => 'b;
