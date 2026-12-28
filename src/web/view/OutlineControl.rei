type t;
let create: (~folded: list(Util.Id.t), unit) => t;
/* Only the folds are saved, separately from the program. */
let folded: t => list(Util.Id.t);
let toggle: (t, Util.Id.t) => unit;
let view:
  (
    ~globals: Globals.t,
    ~problems: Haz3lcore.ProblemCollection.problem_collection,
    ~zoom: Util.Id.t => Ui_effect.t(unit),
    ~open_cell: Util.Id.t => Ui_effect.t(unit),
    ~edit: CodeEditable.Update.t => Ui_effect.t(unit),
    ~toggle: Util.Id.t => Ui_effect.t(unit),
    CellEditor.Model.t,
    Lazy.t(t)
  ) =>
  Virtual_dom.Vdom.Node.t;
