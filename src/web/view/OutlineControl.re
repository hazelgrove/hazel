open Haz3lcore;

/* One instance per code slide. Like its program, it survives a slide
   switch. Nothing here is part of the saved program. */
type t = {
  outline: Outline.cache,
  mutable paths: EntryPath.t,
  panel: OutlineSidebar.cache,
};
let create = () => {
  outline: Outline.create(),
  paths: EntryPath.empty,
  panel: OutlineSidebar.create(),
};

let view = (~globals: Globals.t, cell: CellEditor.Model.t, control) => {
  let editor = cell.editor.editor;
  let entries = Outline.build(control.outline, editor.syntax.segment);
  control.paths = EntryPath.update(control.paths, entries);
  let marked =
    EntryPath.at_caret(control.paths, editor.state.zipper)
    |> List.last
    |> Option.map(~f=(e: Outline.entry) => e.id);
  OutlineSidebar.view(
    ~inject=globals.inject_global,
    ~marked,
    control.panel,
    entries,
  );
};
