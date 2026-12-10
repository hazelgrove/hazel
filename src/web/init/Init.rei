let empty_cell_editor_persistent:
  (~root: Language.Sort.t) => CellEditor.Model.persistent;
let documentation_slides: list((string, Haz3lcore.PersistentZipper.t));
let startup: Core.Lazy.t(PersistentData.t);
let find_documentation_slide: string => option(CellEditor.Model.persistent);
let default_documentation_slide_name: string => CellEditor.Model.persistent;
let documentation_drv_slides: list((string, DerivationExercise.spec));
let find_documentation_drv_spec: string => option(DerivationExercise.spec);
let documentation_drv_slide_names: unit => list(string);
