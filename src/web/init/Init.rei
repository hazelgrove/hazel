let documentation_slides: list((string, Haz3lcore.PersistentZipper.t));
let startup: Core.Lazy.t(PersistentData.t);
let default_documentation_slide_name: string => CellEditor.Model.persistent;
let documentation_drv_slides: list((string, DerivationExercise.spec));
let find_documentation_drv_spec: string => option(DerivationExercise.spec);
let documentation_drv_slide_names: unit => list(string);
let default_slide_name: (string, string) => CellEditor.Model.persistent;
let stored_slide_or_default:
  (string, string, CellEditor.Model.persistent) => CellEditor.Model.persistent;
