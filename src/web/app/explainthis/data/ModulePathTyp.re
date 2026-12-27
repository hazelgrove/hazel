open ExplainThisForm;
open Example;

/* The root of a type path that names no type: `M` in `M.T`. */
let module_ref = (name: string): group =>
  singleton({
    id: ModuleRefTyp,
    syntactic_form: [name |> abbreviate |> typ],
    colorings: [],
    expandable_id: None,
    explanation:
      sprintf(
        "`%s` names a module. The path `%s.T` reads the type member `T` from its definition or signature declaration.",
        name,
        name,
      ),
    examples: [],
  });
