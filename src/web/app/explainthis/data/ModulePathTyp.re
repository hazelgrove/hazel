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
        "`%s` names a module, and the path starting at it reads the module's members: `%s.T` is its type member `T`.",
        name,
        name,
      ),
    examples: [],
  });
