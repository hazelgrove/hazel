open Haz3lcore;

let empty_cell_editor_persistent = (~root): CellEditor.Model.persistent => {
  editor:
    Zipper.init()
    |> PersistentZipper.persist
    |> Editor.Model.mk_persistent(~root),
  result: EvalResult.Model.init |> EvalResult.Model.persist,
};

let cell_editor_of_source = (src: string): CellEditor.Model.persistent => {
  editor:
    PersistentZipper.of_slide_text(src)
    |> Editor.Model.mk_persistent(~root=Exp),
  result: EvalResult.Model.init |> EvalResult.Model.persist,
};

let documentation_slides: list((string, PersistentZipper.t)) =
  Docslides.Slides.all_slides @ B2t2.Slides.all_slides;

/* LAZY: the CLI links this module (--linkall) and must not pay the
   all-slides unpersist at module init; the browser forces it on first
   store access. */
let startup: Lazy.t(PersistentData.t) =
  lazy({
    scratch: (
      0,
      [
        ("Scratchpad 1", empty_cell_editor_persistent(~root=Exp)),
        ...List.map(SlicingExamples.all, ~f=((name, src)) =>
             (name, cell_editor_of_source(src))
           ),
      ],
    ),
    documentation: (
      0,
      documentation_slides
      |> List.map(~f=((name, content: PersistentZipper.t)) =>
           (
             name,
             {
               editor: content |> Editor.Model.mk_persistent(~root=Exp),
               result: EvalResult.Model.init |> EvalResult.Model.persist,
             }: CellEditor.Model.persistent,
           )
         ),
    ),
  });

let find_documentation_slide = (name: string) => {
  Lazy.force(startup).documentation
  |> snd
  |> List.find(~f=((n, _)) => String.equal(n, name))
  |> Option.map(~f=snd);
};

let default_documentation_slide_name =
    (name: string): CellEditor.Model.persistent => {
  Option.value_or_thunk(find_documentation_slide(name), ~default=() =>
    empty_cell_editor_persistent(~root=Exp)
  );
};

let find_scratch_slide = (name: string): option(CellEditor.Model.persistent) =>
  Lazy.force(startup).scratch
  |> snd
  |> List.find(~f=((n, _)) => String.equal(n, name))
  |> Option.map(~f=snd);

let default_scratch_slide_name = (name: string): CellEditor.Model.persistent =>
  Option.value_or_thunk(find_scratch_slide(name), ~default=() =>
    empty_cell_editor_persistent(~root=Exp)
  );

let default_slide_name =
    (prefix: string, name: string): CellEditor.Model.persistent =>
  String.equal(prefix, "scratch")
    ? default_scratch_slide_name(name)
    : default_documentation_slide_name(name);

let slide_is_blank = (slide: CellEditor.Model.persistent): bool =>
  String.is_empty(String.strip(slide.editor.zipper.backup_text));

let stored_slide_or_default =
    (prefix: string, name: string, stored: CellEditor.Model.persistent)
    : CellEditor.Model.persistent =>
  slide_is_blank(stored) ? default_slide_name(prefix, name) : stored;

/* Derivation slides included in the Documentation mode under the
   "Derivations" section. The folder prefix makes the slide names split into
   nested dropdowns (matches how "B2T2 / ..." slides work) -- see SlidePath,
   which owns that encoding. */
let documentation_drv_slides: list((string, DerivationExercise.spec)) =
  [
    Ex_Conjunction_Commutativity.exercise,
    Ex_Curried_Function_Derivation.exercise,
    Ex_PairMap_Derivation.exercise,
    Ex_Shadowing_And_Closures.exercise,
    Ex_Type_Validation_Derivation.exercise,
  ]
  |> List.map(~f=(spec: DerivationExercise.spec) =>
       (
         SlidePath.to_string(
           SlidePath.mk(~folders=["Derivations"], spec.title),
         ),
         spec,
       )
     );

let find_documentation_drv_spec =
    (name: string): option(DerivationExercise.spec) =>
  documentation_drv_slides
  |> List.find(~f=((n, _)) => String.equal(n, name))
  |> Option.map(~f=snd);

let documentation_drv_slide_names = (): list(string) =>
  List.map(~f=fst, documentation_drv_slides);
