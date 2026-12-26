open Haz3lcore;
open Util;

[@deriving (show({ with_path: false }), sexp, yojson)]
type code = {
  editor: CellEditor.Model.t,
  agent: AgentModel.Model.t,
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type kind =
  | Code(code)
  | Drv(DerivationExerciseMode.Model.t);

/* Lazy hydration: boot builds a full editor (parse + statics cache +
   agent state) for the CURRENT slide only; every other slide is a
   blank placeholder with [dormant] set, swapped for the real slide on
   first switch (SlideStore.hydrate_current). SlideStore.save_slide refuses
   to write a dormant placeholder over the stored slide. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  name: string,
  kind,
  dormant: bool,
};

let mk_code = (~name, ~editor, ~agent=AgentUtils.init(), ()): t => {
  name,
  kind:
    Code({
      editor,
      agent,
    }),
  dormant: false,
};

let blank_editor = () =>
  CellEditor.Model.mk(Editor.Model.mk(Zipper.init(), ~root=Exp));

let blank_code = name => mk_code(~name, ~editor=blank_editor(), ());

let dormant_code = (name: string): t => {
  ...blank_code(name),
  dormant: true,
};

let mk_drv = (~settings, name: string, spec: DerivationExercise.spec): t => {
  name,
  kind:
    Drv(
      DerivationExerciseMode.Model.of_spec(
        ~settings,
        ~instructor_mode=false,
        spec,
      ),
    ),
  dormant: false,
};

let blank_drv = (~settings, name: string): t =>
  mk_drv(
    ~settings,
    name,
    DerivationExercise.blank_spec(~title=name, ~module_name=name),
  );
