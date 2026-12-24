/* TRIAL (thrown away). node two_names.bc.js OUT KIND [FILE...]
   KIND: slides, tutorials, exercises, or files (each FILE one program). */
open Haz3lcore;
open Language;

let term_of = (z: Zipper.t): Exp.t =>
  MakeTerm.from_zip_for_sem(z, ~root=Exp).term;

let check = (source: string, e: Exp.t): unit => {
  TwoNamesTrial.source := source;
  ignore(StandaloneProgram.statics_and_elab(e));
};

let together = (zs: list(Zipper.t)): Exp.t =>
  List.map(zs, ~f=term_of) |> List.reduce_exn(~f=Web.EditorUtil.append_exp);

let slides = () => {
  List.iter(Web.Init.documentation_slides, ~f=((name, slide)) =>
    check(name, term_of(PersistentZipper.unpersist(slide, ~root=Exp)))
  );
  List.iter(Web.Init.documentation_drv_slides, ~f=((name, spec)) =>
    check(name, together([spec.prelude, spec.setup]))
  );
};

let tutorials = () =>
  List.iter(
    Web.TutorialText.all,
    ~f=(spec: Web.Tutorial.spec) => {
      let tests = spec.hidden_tests.tests;
      check(spec.title ++ " (code)", together([spec.your_impl, tests]));
      Option.iter(spec.solution, ~f=solution =>
        check(spec.title ++ " (solution)", together([solution, tests]))
      );
    },
  );

let exercises = () =>
  List.iter(Web.Specs.specs, ~f=exercise =>
    switch (exercise) {
    | Web.Exercise.Code(spec) =>
      let with_ = impl =>
        together([
          spec.prelude,
          impl,
          spec.your_tests.tests,
          spec.hidden_tests.tests,
        ]);
      check(spec.title ++ " (code)", with_(spec.your_impl));
      check(spec.title ++ " (solution)", with_(spec.correct_impl));
      List.iteri(spec.hidden_bugs, ~f=(i, bug) =>
        check(
          spec.title ++ " (bug " ++ Int.to_string(i) ++ ")",
          with_(bug.impl),
        )
      );
    | Derivation(spec) =>
      check(spec.title, together([spec.prelude, spec.setup]))
    | Theorem(spec) =>
      check(spec.title, together([spec.prelude, spec.lemmas, spec.theorem]))
    }
  );

let files =
  List.iter(~f=path => {
    let text =
      Stdlib.In_channel.with_open_bin(path, Stdlib.In_channel.input_all);
    switch (
      Util.StringUtil.trim_leading(text)
      |> PersistentZipper.parse_text(~source="two_names", ~root=Exp)
    ) {
    | None => failwith("does not parse: " ++ path)
    | Some(z) => check(path, term_of(z))
    };
  });

let () =
  switch (Array.to_list(Stdlib.Sys.argv)) {
  | [_, out, kind, ...paths] =>
    TwoNamesTrial.start(out);
    if (String.equal(kind, "debug")) {
      let old = Statics.observe^;
      Statics.observe :=
        (
          (e, m) => {
            old(e, m);
            Id.Map.iteri(m, ~f=(~key as _, ~data: Info.t) =>
              switch (data) {
              | InfoExp({
                  user_term: { term: ListLit(_) | Dot(_), _ } as t,
                  elab_syn_ty: ty,
                  ctx,
                  _,
                }) =>
                Stdlib.print_endline(
                  TwoNamesTrial.text(t) ++ " : " ++ Typ.show(ty),
                );
                Stdlib.print_endline(
                  "  DEF " ++ Typ.show(Typ.path_definition(ctx, ty)),
                );
              | _ => ()
              }
            );
          }
        );
    };
    switch (kind) {
    | "slides" => slides()
    | "tutorials" => tutorials()
    | "exercises" => exercises()
    | "debug"
    | "files" => files(paths)
    | _ => failwith("which programs? " ++ kind)
    };
  | _ => failwith("usage: two_names OUT KIND [FILE...]")
  };
