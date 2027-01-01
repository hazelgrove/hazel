open Util;
open Haz3lcore;

[@deriving (show({ with_path: false }), sexp, yojson)]
type hint = string;

[@deriving (show({ with_path: false }), sexp, yojson)]
type wrong_impl('code) = {
  impl: 'code,
  hint,
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type hidden_tests('code) = {
  tests: 'code,
  hints: list(hint),
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type syntax_test = (hint, SyntaxTest.predicate);

[@deriving (show({ with_path: false }), sexp, yojson)]
type syntax_tests = list(syntax_test);

[@deriving (show({ with_path: false }), sexp, yojson)]
type your_tests('code) = {
  tests: 'code,
  required: int,
  provided: int,
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type point_distribution = {
  test_validation: int,
  mutation_testing: int,
  impl_grading: int,
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type p('code) = {
  id: Id.t,
  title: string,
  module_name: string,
  prompt: string,
  point_distribution,
  prelude: 'code,
  correct_impl: 'code,
  your_tests: your_tests('code),
  your_impl: 'code,
  hidden_bugs: list(wrong_impl('code)),
  hidden_tests: hidden_tests('code),
  syntax_tests,
};

type record = p(Zipper.t);

[@deriving (show({ with_path: false }), sexp, yojson)]
type pos =
  | Prelude
  | CorrectImpl
  | YourTestsValidation
  | YourTestsTesting
  | YourImpl
  | HiddenBugs(int)
  | HiddenTests;

[@deriving (show({ with_path: false }), sexp, yojson)]
type spec = p(Zipper.t);

[@deriving (show({ with_path: false }), sexp, yojson)]
type transitionary_spec = p(string);

let map = (p: p('a), f: 'a => 'b, f_hidden: 'a => 'b): p('b) => {
  {
    id: p.id,
    title: p.title,
    module_name: p.module_name,
    prompt: p.prompt,
    point_distribution: p.point_distribution,
    prelude: f_hidden(p.prelude),
    correct_impl: f_hidden(p.correct_impl),
    your_tests: {
      tests: f(p.your_tests.tests),
      required: p.your_tests.required,
      provided: p.your_tests.provided,
    },
    your_impl: f(p.your_impl),
    hidden_bugs:
      p.hidden_bugs
      |> List.map(~f=wrong_impl => {
           {
             impl: f_hidden(wrong_impl.impl),
             hint: wrong_impl.hint,
           }
         }),
    hidden_tests: {
      tests: f_hidden(p.hidden_tests.tests),
      hints: p.hidden_tests.hints,
    },
    syntax_tests: p.syntax_tests,
  };
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type eds = p(Editor.t);

[@deriving (show({ with_path: false }), sexp, yojson)]
type state = {eds};

/* What is saved of an exercise. What only an instructor can edit is there only
   if it differs from the exercise's own (PersistentZipper.if_changed). */
[@deriving (show({ with_path: false }), sexp, yojson)]
type persistent_state = {
  editors: list((pos, PersistentZipper.t)),
  [@sexp.option]
  title: option(string),
  [@sexp.option]
  hidden_bugs: option(list(wrong_impl(PersistentZipper.t))),
  [@sexp.option]
  prompt: option(string),
  [@sexp.option]
  point_distribution: option(point_distribution),
  [@sexp.option]
  required: option(int),
  [@sexp.option]
  module_name: option(string),
  [@sexp.option]
  syntax_tests: option(list(syntax_test)),
  [@sexp.option]
  hidden_test_hints: option(list(string)),
  // NOTE: Add new fields to record here as new instructor editable features are
  //       implemented, as options, so that an unedited one is left to the
  //       exercise. How they are saved, exported by a student and loaded is in
  //       persist, students_part and unpersist.
  // NOTE: It may be helpful to look at changes made in the mutant-add-delete and title-editor
  //       branches in the Hazel repository to see and understand where changes
  //       were made. It is likely that new implementations of editble features
  //       will follow a similar route.
};

let clamp_idx = (eds: p('a), idx: int) => {
  let length = List.length(eds.hidden_bugs);
  let idx = idx > length - 1 ? idx - 1 : idx;
  idx >= 0 ? Some(idx) : None;
};

let main_editor_of_state = (~selection: pos, eds) =>
  switch (selection) {
  | Prelude => eds.prelude
  | CorrectImpl => eds.correct_impl
  | YourTestsValidation => eds.your_tests.tests
  | YourTestsTesting => eds.your_tests.tests
  | YourImpl => eds.your_impl
  | HiddenBugs(i) =>
    switch (clamp_idx(eds, i)) {
    | Some(idx) => List.nth_exn(eds.hidden_bugs, idx).impl
    | None => eds.your_impl
    }
  | HiddenTests => eds.hidden_tests.tests
  };

let put_main_editor = (~selection: pos, eds: p('a), editor: 'a): p('a) =>
  switch (selection) {
  | Prelude => {
      ...eds,
      prelude: editor,
    }
  | CorrectImpl => {
      ...eds,
      correct_impl: editor,
    }
  | YourTestsValidation
  | YourTestsTesting => {
      ...eds,
      your_tests: {
        ...eds.your_tests,
        tests: editor,
      },
    }
  | YourImpl => {
      ...eds,
      your_impl: editor,
    }
  | HiddenBugs(n) => {
      ...eds,
      hidden_bugs:
        Util.ListUtil.put_nth(
          n,
          {
            ...List.nth_exn(eds.hidden_bugs, n),
            impl: editor,
          },
          eds.hidden_bugs,
        ),
    }
  | HiddenTests => {
      ...eds,
      hidden_tests: {
        ...eds.hidden_tests,
        tests: editor,
      },
    }
  };

let editors = eds =>
  [
    eds.prelude,
    eds.correct_impl,
    eds.your_tests.tests,
    eds.your_tests.tests,
    eds.your_impl,
  ]
  @ List.map(~f=wrong_impl => wrong_impl.impl, eds.hidden_bugs)
  @ [eds.hidden_tests.tests];

/* NOTE: YourTestsValidation is listed before YourTestsTesting because
   they share the same underlying `your_tests.tests` editor, and
   jump-to-tile uses this order to pick a winner for shared ids. Tile
   clicks that target a token in the student's tests should land in the
   "Test Validation" cell rather than the "Implementation Validation"
   one. */
let editor_positions = (eds: p('a)) =>
  [Prelude, CorrectImpl, YourTestsValidation, YourTestsTesting, YourImpl]
  @ List.mapi(~f=(i, _) => HiddenBugs(i), eds.hidden_bugs)
  @ [HiddenTests];

let positioned_editors = state =>
  List.zip_exn(editor_positions(state), editors(state));

[@deriving (show({ with_path: false }), sexp, yojson)]
type persistent_spec = p(PersistentZipper.t);

let of_persistent: persistent_spec => spec = p =>
  map(
    p,
    PersistentZipper.unpersist(~root=Exp),
    PersistentZipper.unpersist(~root=Exp),
  );

let eds_of_spec =
    (
      {
        id,
        title,
        module_name,
        prompt,
        point_distribution,
        prelude,
        correct_impl,
        your_tests,
        your_impl,
        hidden_bugs,
        hidden_tests,
        syntax_tests,
      },
      ~settings as _: Language.CoreSettings.t,
    ) => {
  let editor_of_serialization = Editor.Model.mk(~root=Exp);
  let prelude = editor_of_serialization(prelude);
  let correct_impl = editor_of_serialization(correct_impl);
  let your_tests = {
    let tests = editor_of_serialization(your_tests.tests);
    {
      tests,
      required: your_tests.required,
      provided: your_tests.provided,
    };
  };
  let your_impl = editor_of_serialization(your_impl);
  let hidden_bugs =
    hidden_bugs
    |> List.map(~f=({ impl, hint }) => {
         let impl = editor_of_serialization(impl);
         {
           impl,
           hint,
         };
       });
  let hidden_tests = {
    let { tests, hints } = hidden_tests;
    let tests = editor_of_serialization(tests);
    {
      tests,
      hints,
    };
  };
  {
    id,
    title,
    module_name,
    prompt,
    point_distribution,
    prelude,
    correct_impl,
    your_tests,
    your_impl,
    hidden_bugs,
    hidden_tests,
    syntax_tests,
  };
};

let is_editable = (pos, ~instructor_mode) => {
  switch (pos) {
  | Prelude => instructor_mode
  | CorrectImpl => instructor_mode
  | YourTestsValidation => true
  | YourTestsTesting => true
  | YourImpl => true
  | HiddenBugs(_) => instructor_mode
  | HiddenTests => instructor_mode
  };
};

/* Whether a cell is *rendered* (vs. `is_editable`, which gates editing).
   Drives the Problems sidebar and jump-to-tile. */
let shown_in = (pos, ~instructor_mode) =>
  switch (pos) {
  | Prelude => true
  | _ => is_editable(pos, ~instructor_mode)
  };

let update_exercise_title = ({ eds, _ }: state, new_title: string) => {
  eds: {
    ...eds,
    title: new_title,
  },
};

let add_buggy_impl = (state: state) => {
  let new_buggy_impl = {
    impl: Editor.Model.mk(Zipper.init(), ~root=Exp),
    hint: "No Hint Available",
  };
  {
    eds: {
      ...state.eds,
      hidden_bugs: state.eds.hidden_bugs @ [new_buggy_impl],
    },
  };
};

let delete_buggy_impl = (state: state, index: int) => {
  {
    eds: {
      ...state.eds,
      hidden_bugs:
        List.filteri(~f=(i, _) => i != index, state.eds.hidden_bugs),
    },
  };
};

let update_exercise_prompt = ({ eds }: state, new_prompt: string) => {
  eds: {
    ...eds,
    prompt: new_prompt,
  },
};

let update_test_val_rep = ({ eds }: state, new_test_num: int, new_dist: int) => {
  eds: {
    ...eds,
    your_tests: {
      ...eds.your_tests,
      required: new_test_num < 0 ? 0 : new_test_num,
    },
    point_distribution: {
      ...eds.point_distribution,
      test_validation: new_dist < 0 ? 0 : new_dist,
    },
  },
};

let update_mut_test_rep =
    ({ eds }: state, new_dist: int, new_hints: list(string)) => {
  let updated_bugs =
    List.mapi(
      ~f=
        (i, bug) => {
          let new_hint = List.nth(new_hints, i);
          switch (new_hint) {
          | Some(hint_string) => {
              ...bug,
              hint: hint_string,
            }
          | None => bug
          };
        },
      eds.hidden_bugs,
    );
  {
    eds: {
      ...eds,
      hidden_bugs: updated_bugs,
      point_distribution: {
        ...eds.point_distribution,
        mutation_testing: new_dist < 0 ? 0 : new_dist,
      },
    },
  };
};

let update_impl_grd_rep =
    ({ eds }: state, new_dist: int, new_hints: list(string)) => {
  {
    eds: {
      ...eds,
      hidden_tests: {
        ...eds.hidden_tests,
        hints: new_hints,
      },
      point_distribution: {
        ...eds.point_distribution,
        impl_grading: new_dist < 0 ? 0 : new_dist,
      },
    },
  };
};

let update_syntax_rep = ({ eds }: state, new_hints: list(string)) => {
  eds: {
    ...eds,
    syntax_tests:
      List.mapi(
        ~f=
          (i, (_, predicate)) => {
            let new_hint = List.nth(new_hints, i);
            switch (new_hint) {
            | Some(hint) => (hint, predicate)
            | None => ("No Hint Provided", predicate)
            };
          },
        eds.syntax_tests,
      ),
  },
};

let update_module_name = ({ eds }: state, new_module_name: string) => {
  eds: {
    ...eds,
    module_name: new_module_name,
  },
};

// # Stitching

module TermItem = {
  type t = {
    term: Language.Exp.t,
    editor: Editor.t,
  };
};

module StaticsItem = {
  type t = CachedStatics.t;
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type stitched('a) = {
  test_validation: 'a, // prelude + correct_impl + your_tests
  user_impl: 'a, // prelude + your_impl
  user_tests: 'a, // prelude + your_impl + your_tests
  prelude: 'a, // prelude
  instructor: 'a, // prelude + correct_impl + hidden_tests.tests // TODO only needs to run in instructor mode
  hidden_bugs: list('a), // prelude + hidden_bugs[i].impl + your_tests,
  hidden_tests: 'a,
};

let map_stitched = (f: (pos, 'a) => 'b, s: stitched('a)): stitched('b) => {
  test_validation: f(YourTestsValidation, s.test_validation),
  user_impl: f(YourImpl, s.user_impl),
  user_tests: f(YourTestsTesting, s.user_tests),
  prelude: f(Prelude, s.prelude),
  instructor: f(CorrectImpl, s.instructor),
  hidden_bugs: List.mapi(~f=(i, p) => f(HiddenBugs(i), p), s.hidden_bugs),
  hidden_tests: f(HiddenTests, s.hidden_tests),
};

let get_stitched = (pos, s: stitched('a)): 'a =>
  switch (pos) {
  | YourTestsValidation => s.test_validation
  | YourImpl => s.user_impl
  | YourTestsTesting => s.user_tests
  | Prelude => s.prelude
  | CorrectImpl => s.instructor
  | HiddenBugs(i) => List.nth_exn(s.hidden_bugs, i)
  | HiddenTests => s.hidden_tests
  };

let map2_stitched =
    (f: (pos, 'a, 'b) => 'c, s1: stitched('a), s2: stitched('b))
    : stitched('c) =>
  map_stitched((pos, a) => f(pos, a, get_stitched(pos, s2)), s1);

let put_stitched = (pos, s: stitched('a), x: 'a): stitched('a) =>
  switch (pos) {
  | YourTestsValidation => {
      ...s,
      test_validation: x,
    }
  | YourImpl => {
      ...s,
      user_impl: x,
    }
  | YourTestsTesting => {
      ...s,
      user_tests: x,
    }
  | Prelude => {
      ...s,
      prelude: x,
    }
  | CorrectImpl => {
      ...s,
      instructor: x,
    }
  | HiddenBugs(i) => {
      ...s,
      hidden_bugs: Util.ListUtil.put_nth(i, x, s.hidden_bugs),
    }
  | HiddenTests => {
      ...s,
      hidden_tests: x,
    }
  };

/* The other way: each editor from the cell at its own position, so that none
   can come from a cell with another program. */
let unstitch = (eds: p('a), cells: stitched('a)): p('a) =>
  List.fold(positioned_editors(eds), ~init=eds, ~f=(eds, (pos, _)) =>
    switch (pos) {
    /* shows the editor of YourTestsTesting, but without its samples */
    | YourTestsValidation => eds
    | Prelude
    | CorrectImpl
    | YourTestsTesting
    | YourImpl
    | HiddenBugs(_)
    | HiddenTests =>
      put_main_editor(~selection=pos, eds, get_stitched(pos, cells))
    }
  );

let wrap_filter =
    (act: Language.FilterAction.action, term: Language.Exp.t): Language.Exp.t => {
  term:
    Filter(
      Filter({
        act: Language.FilterAction.(act, One),
        pat: {
          term:
            Constructor(
              "$e",
              Some(Some(Unknown(Internal) |> Language.Typ.fresh)),
            ),
          annotation: Language.IdTagged.IdTag.fresh(),
        },
      }),
      term,
    ),
  annotation: Language.IdTagged.IdTag.fresh(),
};

let wrap = (term, editor: Editor.t): TermItem.t => {
  term,
  editor,
};

let term_of = (editor: Editor.t): Language.Exp.t =>
  MakeTerm.from_zip_for_sem(editor.state.zipper, ~root=editor.root).term;

let stitch3 = (ed1: Editor.t, ed2: Editor.t, ed3: Editor.t) =>
  EditorUtil.append_exp(
    EditorUtil.append_exp(term_of(ed1), term_of(ed2)),
    term_of(ed3),
  );

let stitch_term = (eds: p('a)): stitched(TermItem.t) => {
  let instructor =
    stitch3(eds.prelude, eds.correct_impl, eds.hidden_tests.tests);
  let user_impl_term = {
    let your_impl_term =
      eds.your_impl |> term_of |> wrap_filter(Language.FilterAction.Step);
    let prelude_term =
      eds.prelude |> term_of |> wrap_filter(Language.FilterAction.Eval);
    EditorUtil.append_exp(prelude_term, your_impl_term);
  };
  let test_validation_term =
    stitch3(eds.prelude, eds.correct_impl, eds.your_tests.tests);
  let user_tests_term =
    EditorUtil.append_exp(user_impl_term, term_of(eds.your_tests.tests));
  let hidden_tests_term =
    EditorUtil.append_exp(user_impl_term, term_of(eds.hidden_tests.tests));
  {
    test_validation: wrap(test_validation_term, eds.your_tests.tests),
    /* Passing tests term to user_impl so probes in impl reflect tests: */
    //user_impl: wrap(user_impl_term, eds.your_impl),
    user_impl: wrap(user_tests_term, eds.your_impl),
    user_tests: wrap(user_tests_term, eds.your_tests.tests),
    // instructor works here as long as you don't shadow anything in the prelude
    prelude: wrap(instructor, eds.prelude),
    instructor: wrap(instructor, eds.correct_impl),
    hidden_bugs:
      List.map(
        ~f=
          (t): TermItem.t =>
            wrap(stitch3(eds.prelude, t.impl, eds.your_tests.tests), t.impl),
        eds.hidden_bugs,
      ),
    hidden_tests: wrap(hidden_tests_term, eds.hidden_tests.tests),
  };
};

let prelude_key = "prelude";
let test_validation_key = "test_validation";
let user_impl_key = "user_impl";
let user_tests_key = "user_tests";
let instructor_key = "instructor";
let hidden_bugs_key = n => "hidden_bugs_" ++ string_of_int(n);
let hidden_tests_key = "hidden_tests";

let key_for_statics = (pos: pos): string =>
  switch (pos) {
  | Prelude => prelude_key
  | CorrectImpl => instructor_key
  | YourTestsValidation => test_validation_key
  | YourTestsTesting => user_tests_key
  | YourImpl => user_impl_key
  | HiddenBugs(idx) => hidden_bugs_key(idx)
  | HiddenTests => hidden_tests_key
  };

let pos_of_key = (key: string): pos =>
  switch () {
  | _ when String.equal(key, prelude_key) => Prelude
  | _ when String.equal(key, test_validation_key) => YourTestsValidation
  | _ when String.equal(key, user_impl_key) => YourImpl
  | _ when String.equal(key, user_tests_key) => YourTestsTesting
  | _ when String.equal(key, instructor_key) => CorrectImpl
  | _ when String.is_prefix(key, ~prefix="hidden_bugs_") =>
    let n =
      String.sub(
        key,
        ~pos=String.length("hidden_bugs_"),
        ~len=String.length(key) - String.length("hidden_bugs_"),
      );
    HiddenBugs(int_of_string(n));
  | _ when String.equal(key, hidden_tests_key) => HiddenTests
  | _ => failwith("invalid key")
  };

// // Module Export

let editor_pp = (fmt, editor: Editor.t) => {
  let zipper = editor.state.zipper;
  /* Reset non-persistable refractor state before serialization.
   * See Refractors.for_serialization - keeps manuals, resets multis/sample_focus. */
  let zipper = Zipper.update_refractors(zipper, Refractors.for_serialization);
  let serialization = Zipper.show(zipper);
  Format.pp_print_string(fmt, serialization);
};

let export_module = ({ eds, _ }: state) => {
  let prefix = "let exercise: Exercise.t = Code\n";
  let record = show_p(editor_pp, eds);
  let data = prefix ++ record ++ "\n";
  data;
};

let transitionary_editor_pp = (fmt, editor: Editor.t) => {
  let zipper = editor.state.zipper;
  let code = PersistentZipper.to_string(zipper);
  Format.pp_print_string(fmt, "\"" ++ String.escaped(code) ++ "\"");
};

let export_transitionary_module = (_module_name, { eds, _ }: state) => {
  let prefix = "let exercise: Exercise.t = Code (CodeExercise.transition(";
  let record = show_p(transitionary_editor_pp, eds);
  let data = prefix ++ record ++ "))\n";
  data;
};

let blank_spec =
    (
      ~title,
      ~module_name,
      ~point_distribution,
      ~required_tests,
      ~provided_tests,
      ~num_wrong_impls,
    )
    : spec => {
  let prelude = Zipper.init();
  let correct_impl = Zipper.init();
  let your_tests_tests = Zipper.init();
  let your_impl = Zipper.init();
  let hidden_bugs =
    List.init(
      num_wrong_impls,
      ~f=i => {
        let zipper = Zipper.init();
        {
          impl: zipper,
          hint: "TODO: hint " ++ string_of_int(i),
        };
      },
    );
  let hidden_tests_tests = Zipper.init();
  {
    id: Id.mk(),
    title,
    module_name,
    prompt: "",
    point_distribution,
    prelude,
    correct_impl,
    your_tests: {
      tests: your_tests_tests,
      required: required_tests,
      provided: provided_tests,
    },
    your_impl,
    hidden_bugs,
    hidden_tests: {
      tests: hidden_tests_tests,
      hints: [],
    },
    syntax_tests: [],
  };
};

/* Instructor mode decides what is shown and can be edited, not what is
   saved. Mutants are saved in `hidden_bugs`. */
let persist = (state: state, ~spec: spec) => {
  let zippers =
    positioned_editors(state.eds)
    |> List.filter_map(~f=((pos, editor: Editor.t)) => {
         let zipper = editor.state.zipper;
         (
           switch (pos) {
           /* Validation and testing display the same tests editor. */
           | YourTestsTesting
           | HiddenBugs(_) => None
           | Prelude
           | CorrectImpl
           | HiddenTests
           | YourTestsValidation
           | YourImpl =>
             PersistentZipper.persist_changed(
               ~text_only=is_editable(pos, ~instructor_mode=false),
               ~original=main_editor_of_state(~selection=pos, spec),
               zipper,
             )
           }
         )
         |> Option.map(~f=persisted => (pos, persisted));
       });
  let zipper_of = (editor: Editor.t) => editor.state.zipper;
  let eds = map(state.eds, zipper_of, zipper_of);
  let changed = (equal, part) =>
    PersistentZipper.if_changed(~equal, ~original=part(spec), part(eds));
  let same_mutant = (m1, m2) =>
    String.equal(m1.hint, m2.hint)
    && PersistentZipper.same_content(m1.impl, m2.impl);
  {
    editors: zippers,
    title: changed(String.equal, eds => eds.title),
    hidden_bugs:
      changed(List.equal(same_mutant), eds => eds.hidden_bugs)
      |> Option.map(
           ~f=
             List.map(~f=({ impl, hint }) =>
               {
                 impl: PersistentZipper.persist(impl),
                 hint,
               }
             ),
         ),
    prompt: changed(String.equal, eds => eds.prompt),
    point_distribution: changed(Poly.equal, eds => eds.point_distribution),
    required: changed(Int.equal, eds => eds.your_tests.required),
    module_name: changed(String.equal, eds => eds.module_name),
    syntax_tests: changed(Poly.equal, eds => eds.syntax_tests),
    hidden_test_hints:
      changed(List.equal(String.equal), eds => eds.hidden_tests.hints),
  };
};

/* What a student's export holds of saved work: the cells a student can edit.
   All else is as the exercise has it. */
let students_part = (saved: persistent_state): persistent_state => {
  editors:
    List.filter(saved.editors, ~f=((pos, _)) =>
      is_editable(pos, ~instructor_mode=false)
    ),
  title: None,
  hidden_bugs: None,
  prompt: None,
  point_distribution: None,
  required: None,
  module_name: None,
  syntax_tests: None,
  hidden_test_hints: None,
};

let unpersist =
    (
      {
        editors,
        title,
        hidden_bugs,
        prompt,
        point_distribution,
        required,
        module_name,
        syntax_tests,
        hidden_test_hints,
      }: persistent_state,
      ~spec: spec,
    )
    : state => {
  let lookup = (pos, default) =>
    switch (List.Assoc.find(editors, pos, ~equal=Poly.equal)) {
    | Some(persisted_zipper) =>
      let zipper = PersistentZipper.unpersist(persisted_zipper, ~root=Exp);
      Editor.Model.mk(zipper, ~root=Exp);
    | None => Editor.Model.mk(default, ~root=Exp)
    };
  let prelude = lookup(Prelude, spec.prelude);
  let correct_impl = lookup(CorrectImpl, spec.correct_impl);
  let your_tests_tests = lookup(YourTestsValidation, spec.your_tests.tests);
  let your_impl = lookup(YourImpl, spec.your_impl);
  let hidden_bugs =
    (
      switch (hidden_bugs) {
      | Some(saved) =>
        List.map(saved, ~f=({ impl, hint }) =>
          {
            impl: PersistentZipper.unpersist(impl, ~root=Exp),
            hint,
          }
        )
      | None => spec.hidden_bugs
      }
    )
    |> List.map(~f=({ impl, hint }) =>
         {
           impl: Editor.Model.mk(impl, ~root=Exp),
           hint,
         }
       );
  let hidden_tests_tests = lookup(HiddenTests, spec.hidden_tests.tests);
  let or_own = (saved, own) => Option.value(saved, ~default=own);
  {
    eds: {
      id: spec.id,
      title: or_own(title, spec.title),
      module_name: or_own(module_name, spec.module_name),
      prompt: or_own(prompt, spec.prompt),
      point_distribution: or_own(point_distribution, spec.point_distribution),
      prelude,
      correct_impl,
      your_tests: {
        tests: your_tests_tests,
        required: or_own(required, spec.your_tests.required),
        provided: spec.your_tests.provided,
      },
      your_impl,
      hidden_bugs,
      hidden_tests: {
        tests: hidden_tests_tests,
        hints: or_own(hidden_test_hints, spec.hidden_tests.hints),
      },
      syntax_tests: or_own(syntax_tests, spec.syntax_tests),
    },
  };
};
