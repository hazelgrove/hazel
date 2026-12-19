open Alcotest;
open Haz3lcore;
open Language;
open Web;

let parse = text => Parser.to_zipper(~root=Exp, text) |> Option.value_exn;

let exercise_cell_isolation = () => {
  let z = parse("^^probe(1 + 2)");
  let ed = Editor.Model.mk(z, ~root=Exp);
  let calc = (~instructor_mode, pos, ce) =>
    CellEditor.Update.calculate(
      ~settings={
        ...CoreSettings.on,
        probe_all: true,
      },
      ~allow_probes=
        CodeExerciseMode.Update.allow_probes(~instructor_mode, pos),
      ~autoprobe_mode=AutoProbe.Caret,
      ~is_edited=true,
      ~statics_mode=Force,
      ~queue_worker=None,
      ~stitch=x => x,
      ce,
    );
  check(
    bool,
    "student implementation allows probes",
    true,
    CodeExerciseMode.Update.allow_probes(~instructor_mode=false, YourImpl),
  );
  check(
    bool,
    "student tests against own impl allows probes",
    true,
    CodeExerciseMode.Update.allow_probes(
      ~instructor_mode=false,
      YourTestsTesting,
    ),
  );
  List.iter(
    CodeExercise.[
      Prelude,
      YourTestsValidation,
      CorrectImpl,
      HiddenBugs(0),
      HiddenTests,
    ],
    ~f=pos => {
      check(
        bool,
        "student cell isolated from instructor code",
        false,
        CodeExerciseMode.Update.allow_probes(~instructor_mode=false, pos),
      );
      check(
        bool,
        "instructor mode retains probe access",
        true,
        CodeExerciseMode.Update.allow_probes(~instructor_mode=true, pos),
      );
    },
  );
  /* Simulate switching from an evaluated instructor/student cell with
     targets into an isolated student validation cell. */
  let with_probes =
    calc(
      ~instructor_mode=true,
      YourTestsValidation,
      CellEditor.Model.mk(ed),
    );
  check(
    bool,
    "instructor cell records probe targets",
    false,
    Id.Map.is_empty(
      Util.Calc.get_saved_exc(with_probes.result.cached_targets),
    ),
  );
  check(
    bool,
    "instructor cell collects probe samples",
    false,
    Id.Map.is_empty(EvalResult.Model.dynamics(with_probes.result)),
  );
  let isolated =
    calc(~instructor_mode=false, YourTestsValidation, with_probes);
  check(
    bool,
    "isolated cell clears refractors",
    true,
    Refractors.equal(
      isolated.editor.editor.state.zipper.refractors,
      Refractors.init,
    ),
  );
  check(
    bool,
    "isolated cell has no probe targets",
    true,
    Id.Map.is_empty(Util.Calc.get_saved_exc(isolated.result.cached_targets)),
  );
  check(
    bool,
    "isolated cell clears prior probe samples",
    true,
    Id.Map.is_empty(EvalResult.Model.dynamics(isolated.result)),
  );
  /* Static type probes stay visible for static types without collecting runtime samples. */
  let static_ed = Editor.Model.mk(parse("^^statics(1 + 2)"), ~root=Exp);
  let static_isolated =
    calc(
      ~instructor_mode=false,
      YourTestsValidation,
      CellEditor.Model.mk(static_ed),
    );
  check(
    int,
    "isolated cell keeps statics refractor",
    1,
    List.length(
      static_isolated.editor.editor.state.zipper.refractors.manuals,
    ),
  );
  check(
    bool,
    "isolated statics refractor has no runtime probe targets",
    true,
    Id.Map.is_empty(
      Util.Calc.get_saved_exc(static_isolated.result.cached_targets),
    ),
  );
};

let transient_refractors_stripped = () => {
  let z = parse("^^probe(1 + 2)");
  let manual_id = fst(List.hd_exn(z.refractors.manuals));
  let user_multi_id = Id.mk();
  let auto_multi_id = Id.mk();
  let suppressed_id = Id.mk();
  let eph_id = Id.mk();
  let dirty =
    Zipper.update_refractors(z, r =>
      {
        ...r,
        multis: {
          ids:
            Id.Map.of_alist_exn([(user_multi_id, ()), (auto_multi_id, ())]),
          suppressed: Id.Map.singleton(suppressed_id, ()),
          ephemerals: Id.Map.singleton(eph_id, Refractors.mk_entry(Probe)),
        },
        sample_focus: {
          ...Sample.Focus.init,
          index: 3,
        },
        autoprobe_target: [auto_multi_id],
        pending_probe_cursor: Some([manual_id]),
      }
    );
  let expected: Refractors.t = {
    ...Refractors.init,
    manuals: z.refractors.manuals,
    multis: {
      ids: Id.Map.singleton(user_multi_id, ()),
      suppressed: Id.Map.singleton(suppressed_id, ()),
      ephemerals: Id.Map.empty,
    },
  };
  let saved = PersistentZipper.persist(dirty);
  let verify = (label, p) => {
    let restored = PersistentZipper.unpersist(~root=Exp, p);
    check(
      bool,
      label ++ ": transient refractors stripped, user anchors kept",
      true,
      Refractors.equal(expected, restored.refractors),
    );
  };
  verify("persist+unpersist", saved);
  verify(
    "unpersist sanitizes raw sexp",
    {
      ...saved,
      zipper: Zipper.sexp_of_t(dirty) |> Sexplib.Sexp.to_string,
    },
  );
};

let escape_stops_propagation = () => {
  let z =
    parse("1")
    |> (
      z =>
        Test_Editing.perform_one(Action.Move(Start), z)
        |> Result.ok
        |> Option.value_exn
    );
  let ed =
    Editor.Model.mk(z, ~root=Exp)
    |> (e => CodeEditable.Model.mk(e))
    |> CodeEditable.Update.calculate(
         ~settings=CoreSettings.on,
         ~is_edited=true,
         ~dynamics=Dynamics.Map.empty,
         ~is_dynamic_term=false,
         ~stitch=x =>
         x
       );
  let escaped = ref([]);
  let node =
    CodeEditable.View.view(
      ~globals=Globals.Model.init(),
      ~signal=_ => Ui_effect.Ignore,
      ~edit_mode=
        EditMode.Editable({
          inject: _ => Ui_effect.Ignore,
          escape: dir =>
            Ui_effect.of_sync_fun(() => escaped := [dir, ...escaped^], ()),
          take_focus: _ => Ui_effect.Ignore,
          focus: Some(),
        }),
      ~lines=false,
      ~dynamics=Dynamics.Map.empty,
      ~shown=false,
      ed,
    )
    |> Virtual_dom_test_helpers.Node_helpers.unsafe_convert_exn;
  let stopped = ref(false);
  let prevented = ref(false);
  Js_of_ocaml.Js.(
    Virtual_dom_test_helpers.Node_helpers.trigger(
      node,
      ~event_name="onkeydown",
      ~extra_fields=[
        ("key", Unsafe.inject(string("ArrowLeft"))),
        ("code", Unsafe.inject(string("ArrowLeft"))),
        ("shiftKey", Unsafe.inject(_false)),
        ("ctrlKey", Unsafe.inject(_false)),
        ("metaKey", Unsafe.inject(_false)),
        ("altKey", Unsafe.inject(_false)),
        (
          "preventDefault",
          Unsafe.inject(wrap_callback(() => prevented := true)),
        ),
        (
          "stopPropagation",
          Unsafe.inject(wrap_callback(() => stopped := true)),
        ),
      ],
    )
  );
  check(
    bool,
    "escape callback fired",
    true,
    Poly.equal(escaped^, [Util.Direction.Left]),
  );
  check(bool, "preventDefault called", true, prevented^);
  check(bool, "stopPropagation called", true, stopped^);
};

let theorems_action_guarded_when_dynamics_off = () => {
  let settings = Settings.Model.init;
  let off = {
    ...settings,
    core: {
      ...settings.core,
      dynamics: false,
    },
  };
  let m = EvalResult.Model.init;
  let updated =
    EvalResult.Update.update(
      ~settings=off,
      TheoremsAction(TheoremUpdate(0, RemoveStep)),
      m,
    );
  check(
    bool,
    "model unchanged when Dynamics off",
    true,
    phys_equal(updated.model, m),
  );
  check(bool, "no recalculate when Dynamics off", false, updated.recalculate);
};

let tests = (
  "ExerciseCells",
  [
    test_case(
      "student exercise cells are isolated from instructor probes",
      `Quick,
      exercise_cell_isolation,
    ),
    test_case(
      "PersistentZipper strips transient refractor state on save and load",
      `Quick,
      transient_refractors_stripped,
    ),
    test_case(
      "arrow-key escape stops propagation from nested sub-editors",
      `Quick,
      escape_stops_propagation,
    ),
    test_case(
      "TheoremsAction is ignored when Dynamics is off",
      `Quick,
      theorems_action_guarded_when_dynamics_off,
    ),
  ],
);
