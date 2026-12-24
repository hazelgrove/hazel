/* The result bar under a cell, for each kind of evaluation result. */

open Alcotest;
module H = Virtual_dom_test_helpers.Node_helpers;

/* Renders the bar with a [code_view] that records whether it was called and
   returns a marker node, so tests can check that the result editor is built
   (and placed inside [.result]) only when there is a result. */
let bar = (result): (H.t, bool) => {
  let called = ref(false);
  let code_view = () => {
    called := true;
    Some(
      Virtual_dom.Vdom.(
        Node.div(~attrs=[Attr.classes(["code-view-marker"])], [])
      ),
    );
  };
  let node =
    Virtual_dom.Vdom.Node.div(
      Web.EvalResult.View.result_bar(~code_view, result),
    )
    |> H.unsafe_convert_exn;
  (node, called^);
};

let has_status = node =>
  String.is_substring(H.inner_text(node), ~substring="≡");

let has_result_editor = node =>
  !List.is_empty(H.select(node, ~selector=".result .code-view-marker"));

/* A failure shows its message alone, whatever the error, and never builds
   the result editor. */
let check_message_alone = (error: Language.ProgramResult.error, message) => {
  let (node, called) = bar(ResultFail(error));
  check(string, "message", message, String.strip(H.inner_text(node)));
  check(bool, "no ≡ status block", false, has_status(node));
  check(
    bool,
    "no result container",
    true,
    List.is_empty(H.select(node, ~selector=".result")),
  );
  check(bool, "result editor not built", false, called);
};

/* A result, pending or not, shows the status block and the result editor,
   with the expected styling classes on [.status] and [.result]. */
let classes_of = (node: H.t): list(string) =>
  switch (node) {
  | Element({ attributes, _ }) =>
    List.concat_map(attributes, ~f=((k, data)) =>
      String.equal(k, "class")
        ? String.split(~on=' ', data)
          |> List.filter(~f=s => !String.is_empty(s))
        : []
    )
    |> List.sort(~compare=String.compare)
  | Text(_)
  | Widget => []
  };

let check_status_and_editor =
    (
      ~status: string,
      ~status_classes: list(string),
      result: Language.ProgramResult.t('a),
    ) => {
  let (node, called) = bar(result);
  check(bool, "≡ status block", true, has_status(node));
  check(bool, "result editor built", true, called);
  check(bool, "result editor in .result", true, has_result_editor(node));
  check(
    list(string),
    ".status classes",
    List.sort(~compare=String.compare, ["status", ...status_classes]),
    H.select_first_exn(node, ~selector=".status") |> classes_of,
  );
  check(
    list(string),
    ".result classes",
    List.sort(~compare=String.compare, ["result", status]),
    H.select_first_exn(node, ~selector=".result") |> classes_of,
  );
};

/* A cell evaluated synchronously to [ResultOk] so its result editor is cached
   in [display], and a helper to push a new [ProgramResult] into it. */
let cached_result_cell = (): Web.CellEditor.Model.t => {
  let settings = Web.Settings.Model.init;
  let z = Haz3lcore.Parser.to_zipper(~root=Exp, "1 + 1") |> Option.value_exn;
  let editor = Haz3lcore.Editor.Model.mk(z, ~root=Exp);
  Web.CellEditor.Model.mk(editor)
  |> Web.CellEditor.Update.calculate(
       ~settings=settings.core, ~is_edited=true, ~queue_worker=None, ~stitch=x =>
       x
     );
};

let with_result =
    (
      result: Language.ProgramResult.t(Language.ProgramResult.inner),
      cell: Web.CellEditor.Model.t,
    )
    : Web.CellEditor.Model.t => {
  let settings = Web.Settings.Model.init;
  Web.CellEditor.Update.update(
    ~settings,
    ResultAction(UpdateResult(result)),
    cell,
  ).
    model
  |> Web.CellEditor.Update.calculate(
       ~settings=settings.core, ~is_edited=false, ~queue_worker=None, ~stitch=x =>
       x
     );
};

let check_hidden_result_selection = () => {
  let cell_ok = cached_result_cell();
  let cell_pending = with_result(ResultPending(Evaluating), cell_ok);
  let cell_fail = with_result(ResultFail(Timeout), cell_pending);
  let cursor_of = (cell: Web.CellEditor.Model.t) =>
    Web.EvalResult.Selection.get_cursor_info(
      ~inject=_ => Ui_effect.Ignore,
      ~selection=Evaluation(),
      cell.result,
    );
  check(
    bool,
    "ok result exposes cursor editor",
    true,
    Option.is_some(cursor_of(cell_ok).editor),
  );
  check(
    bool,
    "pending result keeps cached cursor editor",
    true,
    Option.is_some(cursor_of(cell_pending).editor),
  );
  let fail_cursor = cursor_of(cell_fail);
  check(
    bool,
    "failed result hides cursor editor",
    false,
    Option.is_some(fail_cursor.editor),
  );
  check(
    int,
    "failed result exposes no contextual actions",
    0,
    List.length(fail_cursor.contextual_actions),
  );
  let scratch_with = (cell): Web.ScratchMode.Model.t => {
    current: 0,
    scratchpads: [
      Web.ScratchMode.Scratchpad.mk_code(~name="S", ~editor=cell, ()),
    ],
  };
  let eval_sel: Web.ScratchMode.Selection.t = Cell(Result(Evaluation()));
  check(
    string,
    "clamp keeps selection during pending evaluation",
    Web.ScratchMode.Selection.show(eval_sel),
    Web.ScratchMode.Selection.clamp(
      ~selection=eval_sel,
      scratch_with(cell_pending),
    )
    |> Web.ScratchMode.Selection.show,
  );
  check(
    string,
    "clamp redirects hidden result selection to MainEditor on failure",
    Web.ScratchMode.Selection.show(Cell(MainEditor)),
    Web.ScratchMode.Selection.clamp(
      ~selection=eval_sel,
      scratch_with(cell_fail),
    )
    |> Web.ScratchMode.Selection.show,
  );
  let page: Web.Page.Model.t = {
    globals: Web.Globals.Model.init(),
    editors: Scratch(scratch_with(cell_pending)),
    explain_this: Web.ExplainThisModel.init,
    selection: Scratch(eval_sel),
  };
  let page' =
    Web.Page.Update.update(
      ~import_log=_ => (),
      ~get_log_and=_ => (),
      ~schedule_action=_ => (),
      Editors(
        Scratch(
          CellAction(ResultAction(UpdateResult(ResultFail(Timeout)))),
        ),
      ),
      page,
    ).
      model;
  check(
    string,
    "Page.Update redirects active result selection when evaluation fails",
    Web.Editors.Selection.show(Scratch(Cell(MainEditor))),
    Web.Editors.Selection.show(page'.selection),
  );
};

let tests = (
  "EvalResult",
  [
    test_case(
      "a timeout shows only its message, with the time limit", `Quick, () =>
      check_message_alone(
        Timeout,
        Printf.sprintf(
          "Evaluation timed out after %d s",
          Web.WorkerClient.eval_timeout_ms / 1000,
        ),
      )
    ),
    test_case("an unknown exception shows only its message", `Quick, () =>
      check_message_alone(UnknownException("boom"), "boom")
    ),
    test_case(
      "an evaluator error shows only its message",
      `Quick,
      () => {
        let err = Language.EvaluatorError.InvalidBuiltin("nope");
        check_message_alone(
          EvaulatorError(err),
          Language.EvaluatorError.show(err),
        );
      },
    ),
    test_case(
      "a successful result keeps the status block and result editor",
      `Quick,
      () =>
      check_status_and_editor(
        ~status="ok",
        ~status_classes=["ok"],
        ResultOk({
          result: Language.Exp.fresh(EmptyHole),
          state: Language.EvaluatorState.empty,
        }),
      )
    ),
    test_case(
      "an awaiting-worker result keeps the status block and result editor",
      `Quick,
      () =>
      check_status_and_editor(
        ~status="pending",
        ~status_classes=["pending", "pending-ack"],
        ResultPending(AwaitingWorkerAck),
      )
    ),
    test_case(
      "an evaluating result keeps the status block and result editor",
      `Quick,
      () =>
      check_status_and_editor(
        ~status="pending",
        ~status_classes=["pending", "pending-evaluating"],
        ResultPending(Evaluating),
      )
    ),
    test_case(
      "a failed evaluation suppresses cursor info and redirects result selection",
      `Quick,
      check_hidden_result_selection,
    ),
  ],
);
