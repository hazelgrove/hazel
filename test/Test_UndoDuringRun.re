open Alcotest;
open Js_of_ocaml;
open Web;
open Test_Undo;

/* Undo and redo while the worker evaluates: the page (History, with the mode's
 * own calculate), the real WorkerClient and the real worker, whose message
 * loop the test runs slice by slice. */

type page = {
  mutable model: History.Model.t,
  scheduled: Queue.t(Page.Update.t),
};

/* One action, update and calculate, as Main applies it. */
let apply_one = (page: page, action: Page.Update.t) => {
  let schedule_action = Queue.enqueue(page.scheduled);
  let updated =
    History.Update.update(
      ~import_log=_ => (),
      ~get_log_and=_ => (),
      ~schedule_action,
      action,
      page.model,
    );
  page.model =
    History.Update.calculate(
      ~schedule_action,
      ~is_edited=updated.is_edit,
      ~dynamics=true,
      updated.model,
    );
};
let rec settle = page =>
  switch (Queue.dequeue(page.scheduled)) {
  | Some(action) =>
    apply_one(page, action);
    settle(page);
  | None => ()
  };
let act = (page, action) => {
  apply_one(page, action);
  settle(page);
};

/* The statics debounce fires. */
let refresh = page => act(page, Editors(Scratch(RefreshStatics)));

/* What the worker has posted reaches the page's client, which schedules
 * actions; `settle` applies them. */
let receive = (~take_posted) =>
  List.iter(take_posted(), ~f=message =>
    ignore(
      Js.Unsafe.meth_call(
        WorkerClient.get_worker(),
        "onmessage",
        [|
          Js.Unsafe.obj([|
            (
              "data",
              Js.Unsafe.inject(WorkerServer.Active.encode_response(message)),
            ),
          |]),
        |],
      ),
    )
  );

/* f gets the page, a way to run some slices and hand the page what they post,
 * and one to run all that are left. */
let with_page = f =>
  Test_WorkerServer.Loop.with_worker((~send, ~take_posted) => {
    let on_request = (_, message) => {
      let WorkerServer.ClientMessage.Evaluate(request) =
        WorkerServer.Active.decode_request(message);
      send(request);
    };
    Js.Unsafe.set(
      Js.Unsafe.global,
      "on_worker_request",
      Js.wrap_callback(on_request),
    );
    let page = {
      model: mk_model(),
      scheduled: Queue.create(),
    };
    let run = n => {
      for (_ in 1 to n) {
        if (Test_WorkerServer.Loop.queued^ > 0) {
          Test_WorkerServer.Loop.run_slice();
        };
      };
      receive(~take_posted);
      settle(page);
    };
    let finish = () => {
      ignore(Test_WorkerServer.Loop.drain());
      receive(~take_posted);
      settle(page);
    };
    Exn.protect(
      ~f=() => f(page, ~run, ~finish),
      ~finally=
        () => {
          WorkerClient.cancel();
          ignore(Test_WorkerServer.Loop.drain());
          Js.Unsafe.set(
            Js.Unsafe.global,
            "on_worker_request",
            Js.Unsafe.inject(Js.undefined),
          );
          /* no timer fires while tests run */
          CodeWithStatics.StaticsDebounce.timer_id := None;
          CodeWithStatics.StaticsDebounce.force_on_next := false;
        },
    );
  });

let cell = (page: page): CellEditor.Model.t =>
  switch (page.model.current.editors) {
  | Scratch(m) =>
    switch (List.nth_exn(m.scratchpads, m.current).kind) {
    | Code({ editor, _ }) => editor
    | Drv(_) => fail("a derivation slide")
    }
  | Documentation(_)
  | Tutorial(_)
  | Exercises(_)
  | Config(_) => fail("not in Scratch mode")
  };

/* The program, and the value the page has for it. */
let shown = (page): (string, string) => (
  text_of(page.model),
  switch (Util.Calc.get_value(cell(page).result.result)) {
  | ResultOk({ result: { term: Atom(Int(n)), _ }, _ }) =>
    Bigint.to_string(n)
  | ResultOk(_) => "another value"
  | ResultFail(_) => "failed"
  | ResultPending(_) => "pending"
  },
);

let check_shown = (msg, expected, page) =>
  check(pair(string, string), msg, expected, shown(page));

let type_ = (page, text) =>
  String.iter(text, ~f=c => act(page, insert(String.of_char(c))));

let tests = (
  "Undo during a run",
  [
    test_case(
      "The undone program's result is not the restored one's", `Quick, () =>
      with_page((page, ~run, ~finish) => {
        type_(page, "1");
        refresh(page);
        finish();
        check_shown("before", ("1", "1"), page);
        type_(page, "2");
        refresh(page);
        run(1);
        check_shown("the edit runs", ("12", "pending"), page);
        act(page, undo);
        refresh(page);
        finish();
        check_shown("after undo", ("1", "1"), page);
        act(page, redo);
        refresh(page);
        finish();
        check_shown("after redo", ("12", "12"), page);
      })
    ),
    test_case(
      "A restored state whose run was overtaken gets its result", `Quick, () =>
      with_page((page, ~run, ~finish) => {
        type_(page, "1");
        refresh(page);
        run(1);
        check_shown("it runs", ("1", "pending"), page);
        type_(page, "2");
        refresh(page);
        finish();
        check_shown("the next edit's result", ("12", "12"), page);
        act(page, undo);
        refresh(page);
        finish();
        check_shown("after undo", ("1", "1"), page);
      })
    ),
    /* Its request was answered, but to the state with the pin. */
    test_case(
      "A restored state whose run has ended since gets its result", `Quick, () =>
      with_page((page, ~run, ~finish) => {
        type_(page, "1");
        refresh(page);
        run(1);
        act(page, pin);
        finish();
        check_shown("with the pin", ("1", "1"), page);
        act(page, undo);
        finish();
        check_shown("after undo", ("1", "1"), page);
      })
    ),
    /* The result comes in between the undo key and the page's handling it. */
    test_case("A result on its way to the undone state is dropped", `Quick, () =>
      with_page((page, ~run, ~finish) => {
        type_(page, "1");
        refresh(page);
        finish();
        type_(page, "2");
        refresh(page);
        run(1);
        Queue.enqueue(page.scheduled, undo);
        finish();
        check_shown("after undo", ("1", "1"), page);
      })
    ),
  ],
);
