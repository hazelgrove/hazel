open Web;
open Test_Undo;
open Test_UndoDuringRun;

/* Check before Calculate has a chance to hide what Update just did. */
let unchanged = (page, action) => {
  let before = cells(page);
  apply_one(
    ~after_update=
      page => {
        List.iter2_exn(before, cells(page), ~f=((key, old), (_, now)) =>
          if (!phys_equal(old.result, now.result)) {
            Alcotest.fail(key ++ " changed for a late or repeated answer");
          }
        )
      },
    page,
    action,
  );
};

let with_reply = f =>
  with_page((page, ~run as _, ~finish as _) => {
    type_(page, "1");
    refresh(page);
    start(page);
    complete(page);
    let ack = Queue.dequeue_exn(page.scheduled);
    let value = Queue.dequeue_exn(page.scheduled);
    f(page, ack, value);
  });

let examples =
  Alcotest.[
    test_case("An answer is spent once", `Quick, () =>
      with_reply((page, _, value) => {
        act(page, value);
        unchanged(page, value);
      })
    ),
    test_case("An acknowledgement after the answer", `Quick, () =>
      with_reply((page, ack, value) => {
        act(page, value);
        unchanged(page, ack);
      })
    ),
    test_case("A repeated acknowledgement", `Quick, () =>
      with_reply((page, ack, _) => {
        act(page, ack);
        unchanged(page, ack);
      })
    ),
    test_case("A reply while waiting to check the next edit", `Quick, () =>
      with_reply((page, ack, value) => {
        type_(page, "2");
        unchanged(page, ack);
        unchanged(page, value);
      })
    ),
    test_case("A reply after deleting its cell", `Quick, () =>
      with_page((page, ~run as _, ~finish as _) => {
        act(page, Globals(Set(InstructorMode)));
        act(page, Editors(SwitchMode(Exercises)));
        let instructor = a =>
          Page.Update.Editors(Exercises(Exercise(Instructor(a))));
        act(page, instructor(AddBuggyImplementation));
        refresh(page);
        start(page);
        let waiting = Queue.to_list(page.scheduled);
        Queue.clear(page.scheduled);
        let i =
          switch (history(page).current.editors) {
          | Exercises(m) =>
            switch (ExercisesMode.Model.get_current(m)) {
            | Code(m) => List.length(m.cells.hidden_bugs) - 1
            | _ => fail("expected code exercise")
            }
          | _ => fail("expected exercise")
          };
        act(page, instructor(DeleteBuggyImplementation(i)));
        List.iter(waiting, ~f=unchanged(page));
      })
    ),
    test_case("Undo to a deferred check after its timer fired", `Quick, () =>
      with_page((page, ~run as _, ~finish) => {
        type_(page, "1");
        act(page, pin);
        fire_timer(page);
        finish();
        act(page, undo);
        fire_timer(page);
        finish();
        check_shown("unpin", ("1", "1"), page);
      })
    ),
  ];

let tests = ("Late results", examples);
