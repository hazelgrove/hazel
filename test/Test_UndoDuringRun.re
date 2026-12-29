open Language;
open Haz3lcore;

let model_of = (s: string): Web.CodeEditable.Model.t => {
  let z = Option.value_exn(Parser.to_zipper(~root=Exp, s));
  Web.CodeWithStatics.Model.mk(Editor.Model.mk(~root=Exp, z));
};

/* SlideCommands classifies probe sites, statics-reading commands, and
   still_here cursor/focus guards on modules-solid's Action.t. */
let slide_commands_classification = () => {
  let m0 = model_of("let x = 1 in x");
  let z0 = Zipper.clear_unparsed_buffer(m0.editor.state.zipper);
  Alcotest.(check(bool))(
    "TAB needs check when pending",
    true,
    Web.SlideCommands.needs(~pending=true, TAB),
  );
  Alcotest.(check(bool))(
    "TAB does not need check when current",
    false,
    Web.SlideCommands.needs(~pending=false, TAB),
  );
  Alcotest.(check(bool))(
    "Insert does not need check when pending",
    false,
    Web.SlideCommands.needs(~pending=true, Perform(Insert("a"))),
  );
  Alcotest.(check(bool))(
    "ToggleManual requests probe sites",
    true,
    Option.is_some(
      Web.SlideCommands.probe_sites(Perform(Probe(ToggleManual))),
    ),
  );
  let pin_id = Id.mk();
  Alcotest.(check(bool))(
    "Pin includes target id in probe_sites",
    true,
    Option.exists(
      Web.SlideCommands.probe_sites(Perform(Probe(Pin([], pin_id)))),
      ~f=ids =>
      List.mem(ids, pin_id, ~equal=Id.equal)
    ),
  );
  Alcotest.(check(bool))(
    "still_here true at same cursor",
    true,
    Web.SlideCommands.still_here(TAB, z0, m0),
  );
  /* Moving cursor invalidates held TAB. */
  let m_moved = model_of("let x = 1 in x + 1");
  Alcotest.(check(bool))(
    "still_here false after edit",
    false,
    Web.SlideCommands.still_here(TAB, z0, m_moved),
  );
  /* Changing sample_focus invalidates Pin, but NOT TAB. */
  let changed_focus = {
    ...z0,
    refractors: {
      ...z0.refractors,
      sample_focus: {
        ...z0.refractors.sample_focus,
        seq: z0.refractors.sample_focus.seq + 1,
      },
    },
  };
  let m_focus =
    Web.CodeWithStatics.Model.mk(Editor.Model.mk(~root=Exp, changed_focus));
  Alcotest.(check(bool))(
    "TAB still_here across sample_focus change",
    true,
    Web.SlideCommands.still_here(TAB, z0, m_focus),
  );
  Alcotest.(check(bool))(
    "Pin not still_here across sample_focus change",
    false,
    Web.SlideCommands.still_here(
      Perform(Probe(Pin([], pin_id))),
      z0,
      m_focus,
    ),
  );
};

/* Virtual clock test of SlideCheck's FIFO input barrier, 300ms notice,
   release on Checked + resume + advance, and 2000ms cap timeout. */
let input_barrier_fifo_and_cap = () => {
  let saved_ms = Web.SlideCheck.after_ms^;
  let saved_frame = Web.SlideCheck.after_frame^;
  let saved_notice = Web.SlideCommands.notice^;
  Fun.protect(
    ~finally=
      () => {
        Web.SlideCheck.after_ms := saved_ms;
        Web.SlideCheck.after_frame := saved_frame;
        Web.SlideCommands.notice := saved_notice;
        Web.SlideCheck.reset();
      },
    () => {
      let now = ref(0);
      let timers = ref([]);
      let log = ref([]);
      let notice_open = ref(false);
      Web.SlideCheck.after_ms :=
        ((ms, f) => timers := timers^ @ [(now^ + ms, f)]);
      Web.SlideCheck.after_frame := (f => f());
      Web.SlideCommands.notice :=
        (
          _msg => {
            notice_open := true;
            () => notice_open := false;
          }
        );
      let tick = target => {
        now := target;
        let (due, later) =
          List.partition_tf(timers^, ~f=((t, _)) => t <= now^);
        timers := later;
        List.iter(due, ~f=((_, f)) => f());
      };

      /* Case 1: Hold TAB, queue two following inputs, deliver check, drain FIFO. */
      Web.SlideCheck.reset();
      let m = model_of("let x = 1 in x");
      let st =
        CachedStatics.init(
          ~settings=CoreSettings.on,
          ~is_dynamic_term=false,
          ~stitch=Fun.id,
          ~root=Exp,
          m.editor.state.zipper,
        );
      let reply = PageReply.answer(PageReply.question(m.editor), st);
      Web.SlideCheck.start_flight(~request_id=1, ~expects_value=true);
      let held =
        Web.SlideCheck.hold(
          ~pending=true,
          ~replay=
            () => {
              log := log^ @ ["TAB"];
              Web.SlideCheck.advance();
            },
          TAB,
          m,
        );
      Alcotest.(check(bool))("TAB was held", true, held);
      Alcotest.(check(bool))(
        "key 1 queued behind held TAB",
        true,
        Web.SlideCheck.behind(() => {
          log := log^ @ ["k1"];
          Web.SlideCheck.advance();
        }),
      );
      Alcotest.(check(bool))(
        "key 2 queued behind held TAB",
        true,
        Web.SlideCheck.behind(() => {
          log := log^ @ ["k2"];
          Web.SlideCheck.advance();
        }),
      );
      Alcotest.(check(bool))(
        "notice not yet open at 0ms",
        false,
        notice_open^,
      );
      tick(Web.SlideCheck.notice_ms);
      Alcotest.(check(bool))("notice opens at 300ms", true, notice_open^);
      let refreshed = ref(false);
      let delivered =
        Web.SlideCheck.deliver(
          ~refresh=() => refreshed := true,
          1,
          Some(reply),
        );
      Alcotest.(check(bool))(
        "reply delivered",
        true,
        Option.is_some(delivered),
      );
      Alcotest.(check(bool))("refresh triggered", true, refreshed^);
      Web.SlideCheck.resume(~pending=false, m);
      Alcotest.(check(bool))(
        "notice closed on release",
        false,
        notice_open^,
      );
      Alcotest.(check(list(string)))(
        "FIFO order preserved",
        ["TAB", "k1", "k2"],
        log^,
      );
      Alcotest.(check(bool))(
        "no longer waiting after drain",
        false,
        Web.SlideCheck.is_waiting(),
      );

      /* Case 2: Command cap drops held command at 2000ms and drains queued input. */
      log := [];
      timers := [];
      now := 0;
      Web.SlideCheck.start_flight(~request_id=2, ~expects_value=true);
      ignore(
        Web.SlideCheck.hold(
          ~pending=true,
          ~replay=
            () => {
              log := log^ @ ["TAB-dropped"];
              Web.SlideCheck.advance();
            },
          TAB,
          m,
        ),
      );
      ignore(
        Web.SlideCheck.behind(() => {
          log := log^ @ ["after-cap"];
          Web.SlideCheck.advance();
        }),
      );
      tick(Web.SlideCheck.cap_ms);
      Alcotest.(check(list(string)))(
        "timed-out command dropped, queued input drained",
        ["after-cap"],
        log^,
      );
      Alcotest.(check(bool))("notice closed at cap", false, notice_open^);
    },
  );
};

/* Confirmed PageReply base survives a new flight (c770c47fe4), stale
   requests are ignored, and Result arriving before Checked keeps flight
   live for Checked (717fb3e237). */
let confirmed_base_and_out_of_order = () => {
  Web.SlideCheck.reset();
  let m = model_of("let x = 1 in x");
  let st =
    CachedStatics.init(
      ~settings=CoreSettings.on,
      ~is_dynamic_term=false,
      ~stitch=Fun.id,
      ~root=Exp,
      m.editor.state.zipper,
    );
  let r1 = PageReply.answer(PageReply.question(m.editor), st);
  Web.SlideCheck.start_flight(~request_id=1, ~expects_value=true);
  let val_applied = ref(false);
  /* Result arrives before Checked: flight must stay live for Checked! */
  Web.SlideCheck.result(1, () => val_applied := true);
  Alcotest.(check(bool))("result applied", true, val_applied^);
  Alcotest.(check(bool))(
    "flight still accepts request 1",
    true,
    Web.SlideCheck.accepts(1),
  );
  let got1 = Web.SlideCheck.deliver(~refresh=ignore, 1, Some(r1));
  Alcotest.(check(bool))(
    "Checked still accepted after Result",
    true,
    Option.is_some(got1),
  );
  Alcotest.(check(bool))(
    "confirmed base recorded",
    true,
    Option.exists(Web.SlideCheck.confirmed_base(), ~f=((id, _)) => id == 1),
  );
  /* Starting request 2 (e.g. after undo) preserves confirmed base 1. */
  Web.SlideCheck.start_flight(~request_id=2, ~expects_value=true);
  Alcotest.(check(bool))(
    "stale request 1 rejected",
    false,
    Web.SlideCheck.accepts(1),
  );
  Alcotest.(check(bool))(
    "confirmed base 1 preserved across new flight",
    true,
    Option.exists(Web.SlideCheck.confirmed_base(), ~f=((id, _)) => id == 1),
  );
  let diff2 = PageReply.difference((1, r1), r1);
  let got2 = Web.SlideCheck.deliver(~refresh=ignore, 2, Some(diff2));
  Alcotest.(check(bool))(
    "diff against preserved base 1 expands cleanly",
    true,
    Option.is_some(got2),
  );
  Web.SlideCheck.reset();
};

let tests = (
  "UndoDuringRun",
  [
    Alcotest.test_case(
      "SlideCommands classification and still_here guards",
      `Quick,
      slide_commands_classification,
    ),
    Alcotest.test_case(
      "SlideCheck FIFO barrier, 300ms notice, and 2000ms cap",
      `Quick,
      input_barrier_fifo_and_cap,
    ),
    Alcotest.test_case(
      "confirmed diff base survives new flight and Result-before-Checked",
      `Quick,
      confirmed_base_and_out_of_order,
    ),
  ],
);
