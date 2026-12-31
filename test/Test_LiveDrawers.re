open Haz3lcore;
module Fuzz = Test_RoundtripFuzz;

let require = (property, holds) =>
  if (!holds) {
    Alcotest.fail(property);
  };

let layout_agrees = (msg, a: Measured.t, b: Measured.t) => {
  require(msg ++ " tiles", Id.Map.equal(Poly.equal, a.tiles, b.tiles));
  require(msg ++ " grout", Id.Map.equal(Poly.equal, a.grout, b.grout));
  require(
    msg ++ " secondary",
    Id.Map.equal(Poly.equal, a.secondary, b.secondary),
  );
  require(
    msg ++ " projectors",
    Id.Map.equal(Poly.equal, a.projectors, b.projectors),
  );
  require(
    msg ++ " drawer offsets",
    Util.IntMap.equal(Int.equal, a.drawer_shifts, b.drawer_shifts),
  );
  require(msg ++ " rows", Util.IntMap.equal(Poly.equal, a.rows, b.rows));
  /* The end of every measured line is a synthetic break with a fresh id.
     The map above still checks every real break by its id and position. */
  let piece = (a, b) =>
    Poly.equal(a, b) || Piece.is_linebreak(a) && Piece.is_linebreak(b);
  require(
    msg ++ " pieces",
    List.equal(List.equal(piece), a.piece_rows, b.piece_rows),
  );
};

let same_layout = (msg, fresh: CachedSyntax.t, current: CachedSyntax.t) => {
  require(
    msg ++ " live drawers",
    Id.Map.equal(Int.equal, fresh.refractor_rows, current.refractor_rows),
  );
  layout_agrees(msg, fresh.measured, current.measured);
};

/* Resize the actual opening. In the fresh layout give that many rows
   directly to the proof, without using the resize or refresh paths. */
let proof_height = (id, z, old: CachedSyntax.t, rows) => {
  let live = n => rows == 0 ? [] : [(CachedSyntax.Proofs([id]), n)];
  let ds = CachedSyntax.live_drawers(live(1), old.drawers);
  let drawers =
    switch (Id.Map.find(ds.proofs, id)) {
    | Some(d) => CachedSyntax.resize(d.owner, rows, ds)
    | None => ds
    };
  let next = CachedSyntax.with_drawers(z, drawers, old);
  let fresh =
    CachedSyntax.mk(
      ~drawers=
        CachedSyntax.live_drawers(
          live(rows),
          {
            proofs: Id.Map.empty,
            steps: None,
          },
        ),
      ~show_implicit_quantifiers=false,
      ~info_map=Id.Map.empty,
      ~dyn_map=Id.Map.empty,
      z,
    );
  same_layout("proof of " ++ Int.to_string(rows) ++ " rows", fresh, next);
  next;
};

/* Reopening the current text must put every piece back at the same
   position, even if an edit removed the theorem that reported its height. */
let proof_edits = ((i, left, edits)) => {
  let z =
    Fn.apply_n_times(
      ~n=left,
      z => Fuzz.apply(z, Move(Local(Left, ByToken))),
      /* Loading restores the final hole of an unfinished binding. */
      PersistentZipper.parse_text(
        ~source="proof edits",
        ~root=Exp,
        Fuzz.proof_programs[i],
      )
      |> Option.value_exn
      |> Move.to_end,
    );
  let initial = CachedSyntax.init(z);
  let id = Piece.id(List.hd_exn(initial.segment));
  let opened =
    List.fold(
      [2, 3 + left mod 4, 0, 2],
      ~init=initial,
      ~f=proof_height(id, z),
    );
  require(
    "the reopened proof reserves two rows",
    Option.equal(
      Int.equal,
      Id.Map.find(opened.refractor_rows, id),
      Some(2),
    ),
  );
  ignore(
    List.fold(
      edits,
      ~init=(z, opened),
      ~f=((z, old), n) => {
        let z = Fuzz.apply(z, Fuzz.wide_action_of(n));
        let current =
          CachedSyntax.calculate(
            ~show_implicit_quantifiers=false,
            z,
            Id.Map.empty,
            Id.Map.empty,
            CachedSyntax.mark_old(old),
          );
        (z, proof_height(id, z, current, 1 + n mod 3));
      },
    ),
  );
  true;
};

/* Read the mounted nodes, independently of the row reservation.
   Samples scroll after fifteen rows. Each proof and trace has a title. */
module Drawn = {
  module C = Web.CellEditor;
  module H = Virtual_dom_test_helpers.Node_helpers;
  let settings = Web.Settings.Model.init;
  let calc =
      (
        ~mode=AutoProbe.Off,
        ~edited=true,
        ~tail_probe=false,
        ~settings=Language.CoreSettings.on,
        ~queue_worker=None,
        ce,
      ) =>
    C.Update.calculate(
      ~settings,
      ~drawers=true,
      ~tail_probe,
      ~autoprobe_mode=mode,
      ~is_edited=edited,
      ~statics_mode=Force,
      ~queue_worker,
      ~stitch=Fn.id,
      ce,
    );
  let start = (~mode=?, z) =>
    calc(~mode?, C.Model.mk(Editor.Model.mk(z, ~root=Exp)));
  let update = (a, ce) => C.Update.update(~settings, a, ce).model;
  let act = (~mode=?, a, ce) =>
    calc(
      ~mode?,
      ~edited=Action.is_edit(a),
      update(MainEditor(Perform(a)), ce),
    );
  let view = (~visible=?, ce) => {
    let g = Web.Globals.Model.init(~settings, ());
    C.View.view(
      ~globals={
        ...g,
        live: {
          ...g.live,
          visible_rows: visible,
        },
      },
      ~signal=_ => Ui_effect.Ignore,
      ~inject=_ => Ui_effect.Ignore,
      ~selected=Some(MainEditor),
      ~lines=true,
      ~cull=Option.is_some(visible),
      ~result_kind=`StatusLine,
      ce,
    )
    |> H.unsafe_convert_exn;
  };
  let style = node =>
    Test_ProbeDrawer.attribute(node, "style") |> Option.value_exn;
  /* inner_text normalizes whitespace, including the newlines whose
     number matters here. */
  let rec breaks = (node: H.t) =>
    switch (node) {
    | Text(s) => String.count(s, ~f=Char.equal('\n'))
    | Element({ children, _ }) => List.sum((module Int), children, ~f=breaks)
    | Widget => 0
    };
  let projector_row = p => {
    let top =
      Stdlib.Scanf.sscanf(
        style(p), "position: absolute; left: %fpx; top: %fpx;", (_, y) =>
        y
      );
    let height = Web.FontMetrics.init.row_height;
    let row = Float.iround_nearest_exn(top /. height);
    require(
      "projector is on its row",
      Float.(abs(top -. of_int(row) *. height) < 0.001),
    );
    row;
  };

  /* A drawer starts below the full height of its source line. */
  let mounted = (~offset=_ => 1, node, selector) =>
    H.select(node, ~selector=".refractors .projector")
    |> List.concat_map(~f=p =>
         H.select(p, ~selector)
         |> List.map(~f=d => {
              let row = projector_row(p);
              let top =
                Stdlib.Scanf.sscanf(
                  style(d),
                  "position: absolute; top: %fpx;",
                  Fn.id,
                );
              require(
                "immediately below its owner",
                Float.(
                  abs(
                    top
                    -. of_int(offset(row))
                    *. Web.FontMetrics.init.row_height,
                  )
                  < 0.001
                ),
              );
              (row, d);
            })
       );

  /* Count real line boxes, including space for drawers on the final line. */
  let code_rows = node =>
    1
    + breaks(
        H.select_first_exn(
          node,
          ~selector=".code-editor > .code-container > .code",
        ),
      );

  let inspect = (~step=0, ~proof=0, ~node=?, ce: C.Model.t) => {
    let node = Option.value_or_thunk(node, ~default=() => view(ce));
    let m = ce.editor.editor.syntax.measured;
    let numbers = Measured.line_numbers(m);
    let expected = Array.create(~len=List.length(numbers), 0);
    mounted(node, ".below-wrapper:not(.program-value)")
    |> List.iter(~f=((r, drawer)) => {
         let titles = H.select(drawer, ~selector=".steps-bar") |> List.length;
         let n =
           if (titles == 0) {
             H.select(drawer, ~selector=".sample .value")
             |> List.fold(~init=1, ~f=(n, v) => max(n, 1 + breaks(v)))
             |> min(15);
           } else {
             /* Each displayed step has a code layer. Its hover cards
                can contain other code, which does not occupy a line. */
             let trace =
               List.length(H.select(drawer, ~selector=".step-display"))
               + List.sum(
                   (module Int),
                   H.select(
                     drawer,
                     ~selector=
                       ".step-output > .code-editor > .code-container > .code",
                   ),
                   ~f=breaks,
                 );
             let measured =
               Option.is_some(
                 H.select_first(drawer, ~selector=".steps-drawer"),
               )
                 ? step : proof;
             max(measured, titles + trace);
           };
         expected[r] = max(expected[r], n);
       });
    /* Empty rows have no line number. A later line or the end of the
       document closes the gap; no drawable here means a gap of zero. */
    let rec check = (r, lines) =>
      switch (lines) {
      | [] => ()
      | [None, ..._] => Alcotest.fail("drawer above the first line")
      | [Some(_), ...rest] =>
        let (gap, rest) = List.split_while(rest, ~f=Option.is_none);
        let actual = List.length(gap);
        if (actual != expected[r]) {
          Alcotest.failf(
            "row %d: drew %d but reserved %d in %s",
            r,
            expected[r],
            actual,
            C.Model.to_string(ce),
          );
        };
        check(r + actual + 1, rest);
      };
    check(0, numbers);
    Alcotest.(
      check(
        int,
        "drawn rows including the last gap",
        List.length(numbers),
        code_rows(node),
      )
    );
    let syntax = ce.editor.editor.syntax;
    layout_agrees(
      "whole layout",
      Measured.of_segment(
        syntax.segment,
        syntax.shape_map,
        syntax.refractor_rows,
      ),
      m,
    );
  };
  let samples = (ce: C.Model.t, id) =>
    Id.Map.find(Web.EvalResult.Model.dynamics(ce.result), id)
    |> Option.value(~default=[])
    |> List.map(~f=Language.Sample.ref_of_sample);
  let sample = (ce, id) => List.hd(samples(ce, id));
  let show = (~mode=?, span, ce) =>
    act(~mode?, Probe(ShowSteps(span)), ce);
  /* The drawer and editable syntax space braces differently. The lexer
     keeps the spelling and order of every token, including string contents. */
  let tokens = text =>
    switch (FastParse.lex_with_gaps(text)) {
    | Some({ toks, _ }) => List.map(toks, ~f=(t: FastParse.tok) => t.text)
    | None => Alcotest.fail("cannot lex the drawer value " ++ text)
    };

  let value_tokens = v =>
    tokens(
      String.chop_suffix_if_exists(H.inner_text(v), ~suffix="\xe2\x80\x8b"),
    );

  /* The last line has exactly one value, equal to an unprobed evaluation. */
  let check_value = (~node=?, src, ce: C.Model.t) => {
    let node = Option.value_or_thunk(node, ~default=() => view(ce));
    let (expected, _) = Test_TailProbe.evaluate(Test_TailProbe.zipper(src));
    let drawn =
      H.select(
        node,
        ~selector=
          ".code-container > .code ~ .refractors > .base > .projector.after-code > .below-wrapper.program-value",
      );
    let numbers = Measured.line_numbers(ce.editor.editor.syntax.measured);
    let values =
      List.concat_map(drawn, ~f=wrapper =>
        H.select(wrapper, ~selector=".value")
        |> List.map(~f=v => (code_rows(node), value_tokens(v)))
      );
    let last = 1 + String.count(src, ~f=Char.equal('\n'));
    Alcotest.(
      check(
        int,
        "one value in the editor",
        1,
        List.length(
          H.select(node, ~selector=".below-wrapper.program-value"),
        ),
      );
      check(int, "one program drawer after the code", 1, List.length(drawn));
      /* A proof can occupy the gap after the final source line.
         The program value must follow that gap too. */
      check(
        list(int),
        "all lines of the source",
        List.init(last, ~f=i => i + 1),
        List.filter_map(numbers, ~f=Fn.id),
      );
      check(
        list(pair(int, list(string))),
        "value at the bottom of the last line and its drawers",
        [
          (
            last + List.count(numbers, ~f=Option.is_none),
            tokens(QCheck_Util.show_core_exp(expected)),
          ),
        ],
        values,
      );
    );
  };

  /* The automatic probe follows the checked program once, after
     typing pauses. It must not force statics or evaluation per key. */
  let typing = () =>
    List.iter(
      [false, true],
      ~f=probe_all => {
        let sent = ref(0);
        let (before, waiting) =
          Test_Autoprobe.typed_and_waiting(
            ~probe_all,
            ~tail_probe=true,
            ~queue_worker=Some(_ => incr(sent)),
            "1¦",
            ["+", "2"],
          );
        require(
          "no statics while typing",
          phys_equal(
            before.editor.statics.info_map,
            waiting.editor.statics.info_map,
          ),
        );
        Alcotest.(check(int, "no worker request while typing", 0, sent^));
        let done_ =
          Test_Autoprobe.calculate_cell(
            ~probe_all,
            ~tail_probe=true,
            ~statics_mode=Force,
            ~is_edited=false,
            waiting,
          );
        check_value("1+2", done_);
      },
    );

  /* Probing a function body before the first check must focus its call
     even when that same check also opens the program value. */
  let probe_after_paste = () => {
    open Test_Autoprobe;
    let calc =
      calculate_cell(~probe_all=false, ~tail_probe=true, ~statics_mode=Defer);
    let pasted =
      cell_of("let f = fun x -> x¦ in f(1)") |> calc(~is_edited=true);
    require(
      "the paste is awaiting a check",
      Option.is_some(pasted.editor.statics.catch_up),
    );
    let shown =
      pasted
      |> perform_cell(~probe_all=false, Probe(ToggleManual))
      |> calc(~is_edited=true);
    let z = shown.editor.editor.state.zipper;
    let call = Option.value_exn(sample(shown, Test_ProbeSteps.probe_id(z)));
    require("the probe captured a call", !List.is_empty(call.stack));
    check_value("let f = fun x -> x in f(1)", shown);
    require(
      "the probe owns the focus",
      Option.equal(
        Language.Sample.equal_span_ref,
        z.refractors.sample_focus.anchor,
        Some(call),
      )
      && Language.CallStack.equal(
           z.refractors.sample_focus.call_stack,
           call.stack,
         ),
    );
  };

  /* Switching ⇓ moves the same sample even if the model, call and
     source caret do not change between frames. */
  let switch_pin = () => {
    module Cache = Web.ProjectorView.ViewCache;
    let (z, id) = Test_TailProbe.tail_on("1");
    let (_, inline) = Test_ProbeDrawer.inline_pin();
    let model = inline |> ProbeProj.M.sexp_of_model |> Sexplib.Sexp.to_string;
    let off = Zipper.add_manual(~model, id, Probe, z) |> start;
    let frame = ce => {
      Cache.new_frame();
      view(ce);
    };
    let check_inline = ce =>
      Alcotest.(
        check(
          int,
          "one inline sample while off",
          1,
          Test_ProbeDrawer.count(frame(ce), ".offside-wrapper .sample"),
        )
      );
    Exn.protect(
      ~finally=Cache.clear,
      ~f=() => {
        check_inline(off);
        let on = calc(~tail_probe=true, off);
        check_value(~node=frame(on), "1", on);
        check_inline(calc(on));
      },
    );
  };

  let displayed_value = src => {
    let ce =
      C.Model.mk(Editor.Model.mk(Test_TailProbe.zipper(src), ~root=Exp))
      |> calc(~tail_probe=true);
    check_value(src, ce);
    true;
  };

  let repeated_sample = z => {
    let sites = Fuzz.drawer_sites(z);
    let (_, probes) = Test_TailProbe.evaluate(Fuzz.probes(z, sites));
    List.find_map(sites, ~f=id =>
      switch (Id.Map.find(probes, id)) {
      | Some([a, b, ..._]) => Some((id, a, b))
      | _ => None
      }
    )
    |> Option.value_exn(~message="no probe with two calls");
  };

  let report = (ce: C.Model.t, n): C.Update.t =>
    DrawerRows(
      Option.value_exn(ce.editor.editor.syntax.drawers.steps).owner,
      n,
    );

  let height = (ce: C.Model.t, span) => {
    let d = Option.value_exn(ce.editor.editor.syntax.drawers.steps);
    require(
      "steps of the selected call",
      Language.Sample.equal_span_ref(d.content, span),
    );
    d.measured_rows;
  };

  let tail = (ce: C.Model.t) =>
    Option.value_exn(ce.editor.editor.state.zipper.refractors.tail_target);
  let has_steps = (ce: C.Model.t) =>
    Option.is_some(ce.editor.editor.syntax.drawers.steps);

  /* An edit can preserve the probe id. Its retained value must never
     supply the bindings for the edited expression. */
  let retained_steps = () => {
    let run = calc(~tail_probe=true);
    let initial =
      run(
        C.Model.mk(
          Editor.Model.mk(
            Test_TailProbe.zipper("let x = 2 in x + 1") |> Move.to_end,
            ~root=Exp,
          ),
        ),
      );
    let span = Option.value_exn(sample(initial, tail(initial)));
    let waiting =
      run(
        ~queue_worker=Some(_ => ()),
        update(MainEditor(Perform(Insert("0"))), initial),
      );
    require(
      "the expression changed",
      !String.equal(C.Model.to_string(initial), C.Model.to_string(waiting)),
    );
    require(
      "the edit retained the tail id",
      Id.equal(span.probe_id, tail(waiting)),
    );
    require(
      "still showing the old value",
      Poly.equal(sample(waiting, tail(waiting)), Some(span)),
    );
    let opened =
      run(
        ~edited=false,
        ~queue_worker=Some(_ => ()),
        update(MainEditor(Perform(Probe(ShowSteps(span)))), waiting),
      );
    require(
      "waiting for the edited program",
      Web.EvalResult.Model.eval_is_pending(opened.result),
    );
    require(
      "steps still requested",
      Option.is_some(opened.editor.editor.state.zipper.refractors.stepping),
    );
    require("no steps from retained bindings", !has_steps(opened));
  };

  /* A pending rerun may keep open steps. A timeout must replace them. */
  let stopped_steps = () => {
    let run = calc(~tail_probe=true, ~edited=false);
    let initial =
      run(
        C.Model.mk(
          Editor.Model.mk(Test_TailProbe.zipper("1 + 2"), ~root=Exp),
        ),
      );
    let span = Option.value_exn(sample(initial, tail(initial)));
    let open_ =
      run(update(MainEditor(Perform(Probe(ShowSteps(span)))), initial));
    require("open steps", has_steps(open_));
    let waiting = run(update(ResultAction(StartStreamingEval), open_));
    require(
      "a pending run keeps steps",
      Web.EvalResult.Model.eval_is_pending(waiting.result)
      && has_steps(waiting),
    );
    let failed =
      run(
        update(ResultAction(UpdateResult(ResultFail(Timeout))), waiting),
      );
    require(
      "the timeout replaces the steps",
      List.length(
        H.select(
          view(failed),
          ~selector=".program-value .value-stopped-error",
        ),
      )
      == 1
      && !has_steps(failed),
    );
    let (_, (result, state)) =
      Test_TailProbe.run(Test_TailProbe.zipper("1 + 2"));
    let absent =
      run(
        update(
          ResultAction(
            UpdateResult(
              ResultOk({
                result,
                state,
              }),
            ),
          ),
          waiting,
        ),
      );
    require(
      "no steps after a successful run without the call",
      !has_steps(absent),
    );
  };

  /* Turning off evaluation hides the trace but preserves the chosen call. */
  let pause_steps = () => {
    let z = Test_TailProbe.zipper("^^probe(1 + 2)");
    let ce = start(z);
    let span = Option.value_exn(sample(ce, Test_ProbeSteps.probe_id(z)));
    let opened = show(span, ce);
    require("manual steps open", has_steps(opened));
    let taken =
      calc(
        ~edited=false,
        update(ResultAction(ProbeStepperAction(StepForward(0))), opened),
      );
    let off =
      calc(
        ~edited=false,
        ~settings={
          ...Language.CoreSettings.on,
          dynamics: false,
        },
        taken,
      );
    require("no steps while off", !has_steps(off));
    let back = calc(~edited=false, off);
    require(
      "same call after resuming",
      has_steps(back)
      && Language.Sample.equal_span_ref(
           Option.value_exn(back.editor.editor.syntax.drawers.steps).content,
           span,
         ),
    );
    require(
      "step history survives",
      Option.is_some(
        Web.StepperView.Update.undo(
          Option.value_exn(back.result.probe_steps).stepper,
        ),
      ),
    );
  };

  /* A delayed measurement belongs only to the call whose steps were measured. */
  let delayed_resize = src => {
    let z = Test_TailProbe.zipper(src);
    let (id, a, b) = repeated_sample(z);
    let first = Language.Sample.ref_of_sample(a);
    let second = Language.Sample.ref_of_sample(b);
    require(
      "two different calls",
      !Language.Sample.equal_span_ref(first, second),
    );
    let open_ = start(Fuzz.probes(z, [id])) |> show(first);
    let old_report = report(open_, 17);
    let measured = update(old_report, open_);
    require(
      "the first call accepts its height",
      height(measured, first) == 17,
    );
    let next = show(second, measured);
    require("a new call starts unmeasured", height(next, second) == 0);
    let current = update(report(next, 8), next);
    require(
      "the current call accepts its height",
      height(current, second) == 8,
    );
    let late = update(old_report, current);
    require("ignore the previous call", height(late, second) == 8);
    let node = view(late);
    require(
      "the second stepper is drawn",
      List.length(H.select(node, ~selector=".steps-drawer")) == 1,
    );
    inspect(~node, ~step=8, late);
    true;
  };

  /* Breaking a line of proofs in two also changes the drawer that kept
     the first theorem's id. Its former height belongs to neither half. */
  let split_proofs = () => {
    let first = "theorem a = true in ";
    let ce = start(Test_TailProbe.zipper(first ++ "theorem b = true in\n1"));
    let groups = (ce: C.Model.t) => ce.editor.editor.syntax.drawers.proofs;
    let (id, both) = List.hd_exn(Id.Map.to_alist(groups(ce)));
    require("two proofs in one drawer", List.length(both.content) == 2);
    let report: C.Update.t = DrawerRows(both.owner, 15);
    let height = ce => Id.Map.find_exn(groups(ce), id).measured_rows;
    let measured = update(report, ce);
    require("both together accept their height", height(measured) == 15);
    let at =
      act(Test_Editing.move_point(~col=String.length(first), ()), measured);
    let split = act(Insert(Token.linebreak), at);
    require("one drawer per line", Id.Map.length(groups(split)) == 2);
    require("a single proof starts unmeasured", height(split) == 0);
    let late = update(report, split);
    require("ignore the old group", height(late) == 0);
    inspect(late);
  };

  let retried =
    QuickAndSlow.aim("subsets with no samples, also tried all sites");

  let chosen_sites = ((src, mask, _)) => {
    let z = AtOnce.zipper(src);
    let sites = Fuzz.drawer_sites(z);
    let chosen =
      List.filteri(sites, ~f=(i, _) => mask land 1 lsl (i mod 30) != 0);
    (z, sites, chosen);
  };

  /* Keep the empty display as a case and also require a call to open.
     Choose among all samples of each site in source order. */
  let call = ((_, _, k) as case) => {
    let (z, sites, chosen) = chosen_sites(case);
    let from_sites = ids => {
      let ce = start(Fuzz.probes(z, ids));
      (ce, List.concat_map(ids, ~f=id => samples(ce, id)));
    };
    let (ce, spans) =
      switch (from_sites(chosen)) {
      | (ce, []) =>
        inspect(ce);
        QuickAndSlow.reach(retried);
        from_sites(sites);
      | found => found
      };
    require("a sample to open", !List.is_empty(spans));
    (ce, List.nth_exn(spans, k mod List.length(spans)));
  };

  let measured_steps = (ce, span, step) => {
    let opened = show(span, ce);
    let taller = update(report(opened, step), opened);
    require("live step height", height(taller, span) == step);
    require(
      "one visible step drawer",
      List.length(H.select(view(taller), ~selector=".steps-drawer")) == 1,
    );
    (opened, taller);
  };

  /* An open call takes the measured rows. Its report cannot reopen it. */
  let random = ((_, _, k) as case) => {
    let (ce, span) = call(case);
    let step = 5 + k mod 7;
    let (opened, taller) = measured_steps(ce, span, step);
    inspect(~step, taller);
    switch (k mod 3) {
    | 0 => ()
    | 1 => inspect(opened)
    | _ =>
      let closed = act(Probe(HideSteps), taller);
      let late = update(report(taller, step), closed);
      require(
        "no steps after close",
        Option.is_none(late.editor.editor.syntax.drawers.steps),
      );
      inspect(late);
    };
    true;
  };
  /* The editor resolves competing manual probes before a pass. Exercise
     the layout and view also on the input to that resolution: several
     probes ending on the very same tile, each with its run's samples. */
  let together = (z, info_map, probes, ce: C.Model.t): C.Model.t => {
    let ed = ce.editor.editor;
    let syntax =
      CachedSyntax.calculate(
        ~show_implicit_quantifiers=false,
        z,
        info_map,
        probes,
        ed.syntax,
      );
    let dynamics =
      Util.Calc.get_saved(None, ce.result.dynamics) |> Option.value_exn;
    {
      editor: {
        ...ce.editor,
        statics: {
          ...ce.editor.statics,
          info_map,
        },
        dynamics: probes,
        editor: {
          ...ed,
          syntax,
          state: {
            ...ed.state,
            zipper: z,
          },
        },
      },
      result: {
        ...ce.result,
        dynamics:
          Calculated(
            Some({
              ...dynamics,
              probe_map: probes,
            }),
          ),
      },
    };
  };
  let shared = ((n, k)) => {
    let src =
      "theorem a = 1 == 1 in\nlet x = " ++ Int.to_string(n) ++ " in\nx + 1";
    let z = AtOnce.zipper(src);
    let s = CachedSyntax.init(z);
    let a = Piece.id(List.hd_exn(s.segment));
    let plus = Option.value_exn(AutoProbePerform.tail_id(s));
    let last =
      snd(Option.value_exn(TermData.extreme_ids(plus, s.term_data)));
    /* All three openings see the same program with every probe present.
       Keep its samples and calculate each opening's own layout below. */
    let all = Fuzz.probes(z, [a, plus, last]);
    let (statics, (_, state)) = Test_TailProbe.run(all);
    let mount =
      together(
        all,
        statics.info_map,
        Language.EvaluatorState.get_probes(state),
      );
    /* Each opening mounts and inspects a whole cell. Try one here in a
       quick run and every opening for every program in the full run. */
    List.iter(
      QuickAndSlow.share(~quick=1, ~key=src, [a, plus, last]),
      ~f=id => {
        let ce = start(Fuzz.probes(z, [id]));
        if (Id.equal(id, a)) {
          inspect(ce);
        };
        let span =
          switch (sample(ce, id)) {
          | Some(span) => span
          | None =>
            Alcotest.failf(
              "no sample on %s, %d probes",
              Test_TailProbe.text(s, id),
              List.length(ce.editor.editor.state.zipper.refractors.manuals),
            )
          };
        let step = 6 + k mod 7;
        let opened = show(span, ce);
        let proof =
          Id.Map.find_exn(opened.editor.editor.syntax.drawers.proofs, a);
        let both =
          opened
          |> update(report(opened, step))
          |> update(DrawerRows(proof.owner, 4));
        inspect(~step, ~proof=4, mount(both));
      },
    );
    true;
  };
  let change = (key, before) => {
    let edited = act(key, before);
    require(
      "edit changed the source",
      !String.equal(C.Model.to_string(edited), C.Model.to_string(before)),
    );
    edited;
  };

  /* A source edit ends stepping. An old height arriving afterwards
     must neither mount a drawer nor keep its reservation. */
  let edit_open_call = (span, before, key) => {
    let h = height(before, span);
    require("steps were measured when editing", h > 0);
    let edited = change(key, before);
    require(
      "steps close on edit",
      Option.is_none(edited.editor.editor.syntax.drawers.steps),
    );
    let late = update(report(before, h + 1), edited);
    require(
      "no late step reservation",
      Option.is_none(late.editor.editor.syntax.drawers.steps),
    );
    require(
      "no drawn steps after editing",
      List.is_empty(H.select(view(late), ~selector=".steps-drawer")),
    );
    late;
  };

  let edit_key = (at, k) =>
    switch (k mod 4) {
    | 0
    | 1 =>
      let before =
        List.fold(List.init(k / 4 mod 5, ~f=Fn.id), ~init=at, ~f=(ce, _) =>
          act(Move(Local(Left, ByToken)), ce)
        );
      (before, Action.Insert(k mod 2 == 0 ? " " : "0"));
    | 2 => (at, Destruct(Local(Left, ByChar)))
    | _ => (
        act(Move(Local(Left, ByChar)), at),
        Destruct(Local(Right, ByChar)),
      )
    };

  let agrees_after_edit = (next: C.Model.t) => {
    let fresh = start(next.editor.editor.state.zipper);
    same_layout(
      "edited with samples",
      fresh.editor.editor.syntax,
      next.editor.editor.syntax,
    );
    inspect(next);
    true;
  };

  /* Keep the chosen subset, including a probe without a sample. */
  let edit_samples = ((_, _, k) as case) => {
    let (z, _, ids) = chosen_sites(case);
    let ce = start(Fuzz.probes(z, ids));
    let (before, key) = edit_key(act(Move(End), ce), k);
    agrees_after_edit(change(key, before));
  };

  /* Compare the edited page with a new editor without saved drawers. */
  let edit = ((_, _, k) as case) => {
    let (ce, span) = call(case);
    let (_, measured) = measured_steps(ce, span, 5 + k mod 7);
    let (before, key) = edit_key(act(Move(End), measured), k);
    agrees_after_edit(edit_open_call(span, before, key));
  };
  /* Removing measured steps must leave an unchanged proof at its own height. */
  let keep_proof = () => {
    let z = Test_TailProbe.zipper("theorem a = true in\n1");
    let syntax = CachedSyntax.init(z);
    let site =
      List.find_exn(Fuzz.drawer_sites(z), ~f=id =>
        String.equal(Test_TailProbe.text(syntax, id), "1")
      );
    let ce = start(Fuzz.probes(z, [site]));
    let span = Option.value_exn(sample(ce, site));
    let proofs = (ce: C.Model.t) => ce.editor.editor.syntax.drawers.proofs;
    let (id, proof) = List.hd_exn(Id.Map.to_alist(proofs(ce)));
    let (_, tall) = measured_steps(ce, span, 11);
    let both = update(DrawerRows(proof.owner, 8), tall);
    inspect(~step=11, ~proof=8, both);
    let late = edit_open_call(span, act(Move(End), both), Insert("0"));
    require(
      "unchanged proof keeps its height",
      Id.Map.find_exn(proofs(late), id).measured_rows == 8,
    );
    inspect(~proof=8, late);
  };

  /* Count source lines up to the end of each construct, independently
     of the editor's choice of anchor or the height of preceding drawers. */
  let under_line = (~node, ce: C.Model.t, selector, line) => {
    let numbers = Measured.line_numbers(ce.editor.editor.syntax.measured);
    let rows =
      mounted(node, ".below-wrapper:not(.program-value)")
      |> List.filter_map(~f=((row, wrapper)) =>
           H.select_first(wrapper, ~selector)
           |> Option.map(~f=_ => List.nth_exn(numbers, row))
         );
    Alcotest.(check(list(option(int)), selector, [Some(line)], rows));
  };

  let card = "^^card((Spades, Jack))";

  /* A card needs a second row. The text after a text box continues on
     its last row. Start the proof below both, including at end of file. */
  let after_projectors = ((lines, cards, last)) => {
    let box = n => "let _ = ^^text(\"a" ++ String.make(n, '\n') ++ "b\") in ";
    let hand = List.init(cards, ~f=_ => "let _ = " ++ card ++ " in ");
    let src =
      "theorem a = true in "
      ++ String.concat(List.map(lines, ~f=box) @ hand)
      ++ "1"
      ++ (last ? "" : "\n42");
    let node = start(Test_TailProbe.zipper(src)) |> view;
    let offset =
      1 + List.sum((module Int), lines, ~f=Fn.id) + (cards > 0 ? 1 : 0);
    let mounted =
      mounted(
        ~offset=_ => offset,
        node,
        ".below-wrapper:not(.program-value)",
      );
    Alcotest.(check(int, "proof present", 1, List.length(mounted)));
    Alcotest.(
      check(
        int,
        "space for two proof rows",
        offset + 2 + (last ? 0 : 1),
        code_rows(node),
      )
    );
    true;
  };

  /* Proofs anchored on opposite sides of a text box occupy consecutive bands. */
  let around_box = () => {
    let src = "theorem a = true in let _ = ^^text(\"a\nb\") in theorem b = true in\n1";
    let node = start(Test_TailProbe.zipper(src)) |> view;
    let rows =
      mounted(~offset=row => row == 0 ? 2 : 3, node, ".below-wrapper")
      |> List.map(~f=fst)
      |> List.sort(~compare=Int.compare);
    Alcotest.(check(list(int), "proof anchors", [0, 1], rows));
    Alcotest.(
      check(
        int,
        "two lines of text, four of proof and the result",
        7,
        code_rows(node),
      )
    );
  };

  /* The bottom row of a probe is still visible after clearing a card. */
  let card_viewport = () => {
    let z = Test_TailProbe.zipper("let _ = " ++ card ++ " in 1");
    let id =
      Option.value_exn(AutoProbePerform.tail_id(CachedSyntax.init(z)));
    let ce = start(Fuzz.probes(z, [id]));
    let shown = row =>
      view(
        ~visible=
          Web.Globals.VisibleRows.{
            first: row,
            last: row,
          },
        ce,
      )
      |> H.select(~selector=".below-wrapper .sample")
      |> List.length;
    Alcotest.(check(int, "visible last row", 1, shown(2)));
    Alcotest.(check(int, "past the last row", 0, shown(3)));
  };

  /* Break the expression and theorem across lines independently. */
  let columns = ((sum, between, goal)) => {
    let space = n => n == 0 ? " " : String.make(n, '\n');
    let plus = "2 +" ++ space(sum) ++ "3";
    let src =
      "let a = "
      ++ plus
      ++ " in"
      ++ space(between)
      ++ "theorem two ="
      ++ space(goal)
      ++ "1 + 1 == 2 in\na";
    let z = Test_TailProbe.zipper(src);
    let syntax = CachedSyntax.init(z);
    let id =
      List.find_exn(Fuzz.drawer_sites(z), ~f=id =>
        String.equal(Test_TailProbe.text(syntax, id), plus)
      );
    let ce = start(Fuzz.probes(z, [id]));
    let span = Option.value_exn(sample(ce, id));
    let open_ = show(span, ce);
    let node = view(open_);
    let columns = H.select(node, ~selector=".below-wrapper.shared-line");
    under_line(~node, open_, ".steps-drawer", 1 + sum);
    under_line(~node, open_, ".proof-drawer", 1 + sum + between + goal);
    Alcotest.(
      check(
        int,
        "columns exactly on a shared line",
        between + goal == 0 ? 2 : 0,
        List.length(columns),
      )
    );
    inspect(~node, open_);
    let closed = act(Probe(HideSteps), open_);
    inspect(update(report(open_, 12), closed));
    true;
  };

  let moving = n => {
    let z =
      Test_TailProbe.zipper(
        "let x = " ++ Int.to_string(n) ++ " + 2 in\nlet y = 1 + 2 in\nx + y",
      );
    let at = (col, ce) =>
      act(
        ~mode=Caret,
        Move(
          Point(
            {
              row: 0,
              col,
            },
            None,
          ),
        ),
        ce,
      );
    let ce = start(~mode=Caret, z) |> at(9);
    let auto = (ce: C.Model.t) =>
      ce.editor.editor.state.zipper.refractors.multis.ephemerals |> Id.Map.keys;
    let span = List.find_map(auto(ce), ~f=sample(ce)) |> Option.value_exn;
    let shown = show(~mode=Caret, span, ce);
    let node = view(shown);
    require(
      "an auto probe steps",
      Option.is_some(H.select_first(node, ~selector=".steps-drawer")),
    );
    inspect(~node, shown);
    let moved = act(~mode=Caret, Move(End), shown);
    require(
      "probe moved",
      !List.mem(auto(moved), span.probe_id, ~equal=Id.equal),
    );
    require(
      "stepper left with its probe",
      Option.is_none(moved.result.probe_steps),
    );
    inspect(moved);
    true;
  };
};
/* Drive the page's own history. A scheduled answer can outlive
   the slide and even the evaluation for which it was scheduled. */
module Replay = {
  open Web;
  let two = (~tail_probe=true, a, b) => {
    let scratch: ScratchMode.Model.t = {
      current: 0,
      scratchpads: [
        ScratchMode.Scratchpad.mk_code(~name="a", ~editor=a, ()),
        ScratchMode.Scratchpad.mk_code(~name="b", ~editor=b, ()),
      ],
    };
    Test_Undo.mk_model(~tail_probe, ~autoprobe=Off, ~scratch, ());
  };
  let slide = (m: History.Model.t) =>
    switch (m.current.editors) {
    | Scratch(s) => s
    | _ => Alcotest.fail("left scratch")
    };
  let cell = m => {
    let s = slide(m);
    switch (List.nth_exn(s.scratchpads, s.current).kind) {
    | Code({ editor, _ }) => editor
    | Drv(_) => Alcotest.fail("left the code editor")
    };
  };
  let switch_to = (i): Page.Update.t => Editors(Scratch(SwitchSlide(i)));
  let bare = src =>
    Drawn.C.Model.mk(
      Editor.Model.mk(Test_TailProbe.zipper(src), ~root=Exp),
    );
  /* Run the actual worker handler with slices delivered immediately. */
  let through_worker = (~on_stream=(_, _) => (), request) => {
    open FakePage;
    open WorkerServer;
    let answers = ref([]);
    let post = data =>
      switch (Active.decode_response(data)) {
      | Stream({ key, update, _ }) => on_stream(key, update)
      | Result({ response, _ }) => answers := response @ answers^
      | _ => ()
      };
    with_props(
      window,
      [
        ("onmessage", Js.Unsafe.inject(Js.null)),
        ("postMessage", Js.Unsafe.inject(Js.wrap_callback(post))),
        ("setTimeout", Js.Unsafe.eval_string("(f => f())")),
      ],
      () => {
        install_message_handler();
        let data = Active.encode_request(Evaluate(request));
        let event = Js.Unsafe.obj([|("data", Js.Unsafe.inject(data))|]);
        let () =
          Js.Unsafe.meth_call(
            window,
            "onmessage",
            [|Js.Unsafe.inject(event)|],
          );
        answers^;
      },
    );
  };

  let with_worker = f => {
    let scheduled = ref([]);
    let schedule_action = a => scheduled := [a, ...scheduled^];
    let take = () => {
      let actions = List.rev(scheduled^);
      scheduled := [];
      actions;
    };
    let calc = (~edited, m) => {
      if (edited) {
        CodeWithStatics.StaticsDebounce.force_on_next := true;
      };
      History.Update.calculate(
        ~is_edited=edited,
        ~dynamics=true,
        ~schedule_action,
        m,
      );
    };
    let latest = () =>
      Option.value_exn(
        WorkerClient.latest_request^,
        ~message="the shown program needs a worker request",
      );
    let receive = (~timeout=false, ~stream=`Skip, ack) => {
      let job = latest();
      if (ack) {
        job.callbacks.on_ack(job.request.batch);
      };
      let on_stream =
        switch (stream) {
        | `Worker => job.callbacks.on_stream
        | `Skip => ((_, _) => ())
        | `Empty =>
          List.iter(job.request.batch, ~f=((key, _)) =>
            job.callbacks.on_stream(key, Language.IncrEval.empty_outbox)
          );
          ((_, _) => ());
        };
      let answer =
        timeout ? None : Some(through_worker(~on_stream, job.request));
      /* The real worker clears this before dispatching the outcome. */
      WorkerClient.latest_request := None;
      switch (answer) {
      | None => job.callbacks.on_timeout(job.request.batch)
      | Some(response) => job.callbacks.on_result(response)
      };
      take();
    };
    let complete = () => List.hd_exn(receive(false));
    Exn.protect(
      ~f=() => f(calc, complete, receive),
      ~finally=WorkerClient.cancel,
    );
  };

  /* The final answer carries the sample, never the trace that made it. */
  let wire_sample = () =>
    with_worker((calc, _, _) => {
      ignore(calc(~edited=false, two(bare("1"), bare("2"))));
      let job = Option.value_exn(WorkerClient.latest_request^);
      switch (through_worker(job.request)) {
      | [(_, Ok((_, state)))] =>
        require("one sample for 1", Id.Map.length(state.probes) == 1);
        require(
          "no transient environments in the reply",
          List.is_empty(state.obs_trace) && List.is_empty(state.obs_opens),
        );
      | _ => Alcotest.fail("expected the answer to 1")
      };
    });

  /* The value in the current drawer must agree with a whole unprobed
     evaluation, even after applying an answer scheduled on another slide. */
  let delayed_value = () =>
    with_worker((calc, complete, _) => {
      let calc = calc(~edited=false);
      let waiting = calc(two(bare("1"), bare("2")));
      let late = complete();
      let second = calc(Test_Undo.apply(waiting, switch_to(1)));
      let waiting = calc(Test_Undo.apply(second, late));
      require(
        "1 cannot finish the pending run of 2",
        EvalResult.Model.eval_is_pending(cell(waiting).result),
      );
      let settled = calc(Test_Undo.apply(waiting, complete()));
      Drawn.check_value("2", cell(settled));
      let after = calc(Test_Undo.apply(settled, late));
      Drawn.check_value("2", cell(after));
      /* A queued answer may land outside Scratch entirely. Supply just
         the open config cell, without loading the bundled colour schemes. */
      let editors: Editors.Model.t =
        Config({
          current: 0,
          configs: [(Shortcuts, bare("1"))],
        });
      let away = {
        ...after,
        current: {
          ...after.current,
          editors,
          selection: Editors.Selection.default_selection(editors),
        },
      };
      require(
        "a queued reply leaves another mode alone",
        phys_equal(
          away.current.editors,
          Test_Undo.apply(away, late).current.editors,
        ),
      );
    });

  /* Make a request by typing after a settled value. The caller decides
     when to deliver the acknowledgement, stream and final answer. */
  let pending_edit = (calc, complete, second, digit) => {
    let next = (m, a) => calc(~edited=false, Test_Undo.apply(m, a));
    let start = calc(~edited=false, two(bare("1"), bare(second)));
    let at = next(next(start, complete()), Test_Undo.edit(Move(End)));
    calc(~edited=true, Test_Undo.apply(at, Test_Undo.insert(digit)));
  };

  /* A message for another request cannot change any part of the result,
     including the stream and progress indicator. */
  let ignored = (calc, m, action) => {
    let after = Test_Undo.apply(m, action);
    require(
      "late or duplicate message changed the result",
      phys_equal(cell(m).result, cell(after).result),
    );
    calc(~edited=false, after);
  };

  let delivery = other =>
    QCheck.(
      triple(
        other,
        int_range(0, 9),
        /* Messages delivered before undo, timeout, action after redo. */
        triple(int_bound(2), bool, int_bound(2)),
      )
    );

  /* A pending program always gets its own answer, even if the reply
     for its first run was spent between undo and redo or delivered twice. */
  let answers = ((second, digit, (prefix, timeout, change))) =>
    with_worker((calc, complete, receive) => {
      let next = (m, a) => calc(~edited=false, Test_Undo.apply(m, a));
      let sent = pending_edit(calc, complete, second, Int.to_string(digit));
      let old = receive(~timeout, ~stream=`Empty, true);
      let (early, late) = List.split_n(old, prefix);
      let back = next(List.fold(early, ~init=sent, ~f=next), Test_Undo.undo);
      let replay = List.fold(~f=ignored(calc));
      let again = next(replay(late, ~init=back), Test_Undo.redo);
      let waiting =
        switch (change) {
        | 0 => again
        | 1 => next(again, switch_to(1))
        | _ =>
          calc(~edited=true, Test_Undo.apply(again, Test_Undo.insert("0")))
        };
      let waiting = replay(old, ~init=waiting);
      require(
        "an old answer cannot finish this run",
        EvalResult.Model.eval_is_pending(cell(waiting).result),
      );
      let fresh = complete();
      let shown = next(waiting, fresh);
      let twice = replay([fresh, ...old], ~init=shown);
      Drawn.check_value(Test_Undo.text_of(twice), cell(twice));
      require(
        "no job after the final answer",
        Option.is_none(WorkerClient.latest_request^),
      );
      true;
    });

  /* Undo can hide an unfinished cell. If its answer is spent while it
     is hidden, redo has to ask again and show the edited value. */
  let redo_after_answer = () =>
    with_worker((calc, complete, _) => {
      let next = (m, a) => calc(~edited=false, Test_Undo.apply(m, a));
      let sent = pending_edit(calc, complete, "2", "2");
      let back = next(sent, Test_Undo.undo);
      let ignored = next(back, complete());
      Drawn.check_value("1", cell(ignored));
      let again = next(ignored, Test_Undo.redo);
      Alcotest.(
        check(string, "edited program", "12", Test_Undo.text_of(again))
      );
      require(
        "redo needs a value",
        EvalResult.Model.eval_is_pending(cell(again).result),
      );
      require(
        "redo cannot be pending without a worker after dropping the answer",
        Option.is_some(WorkerClient.latest_request^),
      );
      Drawn.check_value("12", cell(next(again, complete())));
    });

  /* A worker reply for 12 must not complete a new edit before
     the pause that requests 123. A space after 12 must still get its answer. */
  let during_typing = () =>
    List.iter(["3", " "], ~f=key =>
      with_worker((calc, complete, receive) => {
        let next = (m, a) => calc(~edited=false, Test_Undo.apply(m, a));
        let sent = pending_edit(calc, complete, "2", "2");
        Alcotest.(
          check(string, "program sent", "12", Test_Undo.text_of(sent))
        );
        let old = receive(~stream=`Empty, true);
        let typed =
          History.Update.calculate(
            ~is_edited=true,
            ~dynamics=true,
            ~schedule_action=_ => (),
            Test_Undo.apply(sent, Test_Undo.insert(key)),
          );
        let after = List.fold(old, ~init=typed, ~f=next);
        let idle = Option.is_none(WorkerClient.latest_request^);
        let fresh = calc(~edited=true, after);
        Alcotest.(
          check(string, "new source", "12" ++ key, Test_Undo.text_of(after))
        );
        require(
          "the check is still waiting",
          Option.is_some(cell(after).editor.statics.catch_up),
        );
        require(
          "12 cannot land before the pause",
          EvalResult.Model.eval_is_pending(cell(after).result),
        );
        require("no request for the unchecked edit", idle);
        Drawn.check_value("1", cell(after));
        let shown = next(fresh, complete());
        Drawn.check_value("12" ++ key, cell(shown));
      })
    );

  /* Returning to a slide whose request was cancelled must restart it. */
  let cancelled = () =>
    with_worker((calc, complete, _) => {
      let calc = calc(~edited=false);
      let start = calc(two(bare("1"), bare("2")));
      let other = calc(Test_Undo.apply(start, switch_to(1)));
      let back = calc(Test_Undo.apply(other, switch_to(0)));
      let ready = calc(Test_Undo.apply(back, complete()));
      Drawn.check_value("1", cell(ready));
    });
  /* A fast worker can answer before the page has processed its
     acknowledgement. Neither action can cause a second evaluation. */
  let queued = () =>
    with_worker((calc, _, receive) => {
      let calc = calc(~edited=false);
      let start = calc(two(bare("1"), bare("2")));
      switch (receive(true)) {
      | [ack, answer] =>
        let waiting = calc(Test_Undo.apply(start, ack));
        require(
          "a queued result needs no retry",
          Option.is_none(WorkerClient.latest_request^),
        );
        let shown = calc(Test_Undo.apply(waiting, answer));
        Drawn.check_value("1", cell(shown));
        require(
          "one request for the whole run",
          Option.is_none(WorkerClient.latest_request^),
        );
        /* Undo can restore the same pending page after that result
           has already been consumed. Now it needs another request. */
        ignore(calc(start));
        require(
          "a consumed result is no longer queued",
          Option.is_some(WorkerClient.latest_request^),
        );
      | _ =>
        Alcotest.fail("expected exactly one acknowledgement and one answer")
      };
    });

  let expect_focus = (label, focus, m: History.Model.t) =>
    require(
      label,
      Poly.equal(
        m.current.selection,
        Editors.Selection.Scratch(Cell(focus)),
      ),
    );

  /* Closing or disabling steps gives focus back to the code in the
     very calculation that takes the drawer away. */
  let close_focused = (close, ()) =>
    with_worker((calc, complete, _) => {
      let next = (m, a) => calc(~edited=false, Test_Undo.apply(m, a));
      let start = calc(~edited=false, two(bare("1 + 2"), bare("2")));
      let ready = next(start, complete());
      let ce = cell(ready);
      let id =
        Option.value_exn(
          ce.editor.editor.state.zipper.refractors.tail_target,
        );
      let span = Option.value_exn(Drawn.sample(ce, id));
      let opened = next(ready, Test_Undo.edit(Probe(ShowSteps(span))));
      let focus = CellEditor.Selection.Result(ProbeSteps(span, Here()));
      let active = next(opened, MakeActive(Scratch(Cell(focus))));
      expect_focus("steps took focus", focus, active);
      let closed = next(active, close);
      require(
        "no steps",
        Option.is_none(cell(closed).editor.editor.syntax.drawers.steps),
      );
      expect_focus("focus after closing steps", MainEditor, closed);
    });

  let proof_focus = id =>
    CellEditor.Selection.Result(Theorems((id, Here())));

  let returns_to_source = change => {
    let saved = FocusEffect.scheduled^;
    FocusEffect.scheduled := None;
    Exn.protect(
      ~f=
        () => {
          let after = change();
          require(
            "restore keyboard focus to the source after drawing",
            switch (FocusEffect.scheduled^) {
            | Some(Editor) => true
            | _ => false
            },
          );
          after;
        },
      ~finally=() => FocusEffect.scheduled := saved,
    );
  };

  /* A vanished proof leaves both the selection and the next keystroke
     in the source, whether it went away in update or in calculate. */
  let proof_gone = change => {
    let after = returns_to_source(change);
    require(
      "no proof",
      Id.Map.is_empty(cell(after).editor.editor.syntax.drawers.proofs),
    );
    expect_focus("focus after losing the proof", MainEditor, after);
  };

  /* Replace the program or change scratchpads with the proof still focused. */
  let replace_focused = (action, ()) =>
    with_worker((calc, complete, _) => {
      let next = (m, a) => calc(~edited=false, Test_Undo.apply(m, a));
      let start =
        calc(~edited=false, two(bare("theorem a = true in 1"), bare("2")));
      let ready = next(start, complete());
      let id =
        List.hd_exn(
          Id.Map.keys(cell(ready).editor.editor.syntax.drawers.proofs),
        );
      let all = next(ready, Test_Undo.edit(Select(All)));
      let focus = proof_focus(id);
      let active = next(all, MakeActive(Scratch(Cell(focus))));
      expect_focus("proof took focus", focus, active);
      proof_gone(() => calc(~edited=true, Test_Undo.apply(active, action)));
    });

  /* One more key can leave the old proof mounted while the worker runs.
     A timeout removes both that proof and its focus. */
  let timeout_focus = () =>
    with_worker((calc, complete, receive) => {
      let next = (m, a) => calc(~edited=false, Test_Undo.apply(m, a));
      let start =
        calc(
          ~edited=false,
          two(bare("theorem a = true in\n1"), bare("2")),
        );
      let ready = next(start, complete());
      let id =
        List.hd_exn(
          Id.Map.keys(cell(ready).editor.editor.syntax.drawers.proofs),
        );
      let at = next(ready, Test_Undo.edit(Move(End)));
      let sent =
        calc(~edited=true, Test_Undo.apply(at, Test_Undo.insert("2")));
      let focus = proof_focus(id);
      let active = next(sent, MakeActive(Scratch(Cell(focus))));
      expect_focus("pending proof took focus", focus, active);
      proof_gone(() =>
        next(active, List.hd_exn(receive(~timeout=true, false)))
      );
    });

  let proof_count = (label, expected, m) => {
    let html =
      CellEditor.View.dynamics(~tail=true, cell(m))
      |> Drawn.H.unsafe_convert_exn
      |> Drawn.H.inner_text;
    require(
      label,
      Option.value_map(
        expected,
        ~default=!String.is_substring(html, ~substring="Proofs"),
        ~f=n =>
        String.is_substring(html, ~substring="Proofs")
        && String.is_substring(html, ~substring=" of " ++ n)
      ),
    );
  };

  /* A proof hidden under a fold is neither a focus target nor a
     visible proof. All proofs sharing a line are selectable. */
  let folded_focus = (src, count, ()) =>
    with_worker((calc, complete, _) => {
      let next = (m, a) => calc(~edited=false, Test_Undo.apply(m, a));
      let ready = calc(~edited=false, two(bare(src), bare("2")));
      let shown = next(ready, complete());
      let ids = Util.Calc.get_saved([], cell(shown).result.theorems.thms);
      let active = (m, focus) =>
        next(m, MakeActive(Scratch(Cell(focus))));
      List.iter(
        ids,
        ~f=id => {
          let focus = proof_focus(id);
          expect_focus("proof takes focus", focus, active(shown, focus));
        },
      );
      proof_count("visible proofs counted", Some(count), shown);
      let all = next(shown, Test_Undo.edit(Select(All)));
      let folded =
        next(all, Test_Undo.edit(Project(SetIndicated(Specific(Fold)))));
      require(
        "proofs hidden",
        Id.Map.is_empty(cell(folded).editor.editor.syntax.drawers.proofs),
      );
      let focus = proof_focus(List.last_exn(ids));
      expect_focus(
        "folded proof cannot take focus",
        MainEditor,
        active(folded, focus),
      );
      proof_count("no count for hidden proofs", None, folded);
      let again = next(folded, Test_Undo.undo);
      expect_focus("undo restores the proof", focus, active(again, focus));
      proof_count("proofs counted again", Some(count), again);
    });

  /* An acknowledgement after editing the body is no evidence that
     the unchanged theorem has gone away. Its measured gap must stay. */
  let pending_proof = () =>
    with_worker((calc, complete, receive) => {
      let next = (m, a) => calc(~edited=false, Test_Undo.apply(m, a));
      let start =
        calc(
          ~edited=false,
          two(bare("theorem a = true in\n1"), bare("2")),
        );
      let ready = next(start, complete());
      let proof = m =>
        List.hd_exn(
          Id.Map.data(cell(m).editor.editor.syntax.drawers.proofs),
        );
      let owner = proof(ready).owner;
      let tall =
        next(ready, Editors(Scratch(CellAction(DrawerRows(owner, 6)))));
      let check = m => {
        require(
          "one proof throughout the edit",
          Id.Map.length(cell(m).editor.editor.syntax.drawers.proofs) == 1,
        );
        require(
          "the proof keeps its measured height",
          proof(m).measured_rows == 6,
        );
        Drawn.inspect(~proof=6, cell(m));
      };
      check(tall);
      let at = next(tall, Test_Undo.edit(Move(End)));
      let edit =
        calc(~edited=true, Test_Undo.apply(at, Test_Undo.insert("2")));
      check(edit);
      switch (receive(true)) {
      | [ack, answer] =>
        let pending = next(edit, ack);
        check(pending);
        let shown = next(pending, answer);
        check(shown);
        Drawn.check_value("theorem a = true in\n12", cell(shown));
      | _ => Alcotest.fail("expected an acknowledgement and an answer")
      };
    });

  /* A failed evaluation cannot display a successful value or proof
     left over from the previous program at the same site. */
  let failure = () =>
    with_worker((calc, complete, receive) => {
      let next = (m, a) => calc(~edited=false, Test_Undo.apply(m, a));
      let start =
        calc(
          ~edited=false,
          two(bare("theorem a = true in\n1"), bare("2")),
        );
      let ready = next(start, complete());
      let at = next(ready, Test_Undo.edit(Move(End)));
      let edit =
        calc(~edited=true, Test_Undo.apply(at, Test_Undo.insert("2")));
      let failed = next(edit, List.hd_exn(receive(~timeout=true, false)));
      let dom = Drawn.view(cell(failed));
      let count = selector => List.length(Drawn.H.select(dom, ~selector));
      require(
        "the value drawer reports the timeout",
        count(".program-value .value-stopped-error") == 1,
      );
      require(
        "no value of the previous run",
        count(".program-value .sample") == 0,
      );
      require("no proof of the previous run", count(".proof-drawer") == 0);
      Drawn.inspect(~node=dom, cell(failed));
    });

  let repeated = src => {
    let z = Test_TailProbe.zipper(src);
    let (id, a, b) = Drawn.repeated_sample(z);
    let ce =
      Drawn.C.Model.mk(Editor.Model.mk(Fuzz.probes(z, [id]), ~root=Exp));
    (ce, a, b);
  };
  let open_call = (sample: Language.Sample.t): Page.Update.t =>
    Test_Undo.edit(
      Probe(ShowSteps(Language.Sample.ref_of_sample(sample))),
    );
  /* A regular probe wins over the program drawer. A stop must not
     put a second result in the space reserved for that probe. */
  let manual_tail = ce => {
    let node = Drawn.view(ce);
    Drawn.inspect(~node, ce);
    require(
      "no program drawer at a manual probe",
      List.is_empty(Drawn.H.select(node, ~selector=".value-stopped")),
    );
    require(
      "one manual probe still owns the site",
      List.length(ce.editor.editor.state.zipper.refractors.manuals) == 1,
    );
  };

  let stuck_manual = () => {
    let src = "let (a, b) = ? in\n^^probe(a)\n# comment below #";
    let ce = bare(src) |> Drawn.calc(~tail_probe=true);
    Test_ResultLine.bar("Stopped early", ce.result);
    manual_tail(ce);
  };

  let timeout_manual = () =>
    with_worker((calc, complete, receive) => {
      let src = "let f = fun x -> x + 1 in\n^^probe(f(2))";
      let next = (m, a) => calc(~edited=false, Test_Undo.apply(m, a));
      let start = calc(~edited=false, two(bare(src), bare("2")));
      let ready = next(start, complete());
      let ce = cell(ready);
      let id = Test_ProbeSteps.probe_id(ce.editor.editor.state.zipper);
      let span = Option.value_exn(Drawn.sample(ce, id));
      let sent = next(ready, Test_Undo.edit(Probe(ShowSteps(span))));
      let failed = next(sent, List.hd_exn(receive(~timeout=true, false)));
      Test_ResultLine.bar("Evaluation timed out", cell(failed).result);
      manual_tail(cell(failed));
    });

  let rows = (m, n): Page.Update.t =>
    Editors(Scratch(CellAction(Drawn.report(cell(m), n))));
  /* Waiting for a function binding must leave the visible sample in
     its drawer until the stepper can actually replace it. */
  let wait_for_steps = (binding, ()) =>
    with_worker((calc, complete, receive) => {
      let z =
        Test_TailProbe.zipper(
          "let f = " ++ binding ++ " in ^^probe(f(1)) + 1",
        );
      let id = Test_ProbeSteps.probe_id(z);
      let a =
        Drawn.C.Model.mk(Editor.Model.mk(Fuzz.probes(z, [id]), ~root=Exp));
      let next = (m, act) => calc(~edited=false, Test_Undo.apply(m, act));
      let start = calc(~edited=false, two(a, bare("2")));
      let ready = next(start, complete());
      let sample =
        List.hd_exn(
          Id.Map.find_exn(
            EvalResult.Model.dynamics(cell(ready).result),
            id,
          ),
        );
      let check = (phase, m) => {
        let ce = cell(m);
        let node = Drawn.view(ce);
        let selector = ".below-wrapper:not(.program-value) .sample .value";
        let values =
          List.map(Drawn.H.select(node, ~selector), ~f=Drawn.value_tokens);
        Alcotest.(
          check(
            list(list(string)),
            "the sample stays visible " ++ phase,
            [["1"]],
            values,
          )
        );
        Drawn.inspect(~node, ce);
      };
      check("before opening", ready);
      let request = next(ready, open_call(sample));
      check("before the acknowledgement", request);
      switch (receive(~stream=`Empty, true)) {
      | [ack, stream, answer] =>
        let waiting = next(request, ack);
        check("after the acknowledgement", waiting);
        let sent = next(waiting, stream);
        check("while the worker has yet to reach the call", sent);
        let done_ = cell(next(sent, answer));
        let node = Drawn.view(done_);
        Drawn.under_line(~node, done_, ".steps-drawer", 1);
        Drawn.inspect(~node, done_);
      | _ =>
        Alcotest.fail("expected acknowledgement, partial update and answer")
      };
    });

  /* Read the mounted page as well as the current step's starting
     expression. A closed expression must still compute this call. */
  let displays = (m, sample: Language.Sample.t, measured) => {
    let ce = cell(m);
    let span = Language.Sample.ref_of_sample(sample);
    require(
      "the chosen call keeps its own height",
      Drawn.height(ce, span) == measured,
    );
    let ps = Option.value_exn(ce.result.probe_steps);
    require(
      "the displayed step belongs to this call",
      Language.Sample.equal_span_ref(ps.span, span),
    );
    let e = Option.value_exn(ps.exp);
    let (v, _) =
      Language.Evaluator.evaluate(~env=Language.Builtins.env_init, e);
    require(
      "the displayed step computes this call's value",
      Language.Equality.ignoring_ascriptions.exp(v, sample.value),
    );
    let node = Drawn.view(ce);
    Drawn.check_value(~node, Test_Undo.text_of(m), ce);
    Drawn.inspect(~node, ~step=measured, ce);
  };

  /* Deliver real answers synchronously, preserving the page history
     and the exact dispatch route the browser uses. */
  let run = (calc, complete, m, action) => {
    let edited =
      History.Update.update(
        ~import_log=_ => (),
        ~get_log_and=_ => (),
        ~schedule_action=_ => (),
        action,
        m,
      );
    let m = calc(~edited=edited.is_edit, edited.model);
    switch (WorkerClient.latest_request^) {
    | None => m
    | Some(_) => calc(~edited=false, Test_Undo.apply(m, complete()))
    };
  };
  /* Read the probe and drawer separately. A pending result can have a newer
     argument and test report than the value below the last line. */
  let stream_display = m => {
    let ce = cell(m);
    let node = Drawn.view(ce);
    let values = selector =>
      Drawn.H.select(node, ~selector)
      |> List.concat_map(~f=Drawn.value_tokens);
    let outcome =
      switch (Util.Calc.get_value(ce.result.result)) {
      | ResultOk({ result, _ }) => QCheck_Util.show_core_exp(result)
      | ResultFail(_) => "failed"
      | ResultPending(_) => "pending"
      };
    let tests =
      switch (EvalResult.Model.test_results(ce.result)) {
      | Some({ total: 1, passing: 1, _ }) => "passing"
      | Some({ total: 1, failing: 1, _ }) => "failing"
      | Some(_) => "not one test"
      | None => "blank"
      };
    (
      outcome,
      (
        values(".offside-wrapper .sample .value"),
        values(".below-wrapper.program-value .value"),
      ),
      tests,
    );
  };

  let check_stream = (what, expected, m) =>
    Alcotest.(
      check(
        triple(string, pair(list(string), list(string)), string),
        what,
        expected,
        stream_display(m),
      )
    );

  let streaming_page = (calc, complete, source) => {
    let input =
      PersistentZipper.parse_text(~source="first stream", ~root=Exp, source)
      |> Option.value_exn
      |> Editor.Model.mk(~root=Exp)
      |> Drawn.C.Model.mk;
    let next = (m, a) => calc(~edited=false, Test_Undo.apply(m, a));
    let start = calc(~edited=false, two(input, bare("2")));
    (next, next(start, complete()));
  };

  /* Fire the mounted view's handlers, then let the page consume their actions. */
  let interact = (perform, m, fire) => {
    let actions = ref([]);
    let inject = a => Ui_effect.of_thunk(() => actions := [a, ...actions^]);
    Test_EditSequence.with_fake_dom(() =>
      fire(Test_EditSequence.page(~inject, m) |> Drawn.H.unsafe_convert_exn)
    );
    List.fold(List.rev(actions^), ~init=m, ~f=perform);
  };

  let click_switch = node =>
    Drawn.H.select_first_exn(node, ~selector="#dynamics .dyn-glyph")
    |> Drawn.H.User_actions.click_on;

  let press = (key, ctrl, node) => {
    module Js = Js_of_ocaml.Js;
    let nothing = Js.Unsafe.inject(Js.wrap_callback(() => ()));
    let held = b => Js.Unsafe.inject(Js.bool(b));
    let el =
      Drawn.H.select_first_exn(
        node,
        ~selector=".program-value .live-offside",
      );
    /* User_actions.keydown leaves the browser key and code empty. */
    Drawn.H.trigger(
      el,
      ~event_name="onkeydown",
      ~extra_fields=[
        ("key", Js.Unsafe.inject(Js.string(key))),
        ("code", Js.Unsafe.inject(Js.string(key))),
        ("ctrlKey", held(ctrl)),
        ("metaKey", held(false)),
        ("altKey", held(false)),
        ("shiftKey", held(false)),
        ("preventDefault", nothing),
        ("stopPropagation", nothing),
      ],
    );
    FocusEffect.keep_focus();
  };

  /* Only the value switch hides the program's drawer. */
  let value_switch = () =>
    with_worker((calc, complete, _) => {
      let (_, ready) = streaming_page(calc, complete, "1");
      let fire = interact(run(calc, complete));
      let hidden = fire(ready, click_switch);
      require(
        "click hides the value",
        List.is_empty(
          Drawn.H.select(
            Drawn.view(cell(hidden)),
            ~selector=".program-value",
          ),
        ),
      );
      let visible = fire(hidden, click_switch);
      Drawn.check_value("1", cell(visible));
    });

  /* Leaving a value with the keyboard keeps it on and ready for the next edit. */
  let leave_value = (key, ctrl, ()) =>
    with_worker((calc, complete, _) => {
      let perform = run(calc, complete);
      let (_, ready) = streaming_page(calc, complete, "1");
      let left =
        returns_to_source(() => interact(perform, ready, press(key, ctrl)));
      require("switch still on", left.current.globals.settings.tail_probe);
      Drawn.check_value("1", cell(left));
      let at = perform(left, Test_Undo.edit(Move(End)));
      Drawn.check_value("12", cell(perform(at, Test_Undo.insert("2"))));
    });

  /* Acknowledging the key cannot blank a probe or a test. */
  let acknowledged = () =>
    with_worker((calc, complete, receive) => {
      let (next, ready) =
        streaming_page(calc, complete, "test ^^probe(true) end; 1");
      let at = next(ready, Test_Undo.edit(Move(End)));
      let asked =
        calc(~edited=true, Test_Undo.apply(at, Test_Undo.insert("2")));
      let waiting = ("pending", (["true"], ["1"]), "passing");
      check_stream("asked for 12", waiting, asked);
      switch (receive(true)) {
      | [ack, answer] =>
        let taken = next(asked, ack);
        check_stream("acknowledged 12", waiting, taken);
        check_stream(
          "finished 12",
          ("12", (["true"], ["12"]), "passing"),
          next(taken, answer),
        );
      | _ => Alcotest.fail("expected acknowledgement and answer")
      };
    });

  /* Change the argument from 0 to 10. Its test finishes before fib(10). */
  let first_stream = () =>
    with_worker((calc, complete, receive) => {
      let source =
        "let fib(n) = if n < 2 then n else fib(n - 1) + fib(n - 2) in "
        ++ "let go(n) = test n == 0 end; fib(n) in go(^^probe(0))";
      let (next, ready) = streaming_page(calc, complete, source);
      let original = ("0", (["0"], ["0"]), "passing");
      let waiting = ("pending", (["0"], ["0"]), "passing");
      check_stream("the first run", original, ready);
      let edit = m => {
        let left = m => next(m, Test_Undo.edit(Move(Local(Left, ByChar))));
        let at = left(left(next(m, Test_Undo.edit(Move(End)))));
        let asked =
          calc(~edited=true, Test_Undo.apply(at, Test_Undo.insert("1")));
        check_stream("asked", waiting, asked);
        asked;
      };
      let asked = edit(ready);
      switch (receive(~stream=`Worker, true)) {
      | [ack, first, ...rest] =>
        let taken = next(asked, ack);
        check_stream("taken", waiting, taken);
        let partial = next(taken, first);
        check_stream(
          "the first stream",
          ("pending", (["10"], ["0"]), "failing"),
          partial,
        );
        let done_ = List.fold(rest, ~init=partial, ~f=next);
        check_stream(
          "the result",
          ("55", (["10"], ["55"]), "failing"),
          done_,
        );
        let undone = run(calc, complete, done_, Test_Undo.undo);
        check_stream("undone", original, undone);
        let asked = edit(undone);
        let failed =
          List.fold(receive(~timeout=true, true), ~init=asked, ~f=next);
        check_stream(
          "failed before it sent any",
          ("failed", ([], []), "blank"),
          failed,
        );
      | _ => Alcotest.fail("expected acknowledgement, stream and answer")
      };
    });

  let exercise = (perform, measured, expected, m) => {
    let open_ = perform(m, open_call(expected));
    let tall = perform(open_, rows(open_, measured));
    displays(tall, expected, measured);
    tall;
  };
  let edit_undo = (perform, digit, sample, measured, m) => {
    let end_ = perform(m, Test_Undo.edit(Move(End)));
    let at = perform(end_, Test_Undo.edit(Move(Local(Left, ByChar))));
    let edit = perform(at, Test_Undo.insert(Int.to_string(digit)));
    require(
      "edit changed the program",
      !String.equal(Test_Undo.text_of(at), Test_Undo.text_of(edit)),
    );
    let late = perform(edit, rows(at, measured + 7));
    let next = cell(late);
    require(
      "edit closes the stepper",
      Option.is_none(next.editor.editor.syntax.drawers.steps),
    );
    Drawn.check_value(Test_Undo.text_of(late), next);
    Drawn.inspect(next);
    let back = perform(late, Test_Undo.undo);
    require(
      "undo restores the program",
      String.equal(Test_Undo.text_of(at), Test_Undo.text_of(back)),
    );
    displays(back, sample, measured);
    back;
  };

  /* Undo restores the measured stepper as well as its expression. */
  let undo = () =>
    with_worker((calc, complete, _) => {
      let z = Test_TailProbe.zipper("^^probe(1) + 1");
      let (_, samples) = Test_TailProbe.evaluate(z);
      let sample =
        List.hd_exn(Id.Map.find_exn(samples, Test_ProbeSteps.probe_id(z)));
      let a = Drawn.C.Model.mk(Editor.Model.mk(z, ~root=Exp));
      let perform = run(calc, complete);
      let start = perform(two(a, bare("2")), switch_to(0));
      let measured = exercise(perform, 6, sample, start);
      ignore(edit_undo(perform, 2, sample, 6, measured));
    });

  /* With two live cells, neither switching calls nor editing and undoing
     can transfer an answer, a step, or a reservation between drawers. */
  let history = ((source, second, k)) =>
    with_worker((calc, complete, _) => {
      let (x, a, b) = repeated(source);
      let (y, c, d) = repeated(second);
      let perform = run(calc, complete);
      let open_ = exercise(perform);
      let start = run(calc, complete, two(x, y), switch_to(0));
      let (a, b) = k mod 2 == 0 ? (a, b) : (b, a);
      let other = k mod 4 < 2 ? c : d;
      let first = open_(6, a, start);
      let shown = open_(9, other, perform(first, switch_to(1)));
      let foreign = perform(shown, rows(first, 21));
      displays(foreign, other, 9);
      let undo = edit_undo(perform, k mod 10);
      let here = k mod 8 < 4 ? undo(other, 9, foreign) : foreign;
      let again = perform(here, switch_to(0));
      displays(again, a, 6);
      let next = open_(7, b, again);
      let late = perform(next, rows(first, 17));
      displays(late, b, 7);
      let back = undo(b, 7, late);
      displays(perform(back, switch_to(1)), other, 9);
      true;
    });
};

let drawn =
  QuickAndSlow.law(
    ~quick=1,
    ~count=35,
    "after edits, opening, resizing and closing a drawer agrees with reopening the program",
    Fuzz.proof_edits,
    proof_edits,
  )
  @ QuickAndSlow.law(
      ~quick=1,
      ~count=30,
      "after an edit visible samples and proofs leave the same gaps as a fresh editor",
      Fuzz.drawer_cases,
      Drawn.edit_samples,
    )
  @ QuickAndSlow.law(
      ~quick=1,
      ~count=25,
      ~aims=[Drawn.retried],
      "the tallest visible drawer determines every gap",
      Fuzz.drawer_cases,
      Drawn.random,
    )
  @ QuickAndSlow.law(
      ~quick=1,
      ~count=15,
      "steps and proofs sit under the line that ends each one",
      QCheck.(triple(int_bound(3), int_bound(3), int_bound(3))),
      Drawn.columns,
    )
  @ QuickAndSlow.law(
      ~quick=1,
      ~count=8,
      "steps and proofs sharing a term or end tile",
      QCheck.(pair(int_bound(9), int_bound(99))),
      Drawn.shared,
    )
  @ QuickAndSlow.law(
      ~quick=1,
      ~count=6,
      "stepping follows the presence of the auto probe",
      QCheck.int_bound(10),
      Drawn.moving,
    )
  @ QuickAndSlow.law(
      ~quick=1,
      ~count=30,
      ~aims=[Drawn.retried],
      "editing with measured steps leaves the same gaps as a fresh editor after a late report",
      Fuzz.drawer_cases,
      Drawn.edit,
    );

/* A hole after deleting the last operand can still end a probed term. */
let missing_operand = k =>
  require("one row below 1 < ?", Drawn.edit(("1 < 2", 2, k)));
let delete_operand = () =>
  require(
    "steps stay closed and the gap belongs to the visible value",
    Drawn.edit((
      "let n = let f = fun x -> x + 1 in\nf(9) + f(10) in\nn < 2",
      63,
      2,
    )),
  );
/* An unreachable probe leaves its inline marker but no empty row. */
let unreachable = () => {
  let z = Test_TailProbe.zipper("hide $e in 1");
  let id = List.nth_exn(Fuzz.drawer_sites(z), 1);
  let ce = Drawn.start(Fuzz.probes(z, [id]));
  require(
    "the probe stayed on the filter",
    ProbePerform.has_probe(id, ce.editor.editor.state.zipper),
  );
  Drawn.inspect(ce);
};

/* Showing the sample's environment with / must not ask the unchanged
   stepper for a second height, nor cost an extra Undo. */
let sticky = () => {
  let (ce, span) = Drawn.call(("1", 1, 0));
  let (_, tall) = Drawn.measured_steps(ce, span, 7);
  let before = ProbeProj.Settings.sticky^;
  Exn.protect(
    ~finally=() => ProbeProj.Settings.set_sticky(before),
    ~f=
      () => {
        let change =
          Web.Settings.Update.update(
            ~mode=Scratch,
            ~tutorial_reference_available=false,
            ~action=SampleStickyInPlace,
            ~settings=Drawn.settings,
          );
        require(
          "the menu changed",
          !Bool.equal(ProbeProj.Settings.sticky^, before),
        );
        let next = Drawn.calc(~edited=change.is_edit, tall);
        let after = Drawn.update(Drawn.report(tall, 6), next);
        require(
          "the open drawer still owns its report",
          Drawn.height(after, span) == 6,
        );
        require("no Undo for the menu", !change.historic);
      },
  );
};

/* An exercise owns the measured drawer in its cell, independently of
   the source editor it uses to stitch the program on each pass. */
module Stitched = {
  open Web;
  let settings = Language.CoreSettings.on;
  let schedule_action = _ => ();
  let retains = rebuild => {
    let (ce, span) = Drawn.call(("1", 1, 0));
    let opened = Drawn.show(span, ce);
    let measured = Drawn.update(Drawn.report(opened, 7), opened);
    let next =
      Exn.protect(
        ~f=() => rebuild(opened.editor.editor.state.zipper, measured),
        ~finally=WorkerClient.cancel,
      );
    require("same measured height", Drawn.height(next, span) == 7);
    let resized = Drawn.update(Drawn.report(opened, 9), next);
    require("same drawer owner", Drawn.height(resized, span) == 9);
  };

  let tutorial = () =>
    retains((your_impl, user_impl) => {
      let spec = OneLessonPage.lesson("Basics / Holes");
      let m =
        TutorialMode.Model.of_spec(
          ~settings,
          ~instructor_mode=false,
          {
            ...spec,
            your_impl,
          },
        );
      let moved =
        TutorialMode.Update.update(
          ~settings=Drawn.settings,
          ~schedule_action,
          Editor(YourImpl, MainEditor(Perform(Move(End)))),
          {
            ...m,
            cells: {
              ...m.cells,
              user_impl,
            },
          },
        ).
          model;
      let next =
        TutorialMode.Update.calculate(
          ~settings,
          ~autoprobe_mode=Off,
          ~is_edited=false,
          ~schedule_action,
          moved,
        );
      next.cells.user_impl;
    });

  let code = () =>
    retains((your_impl, user_impl) => {
      let spec =
        CodeExercise.blank_spec(
          ~title="t",
          ~module_name="M",
          ~point_distribution={
            test_validation: 10,
            mutation_testing: 40,
            impl_grading: 50,
          },
          ~required_tests=0,
          ~provided_tests=0,
          ~num_wrong_impls=0,
        );
      let m =
        CodeExerciseMode.Model.of_spec(
          ~settings,
          ~instructor_mode=false,
          {
            ...spec,
            your_impl,
          },
        );
      let next =
        CodeExerciseMode.Update.calculate(
          ~settings,
          ~autoprobe_mode=Off,
          ~is_edited=false,
          ~schedule_action,
          {
            ...m,
            cells: {
              ...m.cells,
              user_impl,
            },
          },
        );
      next.cells.user_impl;
    });

  let derivation = () =>
    retains((setup, cell) => {
      let spec = DerivationExercise.blank_spec(~title="t", ~module_name="M");
      let m =
        DerivationExerciseMode.Model.of_spec(
          ~settings,
          ~instructor_mode=false,
          {
            ...spec,
            setup,
          },
        );
      let next =
        DerivationExerciseMode.Update.calculate(
          ~settings,
          ~autoprobe_mode=Off,
          ~is_edited=false,
          ~schedule_action,
          {
            ...m,
            cells: {
              ...m.cells,
              setup: cell,
            },
          },
        );
      next.cells.setup;
    });
};

/* A measurement made before close cannot size a subsequent opening. */
let reopened_call = () => {
  let (ce, span) = Drawn.call(("1", 1, 0));
  let (_, open_) = Drawn.measured_steps(ce, span, 7);
  let late: Drawn.C.Update.t = Drawn.report(open_, 12);
  let closed = Drawn.act(Probe(HideSteps), open_);
  let next = Drawn.show(span, closed);
  let current = Drawn.update(Drawn.report(next, 5), next);
  let after = Drawn.update(late, current);
  require("height from this opening", Drawn.height(after, span) == 5);
  Drawn.inspect(~step=5, after);
};

/* Closing and reopening a proof resets exactly that proof's height. */
let reopened_proof = () => {
  let z = Test_TailProbe.zipper("theorem two = 2 == 2 in\n1");
  let ce = Drawn.start(z);
  let proof = (c: Drawn.C.Model.t) =>
    Id.Map.to_alist(c.editor.editor.syntax.drawers.proofs)
    |> List.hd_exn
    |> snd;
  let key = proof(ce).owner;
  let late: Drawn.C.Update.t = DrawerRows(key, 7);
  let measured = Drawn.update(DrawerRows(key, 9), ce);
  let close =
    Web.CellEditor.Update.calculate(
      ~settings=Language.CoreSettings.on,
      ~drawers=false,
      ~is_edited=false,
      ~statics_mode=Force,
      ~queue_worker=None,
      ~stitch=Fn.id,
      measured,
    );
  let closed = Drawn.update(late, close);
  require(
    "closed proof has no height",
    Id.Map.is_empty(closed.editor.editor.syntax.drawers.proofs),
  );
  let again = Drawn.calc(~edited=false, closed);
  require(
    "reopened proof has its original minimum",
    proof(again).measured_rows == 0,
  );
  Drawn.inspect(again);
  let edited = Drawn.act(Insert("0"), Drawn.act(Move(End), again));
  let after = Drawn.update(late, edited);
  require(
    "ignore the report from the old program",
    proof(after).measured_rows == 0,
  );
  Drawn.inspect(after);
};

let tests = (
  "LiveDrawers",
  [
    Alcotest.test_case(
      "Tutorial keeps the measured steps",
      `Quick,
      Stitched.tutorial,
    ),
    Alcotest.test_case(
      "Code exercise keeps the measured steps",
      `Quick,
      Stitched.code,
    ),
    Alcotest.test_case(
      "Derivation keeps the measured steps",
      `Quick,
      Stitched.derivation,
    ),
    Alcotest.test_case(
      "wait before stepping a retained sample",
      `Quick,
      Drawn.retained_steps,
    ),
    Alcotest.test_case(
      "replace steps on timeout",
      `Quick,
      Drawn.stopped_steps,
    ),
    Alcotest.test_case(
      "pause and resume manual steps",
      `Quick,
      Drawn.pause_steps,
    ),
    Alcotest.test_case(
      "focus the x of f(1) while the paste still awaits checking",
      `Quick,
      Drawn.probe_after_paste,
    ),
    Alcotest.test_case(
      "12 cannot arrive while typing 123",
      `Quick,
      Replay.during_typing,
    ),
    Alcotest.test_case(
      "redo after the answer for 12 arrived on 1",
      `Quick,
      Replay.redo_after_answer,
    ),
    Alcotest.test_case(
      "a stuck let before a manual probe leaves the comment clear",
      `Quick,
      Replay.stuck_manual,
    ),
    Alcotest.test_case(
      "a timeout while opening steps at a manual probe",
      `Quick,
      Replay.timeout_manual,
    ),
    Alcotest.test_case(
      "1+2 waits for a pause before moving the last probe",
      `Quick,
      Drawn.typing,
    ),
    Alcotest.test_case(
      "the final reply for 1 contains only the sample",
      `Quick,
      Replay.wire_sample,
    ),
    Alcotest.test_case(
      "acknowledging 12 keeps the probe and test beside 1",
      `Quick,
      Replay.acknowledged,
    ),
    Alcotest.test_case(
      "Probes and tests stay after an edit until the run sends its own",
      `Slow,
      Replay.first_stream,
    ),
    Alcotest.test_case(
      "f(1) stays until the function is available",
      `Quick,
      Replay.wait_for_steps("abs_int"),
    ),
    /* Sending the closure's environment through the worker can take
       a full quick case on its own. Both bindings are opaque until opened. */
    Alcotest.test_case(
      "f(1) stays while the worker sends a user closure",
      `Slow,
      Replay.wait_for_steps("fun x -> x"),
    ),
    Alcotest.test_case(
      "showing the sample environment preserves the open stepper",
      `Quick,
      sticky,
    ),
    Alcotest.test_case(
      "a timeout replaces both the value and proof of the previous run",
      `Quick,
      Replay.failure,
    ),
    Alcotest.test_case(
      "tail off while its steps have focus",
      `Quick,
      Replay.close_focused(Globals(Set(TailProbe))),
    ),
    Alcotest.test_case(
      "hide steps while they have focus",
      `Quick,
      Replay.close_focused(
        Editors(
          Scratch(CellAction(MainEditor(Perform(Probe(HideSteps))))),
        ),
      ),
    ),
    Alcotest.test_case(
      "switch slides while a proof has focus",
      `Quick,
      Replay.replace_focused(Replay.switch_to(1)),
    ),
    Alcotest.test_case(
      "replace the theorem while its proof has focus",
      `Quick,
      Replay.replace_focused(
        Editors(Scratch(CellAction(MainEditor(Perform(Insert("1")))))),
      ),
    ),
    Alcotest.test_case(
      "timeout while a pending proof has focus",
      `Quick,
      Replay.timeout_focus,
    ),
    Alcotest.test_case(
      "a folded proof cannot take focus",
      `Quick,
      Replay.folded_focus("theorem a = true in 1", "1"),
    ),
    Alcotest.test_case(
      "both proofs sharing a line can take focus until folded",
      `Quick,
      Replay.folded_focus("theorem a = true in theorem b = true in 1", "2"),
    ),
    Alcotest.test_case(
      "a proof above 1 stays put while evaluating 12",
      `Quick,
      Replay.pending_proof,
    ),
    Alcotest.test_case(
      "one run when the acknowledgement and result arrive together",
      `Quick,
      Replay.queued,
    ),
    Alcotest.test_case(
      "1 after switching to 2 stays out of the new drawer",
      `Quick,
      Replay.delayed_value,
    ),
    Alcotest.test_case(
      "1 after switching away and back gets a new request",
      `Quick,
      Replay.cancelled,
    ),
    Alcotest.test_case(
      "reopen a call before its height arrives",
      `Quick,
      reopened_call,
    ),
    Alcotest.test_case(
      "reopen and edit a proof before its height arrives",
      `Quick,
      reopened_proof,
    ),
  ]
  @ drawn
  @ [
    Alcotest.test_case(
      "undo restores the measured steps on the first 1 of 1 + 1",
      `Quick,
      Replay.undo,
    ),
  ]
  @ QuickAndSlow.law(
      ~quick=1,
      ~count=24,
      ~parts=4,
      ~slow_cases=Replay.delivery(Fuzz.drawer_programs),
      "only the current request can finish a drawer after undo and redo",
      Replay.delivery(QCheck.always("2")),
      Replay.answers,
    )
  /* A complete two-cell history exceeds the quick budget even for one
     draw. Undo above uses the same actions in a single small cell. */
  @ QuickAndSlow.law(
      ~parts=3,
      ~count=12,
      "editing, undo and switching calls and cells keep each drawer with its run",
      QCheck.(
        triple(
          make(~print=x => x, Fuzz.drawer_calls),
          make(~print=x => x, Fuzz.drawer_calls),
          int_bound(255),
        )
      ),
      Replay.history,
    )
  @ [
    Alcotest.test_case(
      "no drawer for the filter in hide $e in 1",
      `Quick,
      unreachable,
    ),
    Alcotest.test_case("Backspace in 1 < 2", `Quick, () =>
      missing_operand(2)
    ),
    Alcotest.test_case("Delete in 1 < 2", `Quick, () => missing_operand(3)),
    Alcotest.test_case(
      "Backspace in n < 2 with measured steps",
      `Quick,
      delete_operand,
    ),
    Alcotest.test_case("a proof clears a card", `Quick, () =>
      ignore(Drawn.after_projectors(([], 1, true)))
    ),
    Alcotest.test_case("a proof clears a text box", `Quick, () =>
      ignore(Drawn.after_projectors(([1], 0, false)))
    ),
    Alcotest.test_case(
      "the last row of a probe below a card",
      `Quick,
      Drawn.card_viewport,
    ),
    Alcotest.test_case(
      "a proof on each side of a text box",
      `Quick,
      Drawn.around_box,
    ),
    Alcotest.test_case("steps and proof on one line", `Quick, () =>
      ignore(Drawn.columns((0, 0, 0)))
    ),
    Alcotest.test_case(
      "steps and proof under the last piece of each", `Quick, () =>
      ignore(Drawn.columns((1, 1, 1)))
    ),
    Alcotest.test_case(
      "the last value follows a proof on its line", `Quick, () =>
      ignore(Drawn.displayed_value("theorem a = true in 1"))
    ),
    Alcotest.test_case(
      "a late height after editing with steps and a proof",
      `Quick,
      Drawn.keep_proof,
    ),
  ]
  @ [
    Alcotest.test_case("a late height after switching calls", `Quick, () =>
      require(
        "late height",
        Drawn.delayed_resize("let f = fun x -> x in (f(1), f(2))"),
      )
    ),
    Alcotest.test_case(
      "a late height after splitting a line of proofs",
      `Quick,
      Drawn.split_proofs,
    ),
  ]
  @ QuickAndSlow.law(
      ~count=20,
      "a proof clears the text boxes and cards on its line",
      QCheck.(
        triple(
          list_size(Gen.int_bound(2), int_range(1, 3)),
          int_bound(2),
          bool,
        )
      ),
      Drawn.after_projectors,
    )
  @ QuickAndSlow.law(
      ~quick=1,
      ~count=20,
      "steps ignore a delayed height from a different call of the same probe",
      QCheck.make(~print=x => x, Fuzz.drawer_calls),
      Drawn.delayed_resize,
    )
  @ QuickAndSlow.law(
      ~quick=1,
      ~count=35,
      "the value drawn under the last line agrees with an unprobed evaluation",
      Fuzz.drawer_programs,
      Drawn.displayed_value,
    )
  @ [
    Alcotest.test_case(
      "click the value switch twice",
      `Quick,
      Replay.value_switch,
    ),
    Alcotest.test_case(
      "Escape from 1 keeps the value of 12",
      `Quick,
      Replay.leave_value("Escape", false),
    ),
    Alcotest.test_case(
      "Ctrl+Up from 1 keeps the value of 12",
      `Quick,
      Replay.leave_value("ArrowUp", true),
    ),
    Alcotest.test_case(
      "the same pin switches between inline and final",
      `Quick,
      Drawn.switch_pin,
    ),
  ],
);
