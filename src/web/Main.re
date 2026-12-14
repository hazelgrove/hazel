open Util;
open Js_of_ocaml;
open Web;
open Bonsai.Let_syntax;

let scroll_to_caret = ref(true);

/* Per-slide scroll memory for tutorial mode. Each slide remembers where the
   user last left it; revisiting a slide restores that scroll position, while
   a slide that's never been scrolled opens at the top. */
let slide_scrolls: ref(list((int, float))) = ref([]);
let pending_scroll_restore: ref(option(float)) = ref(None);

/* The current tutorial slide index, if the app is in tutorial mode. */
let tutorial_slide = (m: CrashHandling.Model.t): option(int) =>
  switch (m.model.current.current.editors) {
  | Editors.Model.Tutorial(tm) => Some(tm.current)
  | _ => None
  };

let restart_caret_animation = () =>
  // necessary to trigger reflow
  // <https://css-tricks.com/restart-css-animation/>
  try({
    let caret_elem = JsUtil.get_elem_by_id("caret");
    caret_elem##.classList##remove(Js.string("blink"));
    let _ = caret_elem##getBoundingClientRect;
    caret_elem##.classList##add(Js.string("blink"));
  }) {
  | _ => ()
  };

/* Seed the culling range on the first frame it's needed, so culling activates
   on load rather than only after the first scroll. Reads the DOM only while
   visible_rows is None, so it adds no per-frame layout. */
let seed_visible_rows =
    (model: CrashHandling.Model.t, ~dispatch: Page.Update.t => unit): unit => {
  let page = model.model.current.current;
  let needed =
    Editors.Model.supports_viewport_culling(page.editors)
    && Globals.VisibleRows.tracked(page.globals.settings)
    && Option.is_none(page.globals.visible_rows);
  if (needed) {
    switch (JsUtil.code_viewport_geometry()) {
    | None => ()
    | Some((scroll_top, client_height)) =>
      dispatch(
        Page.Update.Globals(
          UpdateVisibleRows(
            Globals.VisibleRows.compute(
              ~scroll_top,
              ~client_height,
              ~row_height=page.globals.font_metrics.row_height,
              (),
            ),
          ),
        ),
      )
    };
  };
};

let apply_action =
    (
      model: CrashHandling.Model.t,
      action: CrashHandling.Update.t,
      ~schedule_action,
      ~schedule_autosave,
    )
    : CrashHandling.Model.t => {
  /* (^ticket(722)) a livelit's transient event only asks for a redraw: no caret reflow, no calculate phase */
  let repaint_only =
    switch (action) {
    | Page.Update.LivelitRepaint => true
    | _ => false
    };
  if (!repaint_only) {
    restart_caret_animation();
    /* (^report(51)) the outline is built again, on its own, after the paint */
    Page.OutlineAsync.stale := true;
  };

  /* This function is split into two phases, update and calculate.
     The intention is that eventually, the calculate phase will be
     done automatically by incremental calculation. */
  // ---------- UPDATE PHASE ----------
  let t_update = Util.BenchMarks.on() ? Util.BenchMarks.now() : 0.;
  let updated: Updated.t(CrashHandling.Model.t) =
    CrashHandling.Update.update(
      ~import_log=Log.import,
      ~get_log_and=Log.get_and,
      ~schedule_action,
      action,
      model,
    );
  /* the action's constructor path, two levels deep, off its sexp: asked
     for only for an edit (its sexp may carry a worker's whole result) */
  let edit_label =
    lazy({
      let rec head = (depth: int, sx: Sexplib.Sexp.t): string =>
        switch (sx) {
        | Sexplib.Sexp.Atom(a) => a
        | Sexplib.Sexp.List([Sexplib.Sexp.Atom(a), inner, ..._])
            when depth > 0 =>
          a ++ "/" ++ head(depth - 1, inner)
        | Sexplib.Sexp.List([Sexplib.Sexp.Atom(a), ..._]) => a
        | _ => "?"
        };
      head(2, CrashHandling.Update.sexp_of_t(action));
    });
  /* which actions count as edits (each one costs a statics/eval recompute):
     the perf journal names them */
  if (updated.is_edit) {
    Util.PerfTimer.record("edit-action/" ++ Lazy.force(edit_label), 0.);
  };
  /* (^report(51)) any action's constructor path, as the tags of its
     blocks (the first field at each level), for actions that are not edits:
     cheap, unlike its sexp, which may carry a worker's whole result */
  let rec tag_path = (depth: int, o: Obj.t): string =>
    if (Obj.is_int(o)) {
      "c" ++ string_of_int(Obj.obj(o): int);
    } else if (depth == 0) {
      "";
    } else {
      let t = Obj.tag(o);
      if (t >= Obj.no_scan_tag || Obj.size(o) == 0) {
        "";
      } else {
        string_of_int(t) ++ "/" ++ tag_path(depth - 1, Obj.field(o, 0));
      };
    };
  /* (^report(46)) the update on the benchmark timeline, an edit by name */
  if (Util.BenchMarks.on()) {
    Util.BenchMarks.mark(
      ~at=t_update,
      ~extra=[
        ("ms", Util.BenchMarks.num(Util.BenchMarks.now() -. t_update)),
        (
          "edit",
          Util.BenchMarks.str(updated.is_edit ? Lazy.force(edit_label) : ""),
        ),
        ("tags", Util.BenchMarks.str(tag_path(7, Obj.repr(action)))),
      ],
      "update",
    );
  };
  // ---------- CALCULATE PHASE ----------
  let model' =
    repaint_only
      ? updated.model
      : Util.BenchMarks.time("calculate", () =>
          CrashHandling.Update.calculate(
            ~schedule_action,
            ~is_edited=updated.is_edit,
            ~dynamics=true,
            model,
            updated.model,
          )
        );

  if (updated.save) {
    schedule_autosave(
      BonsaiUtil.Alarm.Action.SetAlarm(
        Core.Time_ns.add(Core.Time_ns.now(), Core.Time_ns.Span.of_sec(1.0)),
      ),
    );
  } else {
    schedule_autosave(
      BonsaiUtil.Alarm.Action.SnoozeAlarm(
        Core.Time_ns.add(Core.Time_ns.now(), Core.Time_ns.Span.of_sec(1.0)),
      ),
    );
  };
  /* Runs before the re-render, so caret_in_view sees the layout the user is
     looking at, not the one this action is about to make. */
  switch (updated.scroll) {
  | Updated.Always => scroll_to_caret := true
  | IfCaretVisible when JsUtil.caret_in_view() => scroll_to_caret := true
  | IfCaretVisible
  | Never => ()
  };
  /* When the tutorial slide changes, stash the outgoing slide's scroll
     position and queue a restore of the incoming slide's saved position
     (the top, for slides that have never been scrolled). The restore takes
     precedence over scroll-to-caret so a fresh slide opens at its prompt. */
  switch (tutorial_slide(model), tutorial_slide(updated.model)) {
  | (Some(prev), Some(next)) when prev != next =>
    slide_scrolls :=
      [
        (prev, JsUtil.main_scroll_top()),
        ...List.remove_assoc(prev, slide_scrolls^),
      ];
    pending_scroll_restore :=
      Some(
        List.assoc_opt(next, slide_scrolls^) |> Option.value(~default=0.),
      );
    scroll_to_caret := false;
  | _ => ()
  };
  model';
};

/* (^report(51)) The autosave writes the page's model to storage and
   changes nothing in it, so it does not go through the update: the very
   same model comes back, and the page draws nothing again. Through the
   update, the wrappers made a new model record, so each autosave (a
   second after each step on the Witch) cost a calculate (11 ms), a whole
   view (25 ms), the outline built again (20 to 30 ms) and the caret's
   blink restarted, on top of its own 37 to 46 ms. */
let apply =
    (
      model: CrashHandling.Model.t,
      action: CrashHandling.Update.t,
      ~schedule_action,
      ~schedule_autosave,
    )
    : CrashHandling.Model.t =>
  switch (action) {
  | Page.Update.Save =>
    Util.BenchMarks.time("autosave", () =>
      try(Page.Store.save(model.model.current.current)) {
      | exn => print_endline("autosave failed: " ++ Printexc.to_string(exn))
      }
    );
    model;
  | _ => apply_action(model, action, ~schedule_action, ~schedule_autosave)
  };

let start = default_model => {
  let%sub save_scheduler = BonsaiUtil.Alarm.alarm;
  let%sub (app_model, app_inject) =
    Bonsai.state_machine1(
      (module CrashHandling.Model),
      (module CrashHandling.Update),
      ~apply_action=
        (~inject, ~schedule_event, input) => {
          let schedule_action = x => schedule_event(inject(x));
          let schedule_autosave = action =>
            switch (input) {
            | Active((_, alarm_inject)) =>
              schedule_event(alarm_inject(action))
            | Inactive => ()
            };
          apply(~schedule_action, ~schedule_autosave);
        },
      ~default_model,
      save_scheduler,
    );

  // Autosave every second
  let save_effect =
    Bonsai.Value.map(~f=g => g(Page.Update.Save), app_inject);
  let%sub () = BonsaiUtil.Alarm.listen(save_scheduler, ~event=save_effect);

  let replay_effect = {
    let%map app_inject = app_inject
    and model = app_model;
    Ui_effect.Many(
      model.model.replay_toggle
        ? [app_inject(Page.Update.Globals(Log(NextLog)))] : [],
    );
  };

  let%sub () =
    Bonsai.Clock.every(
      ~when_to_start_next_effect=`Wait_period_after_previous_effect_finishes_blocking,
      Core.Time_ns.Span.of_sec(0.1),
      replay_effect,
    );

  // Update font metrics on resize
  let%sub size =
    BonsaiUtil.SizeObserver.observer(
      () => JsUtil.get_elem_by_id("font-specimen"),
      ~default=
        BonsaiUtil.SizeObserver.Size.{
          width: 10.,
          height: 10.,
        },
    );
  let%sub () =
    /* Note: once Bonsai is threaded through the system, we won't need
       on_change here */
    Bonsai.Edge.on_change(
      (module BonsaiUtil.SizeObserver.Size),
      size,
      ~callback=
        app_inject
        |> Bonsai.Value.map(~f=(i, rect: BonsaiUtil.SizeObserver.Size.t) => {
             JsUtil.set_css_custom_property(
               "--row-height-px",
               Printf.sprintf("%fpx", rect.height),
             );
             /* one code column, for a stylesheet that must line up with
                the text grid (proj-livelit.css: the syntax toggle's
                columns) */
             JsUtil.set_css_custom_property(
               "--col-width-px",
               Printf.sprintf("%fpx", rect.width),
             );
             i(
               Page.Update.Globals(
                 SetFontMetrics({
                   row_height: rect.height,
                   col_width: rect.width,
                 }),
               ),
             );
           }),
    );

  // Other Initialization
  let on_startup = (schedule_action, ()): unit => {
    /* Identify non-dev builds in the page title */
    if (!BuildMeta.is_clean_dev) {
      Dom_html.document##.title := Js.string("hazel · " ++ BuildMeta.label);
    };
    Os.is_mac :=
      Dom_html.window##.navigator##.platform##toUpperCase##indexOf(
        Js.string("MAC"),
      )
      >= 0;
    JsUtil.focus_page();
    JsUtil.install_text_selection_guards();
    Haz3lcore.FocusEffect.install_press_tracking();
    /* Re-measure font metrics on zoom (DPR change). ResizeObserver
     * doesn't fire on zoom because CSS-level dimensions don't change,
     * but getBoundingClientRect returns different values due to
     * device-pixel rounding at different zoom levels. */
    JsUtil.on_dpr_change(() => {
      let (col_width, row_height) = JsUtil.font_metrics_from_specimen();
      schedule_action(
        Page.Update.Globals(
          SetFontMetrics({
            row_height,
            col_width,
          }),
        ),
      );
    });
    /* A deep link's slide and panel are settled before Bonsai starts, but its
       caret is an action, and there is no editor to act on until the model is
       up. `scroll_to_caret` because a Point move does not ask for a scroll --
       it comes from a click, which is already in view -- and a link's does
       not: the span it names is the whole reason someone followed it. */
    switch (DeepLink.action()) {
    | None => ()
    | Some(action) =>
      schedule_action(Page.Update.Globals(ActiveEditor(action)));
      scroll_to_caret := true;
    };
    // Sync log count from database
    Log.sync_count();
  };
  let%sub () =
    BonsaiUtil.OnStartup.on_startup(
      {
        let%map app_inject = app_inject;
        Bonsai.Effect.Many([
          // Initialize state
          Bonsai.Effect.of_sync_fun(
            on_startup(x => x |> app_inject |> Bonsai.Effect.Expert.handle),
            (),
          ),
          // Initialize evaluation on a worker
          app_inject(Start),
        ]);
      },
    );

  // Triggers after every update
  let after_display = {
    let%map model = app_model
    and app_inject = app_inject;
    Bonsai.Effect.of_sync_fun(
      () =>
        Util.BenchMarks.time("after display", () => {
          if (scroll_to_caret.contents) {
            scroll_to_caret := false;
            CaretReveal.reveal();
          } else {
            ();
          };
          /* restore the incoming tutorial slide's remembered scroll position */
          switch (pending_scroll_restore^) {
          | Some(target) =>
            pending_scroll_restore := None;
            JsUtil.set_main_scroll_top(target);
          | None => ()
          };
          /* Handle scheduled probe focus from step-into (see FocusEffect) */
          let _ = Haz3lcore.FocusEffect.execute();
          /* restore probe focus dropped by vdom reorder moves */
          Haz3lcore.FocusEffect.keep_focus();
          /* and splice focus dropped when an edit rebuilds the code view */
          Haz3lcore.FocusEffect.keep_splice_focus();
          /* Scroll-compensate when focus bar appears/disappears */
          JsUtil.setup_focus_bar_scroll_compensation();
          /* Update floating elements (probe menus) to viewport coordinates */
          FloatingElement.setup_scroll_listener();
          FloatingElement.update_all();
          let editor =
            Page.Update.get_editor(model.model.current.current).editor;
          let zipper = editor.state.zipper;
          let measured = Haz3lcore.CachedSyntax.measured(editor.syntax);
          let font_metrics = model.model.current.current.globals.font_metrics;
          RefractorShift.update(
            ~editor_key=
              Editors.Model.editor_key(model.model.current.current.editors),
            ~font_metrics,
            ~refractor_rows=editor.syntax.refractor_rows,
            ~measured,
            zipper,
          );
          /* stagger multi-row offside displays clear of code and of each
             other (top-down priority, first-fit), per code container */
          ProbeStagger.update(~font_metrics);
          /* it only writes now: its measuring waits for AfterLayout, so
             where it sits among these updates does not matter */
          ScrollWidth.update(
            ~measured,
            ~refractor_rows=editor.syntax.refractor_rows,
            ~sample_focus=zipper.refractors.sample_focus,
            ~font_metrics,
            ~visible_rows=model.model.current.current.globals.visible_rows,
          );
          OutlineFollow.update();
          SampleAnchor.consume();
          seed_visible_rows(model, ~dispatch=a =>
            app_inject(a) |> Bonsai.Effect.Expert.handle
          );
          DrawerRows.update(
            ~row_height=font_metrics.row_height,
            ~relayout=
              () =>
                app_inject(Page.Update.Globals(RelayoutDrawers))
                |> Bonsai.Effect.Expert.handle,
            /* a step taken: once the drawer has its rows, show the new step */
            ~reveal=
              ProbeSteps.reveal^
                ? Some(
                    () => {
                      ProbeSteps.reveal := false;
                      JsUtil.reveal_last(".probe-stepper .step-border");
                    },
                  )
                : None,
          );
          JsUtil.observe_drawer_width(~report=cols =>
            if (cols != Haz3lcore.ProbeProj.Settings.s^.drawer.width) {
              app_inject(Page.Update.Globals(UpdateDrawerWidth(cols)))
              |> Bonsai.Effect.Expert.handle;
            }
          );
          model.model.current.current.globals.settings.core.statics
            ? Animation.go() : ();
        }),
      (),
    );
  };
  let%sub () = Bonsai.Edge.after_display(after_display);

  // View function
  let%arr app_model = app_model
  and app_inject = app_inject;
  try(
    /* (^report(46)) the page's view, on the benchmark timeline: its virtual
       DOM made, not yet diffed against the last or patched in */
    Util.BenchMarks.time("view", () =>
      CrashHandling.View.view(
        ~get_log_and=Log.get_and,
        ~inject=app_inject,
        app_model,
      )
    )
  ) {
  | exc =>
    print_endline(
      "ERROR: Exception during view: " ++ Printexc.to_string(exc),
    );
    WebUtil.Node.div(
      ~attrs=[WebUtil.Attr.id("page")],
      [WebUtil.Node.text("An error occurred.")],
    );
  };
};

/* (^ticket(1018)) The code font's cell, measured before the first frame as
   the #font-specimen observer measures it once Bonsai has drawn it (a span
   of class code, fixed off screen): the first frame was drawn at the 10x10
   default, so the observer's first report changed every editor's metrics
   and Gnome World's whole program was drawn a second time (~0.8 s, and its
   layout). If this disagrees with the observer, the observer's report wins,
   as before. */
let measure_font_metrics = (): option(FontMetrics.t) => {
  let body = Dom_html.document##.body;
  let span = Dom_html.createSpan(Dom_html.document);
  span##.className := Js.string("code");
  span##setAttribute(
    Js.string("style"),
    Js.string("position: fixed; left: 100%"),
  );
  Dom.appendChild(span, Dom_html.document##createTextNode(Js.string("X")));
  Dom.appendChild(body, span);
  let rect = span##getBoundingClientRect;
  let col_width = rect##.right -. rect##.left;
  let row_height = rect##.bottom -. rect##.top;
  Dom.removeChild(body, span);
  col_width > 0. && row_height > 0.
    ? Some({
        row_height,
        col_width,
      })
    : None;
};

let with_font_metrics =
    (font_metrics: FontMetrics.t, m: CrashHandling.Model.t)
    : CrashHandling.Model.t => {
  let page = m.model.current.current;
  {
    model: {
      ...m.model,
      current: {
        ...m.model.current,
        current: {
          ...page,
          globals: {
            ...page.globals,
            font_metrics,
          },
        },
      },
    },
  };
};

CoverageExport.install();

switch (JsUtil.Fragment.get_current()) {
| Some("debug") => DebugMode.go()
| _ =>
  /* Start the eval worker now, while the page is idle waiting on
     IndexedDB, not on first use. Firefox loads a worker's script through
     the main thread, so a worker first created mid-calculation -- whose
     statics held the main thread for 20+ s on the Livelit Playground's
     largest slides -- could not even load until the calculation ended:
     it never acknowledged, the page reported "Evaluation timed out", and
     the slide never drew. Created here, it is loaded and listening before
     the first request. (Chromium fetches worker scripts off the main
     thread, which is why it never showed there.) */
  /* (^ticket(1018)) the load's phases, on the benchmark timeline: the
     scripts run (hazel.js's modules initialized) by here */
  Util.BenchMarks.mark("boot: modules initialized");
  ignore(WorkerClient.get_worker());
  /* Load all IndexedDB data, then construct model and start Bonsai.
     The hazelnut loading spinner (in index.html) stays visible until
     Bonsai renders its first frame. */
  HazelDB.kv_load_all(_pairs => {
    /* The user's theme, before the first frame and whatever mode they are
       in. The inline script in index.html has already themed the loading
       screen from the same cache; this validates it and fills a miss. */
    Util.BenchMarks.mark("boot: IndexedDB loaded");
    ConfigurationMode.apply_theme_at_startup();
    let model =
      Util.BenchMarks.time("boot: model loaded", () =>
        CrashHandling.Model.load()
      );
    let model =
      switch (measure_font_metrics()) {
      | Some(fm) => with_font_metrics(fm, model)
      | None => model
      };
    let default_model =
      Util.BenchMarks.time("boot: first calculate, no dynamics", () =>
        CrashHandling.Update.calculate(
          ~schedule_action=_ => (),
          ~is_edited=true,
          ~dynamics=false,
          model,
          model,
        )
      );
    Util.BenchMarks.mark("boot: Bonsai starts");
    Bonsai_web.Start.start(
      start(default_model),
      ~bind_to_element_with_id="container",
    );
  });
};
