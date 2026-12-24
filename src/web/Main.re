open Util;
open Js_of_ocaml;
open Web;
module Bonsai = Bonsai_web_proc.Bonsai;
open Bonsai.Let_syntax;

let scroll_to_caret = ref(true);

/* Per-slide scroll memory for tutorial mode. Each slide remembers where the
   user last left it; revisiting a slide restores that scroll position, while
   a slide that's never been scrolled opens at the top. */
let slide_scrolls: ref(list((int, float))) = ref([]);
let pending_scroll_restore: ref(option(float)) = ref(None);

/* The page as of the last update, saved when the page is hidden or
   unloaded: autosave waits for a second of quiet, so a quick reload or
   close would otherwise lose the last edits. */
let latest_page: ref(option(Page.Model.t)) = ref(None);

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

/* The editor that RefractorShift keeps in place, a key for it, and the drawer
   rows of every cell on the page, as a drawer in one moves those below it.
   In multi-cell views (tutorials, exercises) the cell being worked in need
   not be get_editor's fixed one; the key names the cell so switching cells
   rebaselines. */
let shift_editor = (page: Page.Model.t) => {
  let key = Editors.Model.editor_key(page.editors);
  let (key, editor) =
    switch (
      Editors.Selection.get_cursor_info(
        ~settings=page.globals.settings,
        ~inject=_ => Ui_effect.Ignore,
        ~selection=page.selection,
        page.editors,
      ).
        editor
    ) {
    | Some(e) => (key ++ "/" ++ Editors.Selection.show(page.selection), e)
    | None => (key, Page.Update.get_editor(page).editor)
    };
  let cells =
    Page.Update.get_problem_editors(page)
    |> List.concat_map(~f=snd)
    |> List.map(~f=(cell: CodeEditable.Model.t) =>
         cell.editor.syntax.refractor_rows
       );
  (key, editor, cells);
};

/* Whether an action leaves the open scratchpad slide or mode. Autosave writes
   only the open slide, so what a share link opened has to be saved first. */
let leaves_slide = (action: Page.Update.t): bool =>
  switch (action) {
  | Editors(SwitchMode(_) | ShowConfig(_))
  | Editors(Scratch(SwitchSlide(_) | AddSlide | AddDrvSlide)) => true
  | Editors(
      Scratch(
        CellAction(_) | RefreshStatics | AgentAction(_) | DrvAction(_) |
        ResetCurrent |
        InitImportScratchpad(_) |
        FinishImportScratchpad(_) |
        Export |
        Encode |
        RenameSlide |
        DeleteSlide,
      ) |
      Configuration(_) |
      Tutorial(_) |
      Exercises(_),
    )
  | Globals(_)
  | ExplainThis(_)
  | MakeActive(_)
  | Benchmark(_)
  | Refresh
  | Start
  | Save => false
  };

let apply =
    (
      model: CrashHandling.Model.t,
      action: CrashHandling.Update.t,
      ~schedule_action,
      ~schedule_autosave,
    )
    : CrashHandling.Model.t => {
  restart_caret_animation();
  let was_crashed = Option.is_some(CrashHandling.current_exception^);

  if (leaves_slide(action)) {
    ShareLink.before_leaving_slide(
      ~crashed=Option.is_some(CrashHandling.current_exception^), ~save=() =>
      Page.Store.save(model.model.current.current)
    );
  };

  let open_content = (m: CrashHandling.Model.t) =>
    Editors.Model.open_content(m.model.current.current.editors);

  /* This function is split into two phases, update and calculate.
     The intention is that eventually, the calculate phase will be
     done automatically by incremental calculation. */
  // ---------- UPDATE PHASE ----------
  let updated: Updated.t(CrashHandling.Model.t) =
    CrashHandling.Update.update(
      ~import_log=Log.import,
      ~get_log_and=Log.get_and,
      ~schedule_action,
      action,
      model,
    );
  // ---------- CALCULATE PHASE ----------
  let model' =
    CrashHandling.Update.calculate(
      ~schedule_action,
      ~is_edited=updated.is_edit,
      ~dynamics=true,
      model,
      updated.model,
    );
  switch (action) {
  | Page.Update.Save =>
    ShareLink.after_save(
      ~crashed=Option.is_some(CrashHandling.current_exception^),
    )
  | Globals(_)
  | Editors(_)
  | ExplainThis(_)
  | MakeActive(_)
  | Benchmark(_)
  | Refresh
  | Start => ()
  };
  ShareLink.after_change(
    ~crashed=was_crashed || Option.is_some(CrashHandling.current_exception^),
    ~changed=() => !Poly.equal(open_content(model), open_content(model')),
    ~save=() => Page.Store.save(model'.model.current.current),
  );

  latest_page := Some(model'.model.current.current);
  if (updated.is_edit) {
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
        ...List.Assoc.remove(slide_scrolls^, ~equal=Int.equal, prev),
      ];
    pending_scroll_restore :=
      Some(
        List.Assoc.find(slide_scrolls^, ~equal=Int.equal, next)
        |> Option.value(~default=0.),
      );
    scroll_to_caret := false;
  | _ => ()
  };
  model';
};

let start = default_model => {
  let%sub save_scheduler = BonsaiUtil.Alarm.alarm;
  let%sub (app_model, app_inject) =
    Bonsai.state_machine_with_input(
      ~sexp_of_model=CrashHandling.Model.sexp_of_t,
      ~sexp_of_action=CrashHandling.Update.sexp_of_t,
      ~equal=CrashHandling.Model.equal,
      ~apply_action=
        (ctx, input) => {
          let schedule_event =
            Bonsai.Apply_action_context.schedule_event(ctx);
          let schedule_action = x =>
            schedule_event(Bonsai.Apply_action_context.inject(ctx, x));
          let schedule_autosave = action =>
            switch (input) {
            | Bonsai.Computation_status.Active((_, alarm_inject)) =>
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
      Bonsai.Value.return(Core.Time_ns.Span.of_sec(0.1)),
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
      ~sexp_of_model=BonsaiUtil.SizeObserver.Size.sexp_of_t,
      ~equal=BonsaiUtil.SizeObserver.Size.equal,
      size,
      ~callback=
        app_inject
        |> Bonsai.Value.map(~f=(i, rect: BonsaiUtil.SizeObserver.Size.t) => {
             JsUtil.set_css_custom_property(
               "--row-height-px",
               sprintf("%fpx", rect.height),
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
    Haz3lcore.ProbeProj.ResizeCursor.install();
    Haz3lcore.FocusEffect.install_press_tracking();
    /* Not while the crash screen is up: that would save the state that
       crashed, and every reload would crash again. Autosave already skips
       saving then (CrashHandling drops actions during an exception). */
    JsUtil.on_page_leave(() =>
      if (ShareLink.may_save_on_leave(
            ~crashed=Option.is_some(CrashHandling.current_exception^),
          )) {
        Option.iter(latest_page^, ~f=page =>
          HazelDB.kv_journal(() => Page.Store.save(page))
        );
      }
    );
    /* A held key is only followed while the window has focus */
    JsUtil.on_window_blur(() =>
      schedule_action(Page.Update.Globals(SetMetaDown(false)))
    );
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
            on_startup(x =>
              x |> app_inject |> Bonsai.Effect.Expert.handle(~on_exn=raise)
            ),
            (),
          ),
          // Initialize evaluation on a worker
          app_inject(Start),
        ]);
      },
    );

  let%sub shift_editor = {
    let%arr model = app_model;
    shift_editor(model.model.current.current);
  };
  let%sub () =
    Bonsai.Edge.before_display(
      {
        let%map (editor_key, editor, cells) = shift_editor;
        Bonsai.Effect.of_sync_fun(
          () =>
            RefractorShift.before_render(
              ~editor_key,
              ~own=editor.syntax.refractor_rows,
              ~cells,
            ),
          (),
        );
      },
    );

  // Triggers after every update
  let after_display = {
    let%map model = app_model
    and (shift_key, shift_editor, cells) = shift_editor
    and app_inject = app_inject;
    Bonsai.Effect.of_sync_fun(
      () => {
        let font_metrics = model.model.current.current.globals.font_metrics;
        /* First what completes the layout, as all else measures it.
           Stagger multi-row offside displays clear of code and of each
           other (top-down priority, first-fit), per code container; then
           size the cells to their displays. */
        ProbeStagger.update(~font_metrics);
        ScrollWidth.fit_code_boxes();
        /* Before anything scrolls: it undoes any scrolling since the render */
        RefractorShift.update(
          ~editor_key=shift_key,
          ~font_metrics,
          ~syntax=shift_editor.syntax,
          ~cells,
          shift_editor.state.zipper,
        );
        if (scroll_to_caret.contents) {
          scroll_to_caret := false;
          JsUtil.scroll_cursor_into_view_if_needed();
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
        /* Scroll-compensate when focus bar appears/disappears */
        JsUtil.setup_focus_bar_scroll_compensation();
        SampleAnchor.consume();
        OpenMenu.close_undrawn();
        /* Update floating elements (probe menus) to viewport coordinates,
           once what they hang from has its place */
        FloatingElement.setup_scroll_listener();
        FloatingElement.update_all();
        seed_visible_rows(model, ~dispatch=a =>
          app_inject(a) |> Bonsai.Effect.Expert.handle(~on_exn=raise)
        );
        model.model.current.current.globals.settings.core.statics
          ? Animation.go() : ();
      },
      (),
    );
  };
  let%sub () = Bonsai.Edge.after_display(after_display);

  // View function
  let%arr app_model = app_model
  and app_inject = app_inject;
  try(
    CrashHandling.View.view(
      ~get_log_and=Log.get_and,
      ~inject=app_inject,
      app_model,
    )
  ) {
  | exc =>
    print_endline("ERROR: Exception during view: " ++ Exn.to_string(exc));
    WebUtil.Node.div(
      ~attrs=[WebUtil.Attr.id("page")],
      [WebUtil.Node.text("An error occurred.")],
    );
  };
};

CoverageExport.install();

/* Booted through JsUtil.when_browser_ready (below), so only once the
   browser check in index.html allows it. */
let boot = (): unit =>
  switch (JsUtil.Fragment.get_current()) {
  | Some("debug") => DebugMode.go()
  | None
  | Some(_) =>
    /* Start the eval worker now, while the page is idle waiting on
       IndexedDB, not on first use. First use comes in the middle of a
       calculation, and a worker created while the main thread is busy does
       not start running until that task ends, in Chrome as in Firefox
       (Firefox even loads the worker's script through the main thread). On
       the Livelit Playground's largest slides, statics held Firefox's main
       thread for 20+ s, so the worker never acknowledged, the page reported
       "Evaluation timed out", and the slide never drew. Created here, it is
       loaded and listening before the first request. */
    ignore(WorkerClient.get_worker());
    /* Load all IndexedDB data, then construct model and start Bonsai.
       The hazelnut loading spinner (in index.html) stays visible until
       Bonsai renders its first frame. */
    HazelDB.kv_load_all(() => {
      /* The user's theme, before the first frame and whatever mode they are
         in. The inline script in index.html has already themed the loading
         screen from the same cache; this validates it and fills a miss. */
      ConfigurationMode.apply_theme_at_startup();
      let model = CrashHandling.Model.load();
      let default_model =
        CrashHandling.Update.calculate(
          ~schedule_action=_ => (),
          ~is_edited=true,
          ~dynamics=false,
          model,
          model,
        );
      Bonsai_web.Start.start(
        start(default_model),
        ~bind_to_element_with_id="container",
      );
    });
  };

JsUtil.when_browser_ready(boot);
