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
let pending_scroll_restore: ref(option(unit => unit)) = ref(None);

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

/* Give the browser a layout with the blink class removed. Adding
   it back before paint restarts the animation without a forced reflow. */
let restart_caret_animation = {
  let blink = Js.string("blink");
  let restart =
    AfterLayout.once(() => {
      let caret = JsUtil.get_elem_by_id_opt("caret");
      () => Option.iter(caret, ~f=el => el##.classList##add(blink));
    });
  () =>
    Option.iter(
      JsUtil.get_elem_by_id_opt("caret"),
      ~f=el => {
        el##.classList##remove(blink);
        restart();
      },
    );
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

let apply =
    (
      model: CrashHandling.Model.t,
      action: CrashHandling.Update.t,
      ~schedule_action,
      ~schedule_autosave,
    )
    : CrashHandling.Model.t => {
  restart_caret_animation();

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
    /* Until a restore lands the pane belongs to the first slide we
       left. An intermediate slide never owned that scroll position. */
    if (Option.is_none(pending_scroll_restore^)) {
      slide_scrolls :=
        [
          (prev, JsUtil.main_scroll_top()),
          ...List.Assoc.remove(slide_scrolls^, ~equal=Int.equal, prev),
        ];
    };
    let top =
      List.Assoc.find(slide_scrolls^, ~equal=Int.equal, next)
      |> Option.value(~default=0.);
    pending_scroll_restore :=
      Some(
        () => {
          pending_scroll_restore := None;
          JsUtil.set_main_scroll_top(top);
        },
      );
    scroll_to_caret := false;
  | (Some(_), None) => pending_scroll_restore := None
  | (Some(_), Some(_))
  | (None, Some(_))
  | (None, None) => ()
  };
  model';
};

/* The resize event sees the new layout. The last intersection report
   still describes the caret before that resize, including any manual
   scroll away from it. Track just the displayed editor's caret. */
let follow_caret_on_resize = () => {
  let owner = ref(None);
  let visible = ref(false);
  let observe = (entries, _) =>
    Js.to_array(entries)
    |> Array.iter(
         ~f=(entry: Js.t(IntersectionObserver.intersectionObserverEntry)) =>
         Option.iter(owner^, ~f=((_, caret)) =>
           if (phys_equal(entry##.target, Js.Unsafe.coerce(caret))) {
             visible := Js.to_bool(entry##.isIntersecting);
           }
         )
       );
  let observer =
    [%js new IntersectionObserver.intersectionObserver](
      Js.wrap_callback(observe),
      IntersectionObserver.empty_intersection_observer_options(),
    );
  let height = ref(Dom_html.window##.innerHeight);
  let resize = _ => {
    let now = Dom_html.window##.innerHeight;
    if (now < height^ && visible^ && Option.is_none(pending_scroll_restore^)) {
      let before = owner^;
      AfterLayout.scroll(
        () =>
          if (phys_equal(before, owner^)) {
            JsUtil.scroll_cursor_into_view_if_needed();
          },
        (),
      );
    };
    height := now;
    Js._true;
  };
  ignore(
    Dom_html.addEventListener(
      Dom_html.window,
      Dom_html.Event.make("resize"),
      Dom_html.handler(resize),
      Js._false,
    ),
  );
  editor_key => {
    let current =
      Option.map(JsUtil.get_elem_by_id_opt("caret"), ~f=caret =>
        (editor_key, caret)
      );
    if (!
          Option.equal(
            Tuple2.equal(~eq1=String.equal, ~eq2=phys_equal),
            current,
            owner^,
          )) {
      observer##disconnect;
      visible := false;
      owner := current;
      Option.iter(current, ~f=((_, caret)) => observer##observe(caret));
    };
  };
};

let start = default_model => {
  let track =
    if (IntersectionObserver.is_supported()) {
      follow_caret_on_resize();
    } else {
      _ => ();
    };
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
      if (Option.is_none(CrashHandling.current_exception^)) {
        Option.iter(latest_page^, ~f=page =>
          HazelDB.kv_journal(() => Page.Store.save(page))
        );
      }
    );
    /* A held key is only followed while the window has focus */
    JsUtil.on_window_blur(() =>
      schedule_action(Page.Update.Globals(SetMetaDown(false)))
    );
    /* A new font changes the specimen's size. Zoom can also change
       pixel rounding without a size report. Measure both the same way. */
    let font_metrics = () => {
      let (col_width, row_height) = JsUtil.font_metrics_from_specimen();
      () => {
        JsUtil.set_css_custom_property(
          "--row-height-px",
          sprintf("%fpx", row_height),
        );
        schedule_action(
          Page.Update.Globals(
            SetFontMetrics({
              row_height,
              col_width,
            }),
          ),
        );
      };
    };
    JsUtil.watch_font(JsUtil.get_elem_by_id("font-specimen"), font_metrics);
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
        let globals = model.model.current.current.globals;
        EditorLayout.after_display(
          ~font_metrics=globals.live.font_metrics,
          ~editor_key=shift_key,
          ~cells,
          ~editor=shift_editor,
          ~reveal=scroll_to_caret^,
          ~restore=pending_scroll_restore^,
          ~animate=globals.settings.core.statics,
          ~follow_rows=() => {
            let action = CrashHandling.View.follow_rows(model);
            () =>
              Option.iter(action, ~f=a =>
                app_inject(a) |> Bonsai.Effect.Expert.handle(~on_exn=raise)
              );
          },
        );
        track(shift_key);
        scroll_to_caret := false;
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
       Bonsai renders its first frame. The load's phases are listed under
       the nut (LoadTimeline, index.html); the scripts have run by here. */
    LoadTimeline.phase("reading saved state");
    HazelDB.kv_load_all(_pairs => {
      /* The user's theme, before the first frame and whatever mode they are
         in. The inline script in index.html has already themed the loading
         screen from the same cache; this validates it and fills a miss. */
      LoadTimeline.phase("applying theme");
      ConfigurationMode.apply_theme_at_startup();
      LoadTimeline.phase("loading program");
      let model = CrashHandling.Model.load();
      /* Joined with "loading program" rather than marked as type checking:
         is_edited=true makes StaticsDebounce.consume defer statics until
         after the first frame (and dynamics=false skips evaluation), so this
         call only finishes preparing the loaded model (syntax, cursor info,
         highlights) for the first view. */
      let default_model =
        CrashHandling.Update.calculate(
          ~schedule_action=_ => (),
          ~is_edited=true,
          ~dynamics=false,
          model,
          model,
        );
      /* index.html ends this phase when the editor replaces the loading
         screen, and the list when that frame is drawn */
      LoadTimeline.phase("first view");
      Bonsai_web.Start.start(
        start(default_model),
        ~bind_to_element_with_id="container",
      );
    });
  };

JsUtil.when_browser_ready(boot);
