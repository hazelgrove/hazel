open Haz3lcore;
open Util;

/* Dedicated ConfigurationMode module for handling different types of configuration
   with side effects. Currently supports ColorScheme configuration.

   This has a lot of overlap with ScratchMode as they're both full slide editors but configuration slides can not be added/deleted
   and each has a side effect after evaluation */

module Model = {
  [@deriving (show({ with_path: false }), sexp, yojson, enumerate)]
  type config_type =
    | ColorScheme
    | Shortcuts;

  /* A config slide: its editor and the coding agent working on it. Like a
     Scratch code slide, each has its own agent, so a conversation about the
     color scheme does not follow you to the shortcuts. */
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type slide = AgentSlide.t;

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    current: int,
    configs: list((config_type, slide)),
    dormant_agents: list(config_type),
  };

  let mk_slide = AgentSlide.create;

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type persistent = (
    int,
    list((string, option(CellEditor.Model.persistent))),
  );

  let get_current_slide = (model: t): (config_type, slide) => {
    List.nth_exn(model.configs, model.current);
  };

  let get_current_config = (model: t): (config_type, CellEditor.Model.t) => {
    let (config_type, slide) = get_current_slide(model);
    (config_type, slide.editor);
  };

  /* A slide by its config type, which, unlike its position, an action
     scheduled now still names correctly when it arrives later. */
  let get_slide = (config_type: config_type, model: t): slide =>
    List.Assoc.find_exn(~equal=Poly.equal, model.configs, config_type);

  let put_slide = (config_type: config_type, slide: slide, model: t): t => {
    ...model,
    configs:
      List.map(model.configs, ~f=((ct, s)) =>
        (ct, Poly.equal(ct, config_type) ? slide : s)
      ),
  };

  let put_current_editor = (editor: CellEditor.Model.t, model: t): t => {
    let (ct, slide) = get_current_slide(model);
    put_slide(
      ct,
      {
        ...slide,
        editor,
      },
      model,
    );
  };

  let get_current_config_type = (model: t): config_type => {
    get_current_config(model) |> fst;
  };

  /* `configs` is built by mapping over `all_of_config_type`, so a config's
     position in that enumeration is its index into `configs`. */
  let switch_config = (config_type: config_type, model: t): t =>
    switch (
      List.findi(all_of_config_type, ~f=(_, ct) =>
        Poly.equal(ct, config_type)
      )
      |> Option.map(~f=fst)
    ) {
    | Some(current) => {
        ...model,
        current,
      }
    | None => model
    };

  let config_name_of_type = (config_type: config_type): string => {
    switch (config_type) {
    | ColorScheme => "Color Scheme"
    | Shortcuts => "Shortcuts"
    };
  };

  /* The key a slide is persisted under, deliberately separate from the name
     it displays under: one is storage, the other is UI text, and coupling
     them is how a rename becomes a silent data migration.

     No version in the key. It used to carry one, so that a slide saved
     against an older contract would not be restored into a newer build --
     but a slide that no longer satisfies the contract simply yields no
     colors, and `apply_theme_at_startup` treats that as "use the defaults"
     (every palette var has a literal default in variables.css). Resetting
     the slide is how the user gets a working one back. That is a better
     answer than a version we have to remember to bump, and it covers shapes
     no bump would have anticipated. */
  let persistence_key = (config_type: config_type): string => {
    switch (config_type) {
    | ColorScheme => "Colors"
    | Shortcuts => "Shortcuts"
    };
  };

  let type_of_persistence_key = (key: string): option(config_type) => {
    List.find(all_of_config_type, ~f=config_type =>
      String.equal(persistence_key(config_type), key)
    );
  };

  /* The built-in source for each config slide, used as both the initial
     buffer and the baseline for "has the user changed this?". */
  let default_source = (config_type: config_type): PersistentZipper.t => {
    switch (config_type) {
    | ColorScheme => ColorConfiguration.source
    | Shortcuts => ShortcutConfiguration.source
    };
  };

  /* The type a config slide's editor is analyzed against. */
  let expected_type = config_type =>
    switch (config_type) {
    | ColorScheme => Some(ColorConfiguration.expected_type)
    | Shortcuts => Some(ShortcutConfiguration.expected_type)
    };

  let changed = {
    let against = ct =>
      PersistentZipper.changed_from_source(~root=Exp, default_source(ct));
    let colors = against(ColorScheme);
    let shortcuts = against(Shortcuts);
    fun
    | ColorScheme => colors
    | Shortcuts => shortcuts;
  };

  let persist = (model: t): persistent => (
    model.current,
    List.map(
      ~f=
        ((config_type: config_type, { editor: m, _ }: slide)) => {
          /* the agent is stored on its own key; see [AgentStore] */
          let name = persistence_key(config_type);
          let current_zipper = m.editor.editor.state.zipper;
          (
            name,
            changed(config_type, current_zipper)
              ? Some(CellEditor.Model.persist(m)) : None,
          );
        },
      model.configs,
    ),
  );

  let unpersist = (~settings, (current, slides): persistent): t => {
    let get_persistent =
        ((s: string, m: option(CellEditor.Model.persistent))) => {
      let config_type =
        switch (type_of_persistence_key(s)) {
        | Some(ct) => ct
        | None =>
          // Fallback to first config type if name is not recognized
          List.hd_exn(all_of_config_type)
        };
      (
        config_type,
        Option.value_or_thunk(m, ~default=() =>
          default_source(config_type)
          |> CellEditor.Model.from_persistent_zipper(~root=Exp)
        )
        |> CellEditor.Model.unpersist(~settings)
        |> mk_slide,
      );
    };
    {
      dormant_agents: [],
      current:
        List.findi(all_of_config_type, ~f=(_, config_type) =>
          String.equal(
            persistence_key(config_type),
            List.nth_exn(slides, current) |> fst,
          )
        )
        |> Option.value_map(~default=0, ~f=fst),
      configs:
        List.map(
          ~f=
            (config_type: config_type) =>
              List.find_map(
                ~f=
                  s =>
                    String.equal(fst(s), persistence_key(config_type))
                      ? Some(get_persistent(s)) : None,
                slides,
              )
              |> Option.value_or_thunk(~default=() =>
                   (
                     config_type,
                     default_source(config_type)
                     |> CellEditor.Model.from_persistent_zipper(~root=Exp)
                     |> CellEditor.Model.unpersist(~settings)
                     |> mk_slide,
                   )
                 ),
          all_of_config_type,
        ),
    };
  };
};

module StoreConfig =
  Store.F({
    [@deriving (show({ with_path: false }), sexp, yojson)]
    type t = Model.persistent;
    let key = Store.Configuration;
    /* Every slide untouched, i.e. None, the same shape `Model.persist`
       gives an unedited config. Storing the built-in source as Some(..)
       here would read as an edit wherever this is saved (`reset`, or Export
       All of a never-visited Configuration followed by Import All), pinning
       that copy of the default so later changes to it never arrive. */
    let default = () => (
      0,
      List.map(
        ~f=c => (Model.persistence_key(c), None),
        Model.all_of_config_type,
      ),
    );
  });

/* Each slide's agent conversation lives on its own key, in the layout of
   [AgentPersist] (`config:<persistence key>:agent`), rather than inside
   StoreConfig: that blob is rewritten on every autosave, and a long
   conversation is far too large to serialize that often. */
module AgentStore = {
  let prefix = "config";

  let dormant = (model: Model.t, ct) =>
    List.mem(model.dormant_agents, ct, ~equal=Poly.equal);

  /* Save every opened slide, including background replies. An unopened
     slide still has a placeholder that must never overwrite its chat. */
  let save_open = (~autosave, ~keep, model: Model.t): unit =>
    List.iter(model.configs, ~f=((ct, { agent, _ }: Model.slide)) =>
      if (!dormant(model, ct) && keep(ct)) {
        AgentPersist.save_if_changed(
          ~autosave,
          prefix,
          Model.persistence_key(ct),
          agent,
        );
      }
    );

  let save = (~autosave, model) =>
    save_open(~autosave, ~keep=_ => true, model);

  /* Undo can restore a placeholder before the reverted chat is autosaved.
     The next activation will read that chat from storage. */
  let save_left = (~from, to_) =>
    save_open(~autosave=false, ~keep=dormant(to_), from);

  let activate = (model: Model.t) => {
    let (ct, slide) = Model.get_current_slide(model);
    if (!dormant(model, ct)) {
      model;
    } else {
      let model = {
        ...model,
        dormant_agents:
          List.filter(model.dormant_agents, ~f=other =>
            !Poly.equal(ct, other)
          ),
      };
      switch (AgentPersist.load(prefix, Model.persistence_key(ct))) {
      | Some(agent) =>
        Model.put_slide(
          ct,
          {
            ...slide,
            agent: Agent.Persistent.unpersist(agent),
          },
          model,
        )
      | None => model
      };
    };
  };

  let load = (model: Model.t) =>
    activate({
      ...model,
      dormant_agents: List.map(model.configs, ~f=fst),
    });

  /* Export reads both keys, including a chat that has not been opened.
     Import replaces both so no conversation from the destination survives. */
  [@deriving sexp]
  type archive = (
    Model.persistent,
    list((Model.config_type, Agent.Persistent.t)),
  );

  let export_all = () => {
    let chats =
      List.filter_map(Model.all_of_config_type, ~f=ct =>
        AgentPersist.load(prefix, Model.persistence_key(ct))
        |> Option.map(~f=agent => (ct, agent))
      );
    (StoreConfig.load(), chats) |> sexp_of_archive |> Sexplib.Sexp.to_string;
  };

  let import_all = data => {
    let archive =
      try(Some(data |> Sexplib.Sexp.of_string |> archive_of_sexp)) {
      /* Exceptions are open. Any decoding failure leaves the programs and
         their conversations unreadable as a unit, so write neither. */
      | _ => None
      };
    Option.iter(
      archive,
      ~f=((programs, chats)) => {
        StoreConfig.save(programs);
        List.iter(
          Model.all_of_config_type,
          ~f=ct => {
            let agent =
              List.Assoc.find(chats, ct, ~equal=Poly.equal)
              |> Option.value_or_thunk(~default=() =>
                   Agent.Persistent.persist(Agent.Utils.init())
                 );
            AgentPersist.save(prefix, Model.persistence_key(ct), agent);
          },
        );
      },
    );
  };
};

/* ── The color theme, applied at startup ───────────────────────────────

   HARD REQUIREMENT: the user's theme applies in EVERY mode. `Editors` loads
   and calculates only the mode you are in, and the config side effect below
   only fires while Config mode is open — so before this existed, setting dark
   mode and switching to Scratch gave you back the light stylesheet defaults
   on the next load. The theme therefore has to be established here, at
   startup, with no reference to which mode is active.

   The committed slide is not evaluated at all: its theme is a committed
   table (ColorConfiguration.theme_of_slide). A changed one is cached, because
   the slide is a ~500-line Hazel program whose parse, statics and evaluation
   take hundreds of milliseconds, and in the app the colors normally arrive
   with the Web Worker's evaluation result, well after the first frame. On a
   cache miss it is evaluated synchronously instead of being left unthemed —
   once, and only when the slide or the contract has changed.

   The cache lives in localStorage, not the IndexedDB store, because an inline
   <head> script reads it to theme the loading screen before the first paint;
   IndexedDB only opens asynchronously, by which time the spinner has painted.

   Format is newline-delimited — key, then name/value pairs — because a CSS
   color value cannot contain a newline, so nothing needs escaping and the
   inline script stays three lines. */
let theme_storage_key = "HAZEL_THEME";

/* Which slide the colors come from: the user's if they have edited it, the
   built-in source otherwise. One definition, used for both the cache key and
   the fallback evaluation, so those two can never disagree about the source. */
let colors_source = ((_, slides): Model.persistent): PersistentZipper.t =>
  switch (
    List.Assoc.find(
      slides,
      Model.persistence_key(ColorScheme),
      ~equal=String.equal,
    )
  ) {
  | Some(Some({ editor: { zipper, _ }, _ }: CellEditor.Model.persistent)) => zipper
  | Some(None)
  | None => ColorConfiguration.source
  };

/* Keyed on the committed table's stamp and the slide TEXT.

   The stamp changes with the contract's variable names and with the code that
   computes colors, as far as that moves a committed color, so a cache written
   by an older build is not taken for this one's. It comes first: the head
   script in index.html compares it before painting anything.

   Text rather than the persisted slot, so a slot holding the built-in text
   as `Some(..)` (e.g. one stored by an older build) keys the same as an
   untouched `None`: both paint the same colors, and since a stale key only
   means "recompute", keying the slot would just miss the cache. */
let theme_key = (persistent: Model.persistent): string =>
  Printf.sprintf(
    "%s:%d",
    Lazy.force(ColorConfiguration.table_stamp),
    Hashtbl.hash(colors_source(persistent).backup_text),
  );

let apply_colors = (vars: list((string, string))): unit =>
  List.iter(
    ~f=((var, color)) => JsUtil.set_css_custom_property("--" ++ var, color),
    vars,
  );

/* Encode/decode kept pure and separate from storage: the inline <head>
   script in index.html parses this same format, so an off-by-one or a
   delimiter that turns up inside a value would quietly yield a partial
   theme rather than an error. Test_ConfigurationMode round-trips it. */
let encode_theme = (~key: string, vars: list((string, string))): string =>
  String.concat(
    ~sep="\n",
    [key, ...List.concat_map(~f=((n, v)) => [n, v], vars)],
  );

/* Names are stored bare; every reader adds the `--`, as `apply_colors` does. */
let decode_theme =
    (blob: string): option((string, list((string, string)))) =>
  switch (String.split(blob, ~on='\n')) {
  | [] => None
  | [key, ...rest] =>
    let rec pairs = (
      fun
      | [name, value, ...tl] => [(name, value), ...pairs(tl)]
      | _ => []
    );
    Some((key, pairs(rest)));
  };

let write_theme_cache = (~key: string, vars: list((string, string))): unit =>
  JsUtil.set_local_storage(theme_storage_key, encode_theme(~key, vars));

let read_theme_cache = (): option((string, list((string, string)))) =>
  JsUtil.get_local_storage(theme_storage_key)
  |> Option.map(~f=decode_theme)
  |> Option.join;

/* Paint a theme and cache it. Nothing on failure -- deliberately. A slide
   that does not satisfy the contract, on startup or in the middle of an edit,
   leaves the last theme up and leaves the cache holding it, so the editor
   stays in the colors the user chose while they go and fix the slide, across
   a reload too. Snapping to the defaults instead would hand someone a bright
   editor to repair a dark theme in. With no cache to fall back on there is
   nothing painted, and the literal defaults in theme-generated.css show. */
let paint_theme = (~key: string, vars: list((string, string))): unit =>
  if (!List.is_empty(vars)) {
    apply_colors(vars);
    write_theme_cache(~key, vars);
  };

/* Called before the app starts, so the first frame is already themed. */
let apply_theme_at_startup = (): unit => {
  let persistent = StoreConfig.load();
  let key = theme_key(persistent);
  let source = colors_source(persistent);
  let cached = read_theme_cache();
  let vars =
    switch (cached) {
    /* Not for the committed slide, whose table is as quick to read. */
    | Some((cached_key, vars))
        when
          !ColorConfiguration.is_committed(source)
          && String.equal(cached_key, key)
          && !List.is_empty(vars) => vars
    | Some(_)
    | None => ColorConfiguration.theme_of_slide(source)
    };
  switch (vars, cached) {
  /* The slide is no theme. The cache may be from another build, which the
     head script does not paint: old colors are still the user's, so paint
     them here, and leave the cache as it is. */
  | ([], Some((_, last))) => apply_colors(last)
  | _ => paint_theme(~key, vars)
  };
};

/* Applied on every successful evaluation of a config slide.

   Colors is a direct DOM effect: CSS variables live on the document, so they
   outlive any re-render on their own. Shortcuts cannot do that — the command
   palette is rebuilt from scratch on every cursor change — so it records the
   override table in settings instead, where the palette build reads it and
   persistence carries it across reloads. */
/* What is currently painted on the document, so `reconcile_colors` can tell
   whether anything needs doing. Physical equality is the right test: the
   evaluated value is shared, so an unchanged result is the same object, and
   the worst a false negative costs is an idempotent rewrite of 269 CSS
   variables. */
let applied_theme: ref(option(Language.Exp.t)) = ref(None);

let apply_color_theme = (model: Model.t, value: Language.Exp.t): unit => {
  paint_theme(
    ~key=theme_key(Model.persist(model)),
    ColorConfiguration.css_vars_of_value(value),
  );
  applied_theme := Some(value);
};

module Update = {
  open Updated;

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | CellAction(CellEditor.Update.t)
    | SlideResult(Model.config_type, EvalResult.Update.t)
    /* Routed by slide rather than to the current one: agent replies arrive
       asynchronously, possibly after you switched slides. */
    | AgentAction(Model.config_type, Agent.Update.Action.t)
    | SwitchConfig(int)
    | ResetCurrent
    | RefreshStatics;

  let asked_of = (model: Model.t, key: WorkerServer.key): option(int) =>
    Model.type_of_persistence_key(key)
    |> Option.bind(~f=ct => Model.get_slide(ct, model).editor.result.asked);

  let calculate_slide = (~schedule_action, ~asked, config_type) =>
    EvalRequest.calculate_slide(
      ~key=Model.persistence_key(config_type),
      ~asked,
      ~dispatch=a => schedule_action(SlideResult(config_type, a)),
      ~ana=?Model.expected_type(config_type),
    );

  let update =
      (
        ~schedule_action,
        ~apply_settings: Settings.Update.t => unit,
        ~settings: Settings.t,
        action: t,
        model: Model.t,
      )
      : Updated.t(Model.t) => {
    let background = ct =>
      !Poly.equal(ct, Model.get_current_config_type(model));
    let calculate = ct =>
      calculate_slide(
        ~schedule_action,
        ~asked=asked_of(model),
        ct,
        ~statics_mode=StaticsMode.Normal,
      );
    let update_result = (ct, action: EvalResult.Update.t) => {
      let slide = Model.get_slide(ct, model);
      let* updated_slide =
        AgentSlide.result(
          ~settings,
          ~background=background(ct),
          action,
          slide,
        );
      /* Only an accepted final answer changes the configuration. */
      switch (action) {
      | Answer(request_id, UpdateResult(ResultOk({ result, _ })))
          when EvalResult.Model.takes_answer(request_id, slide.editor.result) =>
        switch (ct) {
        | ColorScheme => apply_color_theme(model, result)
        | Shortcuts =>
          apply_settings(
            SetShortcutOverrides(
              ShortcutConfiguration.overrides_of_value(result),
            ),
          )
        }
      | Answer(
          _,
          UpdateResult(_) | ToggleStepper | StepperAction(_) |
          EvalEditorAction(_) |
          StartStreamingEval |
          MergeStreamingEval(_) |
          Answer(_) |
          TheoremsAction(_),
        )
      | UpdateResult(_)
      | ToggleStepper
      | StepperAction(_)
      | EvalEditorAction(_)
      | StartStreamingEval
      | MergeStreamingEval(_)
      | TheoremsAction(_) => ()
      };
      phys_equal(updated_slide, slide)
        ? model : Model.put_slide(ct, updated_slide, model);
    };
    switch (action) {
    | CellAction(ResultAction(a)) =>
      update_result(Model.get_current_config_type(model), a)
    | CellAction(MainEditor(_) as a) =>
      let* editor =
        CellEditor.Update.update(
          ~settings,
          a,
          Model.get_current_config(model) |> snd,
        );
      Model.put_current_editor(editor, model);
    | SlideResult(ct, a) => update_result(ct, a)
    | AgentAction(ct, _) when AgentStore.dormant(model, ct) =>
      return_quiet(model)
    | AgentAction(ct, a) =>
      let* slide =
        AgentSlide.update(
          ~settings,
          ~schedule_action=a => schedule_action(AgentAction(ct, a)),
          ~background=background(ct),
          ~calculate=calculate(ct),
          a,
          Model.get_slide(ct, model),
        );
      Model.put_slide(ct, slide, model);
    | SwitchConfig(i) =>
      AgentStore.activate({
        ...model,
        current: i,
      })
      |> Updated.return
    | ResetCurrent =>
      let (config_type, ed) = Model.get_current_config(model);
      Option.iter(ed.result.asked, ~f=WorkerClient.abandon);
      let current_key = Model.persistence_key(config_type);
      WorkerClient.retain(key => !String.equal(key, current_key));
      let source = Model.default_source(config_type);
      /* resets the program, not the conversation about it */
      Model.put_current_editor(
        source
        |> CellEditor.Model.from_persistent_zipper(~root=Exp)
        |> CellEditor.Model.unpersist(~settings),
        model,
      )
      |> Updated.return;
    | RefreshStatics =>
      CodeWithStatics.StaticsDebounce.force_on_next := true;
      model |> Updated.return_quiet(~recalculate=true);
    };
  };
  let reconcile_colors = (model: Model.t) => {
    let colors = Model.get_slide(ColorScheme, model);
    switch (EvalResult.Model.get_value(colors.editor.result), applied_theme^) {
    | (Some(value), Some(painted)) when phys_equal(value, painted) => ()
    | (Some(value), _) => apply_color_theme(model, value)
    | (None, _) => ()
    };
  };

  let restore = (~settings, ~schedule_action, model: Model.t) => {
    let current_ct = Model.get_current_config_type(model);
    let restored_asked = ref([]);
    let asked = key =>
      switch (List.Assoc.find(restored_asked^, key, ~equal=String.equal)) {
      | Some(a) => a
      | None => asked_of(model, key)
      };
    {
      ...model,
      configs:
        List.map(
          model.configs,
          ~f=((ct, slide)) => {
            let key = Model.persistence_key(ct);
            let restored =
              AgentSlide.restore(
                ~settings,
                ~background=!Poly.equal(ct, current_ct),
                ~calculate=
                  (~settings, ~autoprobe_mode, ~is_edited, editor) => {
                    let editor =
                      calculate_slide(
                        ~schedule_action,
                        ~asked,
                        ct,
                        ~settings,
                        ~autoprobe_mode,
                        ~is_edited,
                        ~statics_mode=StaticsMode.Normal,
                        editor,
                      );
                    restored_asked :=
                      List.Assoc.add(
                        restored_asked^,
                        ~equal=String.equal,
                        key,
                        editor.result.asked,
                      );
                    editor;
                  },
                slide,
              );
            (ct, restored);
          },
        ),
    };
  };

  let calculate =
      (
        ~settings,
        ~autoprobe_mode,
        ~schedule_action,
        ~is_edited,
        model: Model.t,
      )
      : Model.t => {
    let statics_mode =
      CodeWithStatics.StaticsDebounce.consume(~is_edited, ~schedule_refresh=() =>
        schedule_action(RefreshStatics)
      );
    let (config_type, ed) = Model.get_current_config(model);
    let new_ed =
      calculate_slide(
        ~schedule_action,
        ~asked=asked_of(model),
        config_type,
        ~settings,
        ~autoprobe_mode,
        ~is_edited,
        ~statics_mode,
        ed,
      );
    let model = Model.put_current_editor(new_ed, model);
    /* The painted theme is DOM state, so unlike a rendered view it does not
       follow the model on its own -- something has to put it back. Applying it
       when an evaluation ARRIVES is not enough: undo installs a whole snapshot
       and never replays the actions that built it, so the buffer and the
       printed result go back while the document keeps the colors of a future
       that was undone. Reconciling here, against whatever model is current,
       covers undo and every other path that swaps a model in wholesale. */
    reconcile_colors(model);
    model;
  };
};
module Selection = {
  open Cursor;

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | Cell(CellEditor.Selection.t)
    | TextBox;

  let get_cursor_info =
      (~inject: Update.t => Ui_effect.t(unit), ~selection, model: Model.t)
      : cursor(Update.t) => {
    switch (selection) {
    | Cell(selection) =>
      let+ a =
        CellEditor.Selection.get_cursor_info(
          ~inject=a => inject(CellAction(a)),
          ~selection,
          Model.get_current_config(model) |> snd,
        );
      Update.CellAction(a);
    | TextBox => empty
    };
  };

  let jump_to_tile = (tile, model: Model.t): option((Update.t, t)) =>
    CellEditor.Selection.jump_to_tile(
      tile,
      Model.get_current_config(model) |> snd,
    )
    |> Option.map(~f=((x, y)) => (Update.CellAction(x), Cell(y)));
};
module View = {
  type event =
    | MakeActive(Selection.t);
  let view =
      (
        ~globals,
        ~signal: event => 'a,
        ~inject: Update.t => 'a,
        ~selected: option(Selection.t),
        model: Model.t,
      ) => {
    [
      CellEditor.View.view(
        ~globals,
        ~signal=
          fun
          | MakeActive(selection) => signal(MakeActive(Cell(selection))),
        ~inject=a => inject(CellAction(a)),
        ~selected=
          switch (selected) {
          | Some(Selection.Cell(s)) => Some(s)
          | _ => None
          },
        ~locked=false,
        ~lines=true,
        Model.get_current_config(model) |> snd,
      ),
    ];
  };

  let top_bar = (~inject: Update.t => 'a, model: Model.t) => {
    EditorModeView.view(
      ~edit_buttons=false,
      ~nav_buttons=false,
      ~signal=
        fun
        | Previous =>
          inject(
            SwitchConfig(
              (model.current + List.length(model.configs) - 1)
              mod List.length(model.configs),
            ),
          )
        | Next =>
          inject(
            SwitchConfig((model.current + 1) mod List.length(model.configs)),
          )
        | Add => Virtual_dom.Vdom.Effect.Ignore
        | Rename => Virtual_dom.Vdom.Effect.Ignore
        | Delete => Virtual_dom.Vdom.Effect.Ignore,
      ~indicator=
        EditorModeView.indicator_select(
          ~signal=i => inject(SwitchConfig(i)),
          model.current,
          List.map(
            ~f=
              ((config_type, _)) =>
                SlidePath.of_string(Model.config_name_of_type(config_type)),
            model.configs,
          ),
        ),
      (),
    );
  };

  let file_menu = (~globals: Globals.t, ~inject: Update.t => 'a, _: Model.t) => {
    let export_button_for_init =
      Widgets.button_named(
        Icons.export,
        _ => globals.inject_global(ExportForInit),
        ~tooltip="Export for Init",
      );

    let file_group_scratch =
      NutMenu.item_group("File", [export_button_for_init]);

    let reset_button =
      Widgets.button_named(
        Icons.trash,
        _ => {
          let confirmed =
            JsUtil.confirm(
              "Are you SURE you want to reset this configuration? You will lose any existing settings.",
            );
          if (confirmed) {
            inject(ResetCurrent);
          } else {
            Virtual_dom.Vdom.Effect.Ignore;
          };
        },
        ~tooltip="Reset Editor",
      );

    let reparse =
      Widgets.button_named(
        Icons.backpack,
        _ => globals.inject_global(ActiveEditor(Reparse)),
        ~tooltip="Reparse Editor",
      );

    let reset_hazel =
      Widgets.button_named(
        Icons.bomb,
        _ => {
          let confirmed =
            JsUtil.confirm(
              "Are you SURE you want to reset Hazel to its initial state? You will lose any existing code that you have written, and course staff have no way to restore it!",
            );
          if (confirmed) {
            HazelDB.clear_all();
            Js_of_ocaml.Dom_html.window##.location##reload;
          };
          Virtual_dom.Vdom.Effect.Ignore;
        },
        ~tooltip="Reset Hazel (LOSE ALL DATA)",
      );

    let reset_group_scratch =
      NutMenu.item_group("Reset", [reset_button, reparse, reset_hazel]);

    [file_group_scratch, reset_group_scratch];
  };
};
