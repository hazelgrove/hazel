open Haz3lcore;
open Virtual_dom.Vdom;
open Util;
open Language;
open Node;
open Poly;

let stitched_results =
  DerivationExercise.map_stitched((_, cell_editor: CellEditor.Model.t) =>
    cell_editor.result.result
    |> Calc.save
    |> Calc.get_saved_opt
    |> (
      fun
      | Some(ProgramResult.ResultOk(r)) => Some(r.result)
      | Some(ResultFail(_))
      | Some(ResultPending(_))
      | None => None
    )
  );

let verified_tree =
    (
      editors: DerivationExercise.p(Editor.t),
      cells: DerivationExercise.stitched(CellEditor.Model.t),
    ) =>
  DrvGrading.VerifiedTree.mk(
    editors,
    ~stitched_results=stitched_results(cells),
  );

module Model = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type editing_flags = {
    editing_title: bool,
    editing_module_name: bool,
    editing_prompt: bool,
  };

  let editing_flags_false = {
    editing_title: false,
    editing_module_name: false,
    editing_prompt: false,
  };

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    spec: DerivationExercise.spec,
    editors: DerivationExercise.p(Editor.t),
    cells: DerivationExercise.stitched(CellEditor.Model.t),
    verified_tree: DrvGrading.VerifiedTree.t,
    pos: DerivationExercise.pos,
    editing_flags,
  };

  let of_spec = (~settings as _, ~instructor_mode as _: bool, spec) => {
    let editors =
      DerivationExercise.mapi(spec, pos =>
        Editor.Model.mk(~root=DerivationExercise.root_of_pos(pos))
      );
    let term_item_to_cell =
        (item: DerivationExercise.TermItem.t): CellEditor.Model.t => {
      CellEditor.Model.mk(item.editor);
    };
    let cells =
      DerivationExercise.stitch_term(editors)
      |> DerivationExercise.map_stitched(_ => term_item_to_cell);
    let verified_tree = verified_tree(editors, cells);
    let pos = DerivationExercise.Prelude;
    {
      pos,
      spec,
      editors,
      cells,
      verified_tree,
      editing_flags: editing_flags_false,
    };
  };

  let is_editable =
      (
        ~instructor_mode,
        ~scratch_mode=false,
        ~trees: list('a),
        pos: DerivationExercise.pos,
      )
      : bool =>
    /* In the unified scratch/derivation mode, all positions are freely
       editable (there is no instructor/student distinction, and no goal
       conclusion that should be locked). */
    if (scratch_mode) {
      true;
    } else {
      switch (pos) {
      | Prelude => instructor_mode
      | Setup => true
      | Trees(i, Value) when i + 1 == List.length(trees) => instructor_mode
      | Trees(_) => true
      };
    };

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type persistent = DerivationExercise.persistent_state;

  let persist = (exercise: t): persistent => {
    DerivationExercise.map(exercise.editors, editor =>
      editor.state.zipper |> PersistentZipper.persist
    );
  };

  /* Saved state only restores the editors. `spec` stays the registered one,
     which scoring reads. */
  let unpersist =
      (~settings, ~instructor_mode, persistent: persistent, spec): t => {
    let saved =
      DerivationExercise.mapi(persistent, pos =>
        PersistentZipper.unpersist(~root=DerivationExercise.root_of_pos(pos))
      );
    {
      ...of_spec(~settings, ~instructor_mode, saved),
      spec,
    };
  };

  /* What a student's export holds of saved work: the cells a student can edit,
     and all else as the exercise has it. */
  let students_part =
      (saved: persistent, ~spec: DerivationExercise.spec): persistent => {
    let own = DerivationExercise.map(spec, PersistentZipper.persist);
    let cells =
      DerivationExercise.mapi(saved, (pos, cell) =>
        if (is_editable(~instructor_mode=false, ~trees=saved.trees, pos)) {
          cell;
        } else {
          let selection: DerivationExercise.pos =
            switch (pos) {
            /* the goal: a student may have added trees before it */
            | Trees(_, path) => Trees(List.length(own.trees) - 1, path)
            | Prelude
            | Setup => pos
            };
          DerivationExercise.main_editor_of_state(~selection, own);
        }
      );
    {
      ...own,
      prelude: cells.prelude,
      setup: cells.setup,
      trees: cells.trees,
    };
  };

  let get_derivation_info_at = (pos: DerivationExercise.pos, model: t) => {
    let trees = model.verified_tree;
    let eds = model.editors;
    switch (pos) {
    | Trees(i, pos) =>
      let nth_of = (trees, i) =>
        Option.bind(List.nth(trees, i), ~f=Tree.nth_opt(_, pos));
      Option.bind(nth_of(trees, i), ~f=res =>
        Option.map(nth_of(eds.trees, i), ~f=ed =>
          switch (ed, res) {
          | (Just({ rule: Some(rule), _ }), { rule: None, _ }) =>
            Language.(
              switch (RuleImage.to_rule(eds.rule_set, rule)) {
              | Some(rule) => {
                  ...res,
                  rule:
                    Some({
                      rule,
                      spec: RuleSpec.of_spec(rule),
                    }),
                }
              | None => res
              }
            )
          | _ => res
          }
        )
      );
    | Prelude
    | Setup => None
    };
  };

  /* Editors whose problems should appear in the Problems sidebar, each
     paired with a display label. Only cells that are actually rendered are
     listed: the Prelude is shown in exercise mode but not in scratch /
     documentation Drv slides, and abbreviation tree nodes carry no editor
     (`None` in `cells.trees`, dropped below). Read-only cells (e.g. the
     student-mode Prelude or the goal conclusion) are still shown and
     jumpable, so they stay. All tree judgement editors are bundled into a
     single "Derivation" group (multi-source, so per-row line numbers are
     suppressed since L# would refer to different editors' geometries).
     Trees are walked in postorder so within-tree order matches the visual
     top-to-bottom layout (premises above the conclusion); trees themselves
     are in display order. */
  let get_problem_editors =
      (~scratch_mode: bool, model: t)
      : list((option(string), list(CodeEditable.Model.t))) => {
    let rec postorder = (Tree.Node(v, c)) =>
      List.concat_map(~f=postorder, c) @ [v];
    let tree_editors =
      model.cells.trees
      |> List.concat_map(~f=tree =>
           tree
           |> postorder
           |> List.filter_map(~f=cell_opt =>
                Option.map(
                  ~f=(cell: CellEditor.Model.t) => cell.editor,
                  cell_opt,
                )
              )
         );
    (scratch_mode ? [] : [(Some("Prelude"), [model.cells.prelude.editor])])
    @ [(Some("Setup"), [model.cells.setup.editor])]
    @ [(Some("Derivation"), tree_editors)];
  };
};

module Update = {
  open Updated;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type instructor =
    | EditingTitle
    | EditingModuleName
    | EditingPrompt
    | UpdateTitle(string)
    | UpdateModuleName(string)
    | UpdatePrompt(string);

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | Editor(DerivationExercise.pos, CellEditor.Update.t)
    | MapEditor(DerivationExercise.eds => DerivationExercise.eds)
    | Instructor(instructor)
    | Refresh
    | RefreshStatics;

  let instructor_update =
      (action: instructor, model: Model.t): Updated.t(Model.t) => {
    switch (action) {
    | EditingTitle =>
      Updated.return_quiet({
        ...model,
        editing_flags: {
          ...model.editing_flags,
          editing_title: !model.editing_flags.editing_title,
        },
      })
    | EditingModuleName =>
      Updated.return_quiet({
        ...model,
        editing_flags: {
          ...model.editing_flags,
          editing_module_name: !model.editing_flags.editing_module_name,
        },
      })
    | EditingPrompt =>
      Updated.return_quiet({
        ...model,
        editing_flags: {
          ...model.editing_flags,
          editing_prompt: !model.editing_flags.editing_prompt,
        },
      })
    | UpdateTitle(title) =>
      Updated.return_quiet(
        {
          ...model,
          editors: DerivationExercise.update_title(model.editors, title),
        },
        ~is_edit=true,
      )
    | UpdateModuleName(module_name) =>
      Updated.return(
        {
          ...model,
          editors:
            DerivationExercise.update_module_name(model.editors, module_name),
        },
        ~is_edit=true,
      )
    | UpdatePrompt(prompt) =>
      Updated.return(
        {
          ...model,
          editors: DerivationExercise.update_prompt(model.editors, prompt),
        },
        ~is_edit=true,
      )
    };
  };

  let instructor_update =
      (~settings: Settings.t, action: instructor, model: Model.t)
      : Updated.t(Model.t) =>
    if (settings.instructor_mode) {
      instructor_update(action, model);
    } else {
      Updated.return_quiet(model);
    };

  let update =
      (
        ~settings: Settings.t,
        ~schedule_action as _,
        ~scratch_mode=false,
        action,
        model: Model.t,
      )
      : Updated.t(Model.t) => {
    let instructor_mode = settings.instructor_mode;
    switch (action) {
    | Editor(pos, cell_action) =>
      /* An edit or late worker result may name a cell that a tree-shape edit
         removed, or an abbreviation leaf (which has no cell); drop it. */
      switch (DerivationExercise.get_stitched_opt(pos, model.cells)) {
      | None => Updated.return_quiet(model)
      | Some(cell) =>
        let editable =
          Model.is_editable(
            pos,
            ~instructor_mode,
            ~scratch_mode,
            ~trees=model.editors.trees,
          );
        switch (cell_action) {
        | MainEditor(action) when editable =>
          let editor =
            DerivationExercise.main_editor_of_state(
              ~selection=pos,
              model.editors,
            );
          /* Update the cell's own model, not a fresh one: statics, dynamics
             and the context menu live there, and actions like completion,
             go-to-definition and the context menu read and write them. */
          let* new_code_editor =
            // Hack[Matt]: put Editor.t into a CodeEditor.t to use its update function
            {
              ...cell.editor,
              editor,
            }
            |> CodeEditable.Update.update(~settings, action);
          {
            ...model,
            pos,
            editors:
              DerivationExercise.put_main_editor(
                ~selection=pos,
                model.editors,
                new_code_editor.editor,
              ),
            cells:
              DerivationExercise.put_stitched(
                pos,
                model.cells,
                {
                  ...cell,
                  editor: new_code_editor,
                },
              ),
          };
        | MainEditor(action) =>
          switch (CodeSelectable.Update.convert_action(action)) {
          | Some(action) =>
            let editor =
              DerivationExercise.main_editor_of_state(
                ~selection=pos,
                model.editors,
              );
            let* new_editor =
              // Hack[Matt]: put Editor.t into a CodeSelectable.t to use its update function
              {
                ...cell.editor,
                editor,
              }
              |> CodeSelectable.Update.update(~settings, action);
            {
              ...model,
              pos,
              editors:
                DerivationExercise.put_main_editor(
                  ~selection=pos,
                  model.editors,
                  new_editor.editor,
                ),
            };
          | None => Updated.return_quiet(model)
          }
        | ResultAction(result_action) as action =>
          /* `EvalResult.Update.applies_to_read_only` classifies every
             constructor exhaustively, so any future result action must be
             decided there; everything it rejects is invalid on a read-only
             cell, matching CodeExerciseMode and TutorialMode. */
          if (editable
              || EvalResult.Update.applies_to_read_only(result_action)) {
            let* new_cell = CellEditor.Update.update(~settings, action, cell);
            {
              ...model,
              cells:
                DerivationExercise.put_stitched(pos, model.cells, new_cell),
            };
          } else {
            Updated.raise_invalid_action(model);
          }
        };
      }
    | RefreshStatics =>
      CodeWithStatics.StaticsDebounce.force_on_next := true;
      model |> Updated.return_quiet(~recalculate=true);
    | MapEditor(f) =>
      let editors = model.editors |> f;
      let pos = DerivationExercise.farthest_pos(model.pos, editors);
      {
        ...model,
        pos,
        editors,
        cells:
          DerivationExercise.stitch_term(editors)
          |> DerivationExercise.map_stitched(
               (_, item: DerivationExercise.TermItem.t) =>
               CellEditor.Model.mk(item.editor)
             ),
      }
      |> Updated.return;
    | Instructor(action) => instructor_update(~settings, action, model)
    | Refresh => Updated.return(~historic=false, model)
    };
  };

  let calculate =
      (
        ~settings,
        ~autoprobe_mode,
        ~is_edited,
        ~schedule_action,
        model: Model.t,
      )
      : Model.t => {
    let statics_mode =
      CodeWithStatics.StaticsDebounce.consume(~is_edited, ~schedule_refresh=() =>
        schedule_action(RefreshStatics)
      );
    let stitched_elabs = DerivationExercise.stitch_term(model.editors);
    let worker_request = ref([]);
    let queue_worker = (pos, expr) => {
      worker_request :=
        worker_request^ @ [(pos |> DerivationExercise.key_for_statics, expr)];
    };
    let cells: DerivationExercise.stitched(CellEditor.Model.t) =
      DerivationExercise.map_stitched(
        (pos, { term, editor }: DerivationExercise.TermItem.t) => {
          (
            switch (DerivationExercise.get_stitched_opt(pos, model.cells)) {
            | Some(cell) => {
                editor: {
                  editor,
                  statics: cell.editor.statics,
                  dynamics: cell.editor.dynamics,
                  context_menu: cell.editor.context_menu,
                },
                result: cell.result,
              }
            | None =>
              let root = DerivationExercise.root_of_pos(pos);
              ""
              |> DerivationExercise.zipper_of_code(~root)
              |> Editor.Model.mk(~root)
              |> CellEditor.Model.mk;
            }
          )
          |> CellEditor.Update.calculate(
               ~settings,
               ~autoprobe_mode,
               ~is_edited,
               ~statics_mode,
               ~queue_worker=Some(queue_worker(pos)),
               ~stitch=_ =>
               term
             )
        },
        stitched_elabs,
      );

    EvalRequest.request(
      worker_request^,
      ~pos_of_key=DerivationExercise.pos_of_key,
      ~dispatch=
        (pos, action) =>
          schedule_action(Editor(pos, ResultAction(action))),
      ~on_timeout=
        _ =>
          ignore(
            DerivationExercise.map_stitched(
              (pos, _) =>
                schedule_action(
                  Editor(
                    pos,
                    ResultAction(UpdateResult(ResultFail(Timeout))),
                  ),
                ),
              model.cells,
            ),
          ),
    );
    /* The following section pulls statics back from cells into the editors
       There are many ad-hoc things about this code, including the fact that
       one of the editors is shown in two cells, so we arbitrarily choose which
       statics to take */
    let editors: DerivationExercise.eds = {
      let calculate =
        Editor.Update.calculate(~settings, ~autoprobe_mode, ~is_edited);
      {
        ...model.editors,
        prelude:
          calculate(
            cells.prelude.editor.statics,
            cells.prelude.editor.dynamics,
            model.editors.prelude,
          ),
        setup:
          calculate(
            cells.setup.editor.statics,
            cells.setup.editor.dynamics,
            model.editors.setup,
          ),
        trees: {
          List.map2_exn(
            cells.trees,
            model.editors.trees,
            ~f=Util.Tree.combine,
          )
          |> List.map(
               ~f=
                 Util.Tree.map(
                   fun
                   | (
                       Some(di: CellEditor.Model.t),
                       DerivationExercise.Abbr.Just(
                         DerivationExercise.{ jdmt, rule },
                       ),
                     ) => {
                       DerivationExercise.Abbr.Just(
                         DerivationExercise.{
                           jdmt:
                             calculate(
                               di.editor.statics,
                               di.editor.dynamics,
                               jdmt,
                             ),
                           rule,
                         },
                       );
                     }
                   | (None, DerivationExercise.Abbr.Abbr(d)) =>
                     DerivationExercise.Abbr.Abbr(d)
                   /* The cells/editors trees are built in lockstep, so a cell
                      should be [Some(_)] iff the matching editor is [Just(_)]. */
                   | (None, _) =>
                     failwith(
                       "DerivationExerciseMode.calculate: editor present but no cell",
                     )
                   | (Some(_), _) =>
                     failwith(
                       "DerivationExerciseMode.calculate: cell present but no editor",
                     ),
                 ),
             );
        },
      };
    };
    let verified_tree = verified_tree(editors, cells);
    {
      ...model,
      editors,
      cells,
      verified_tree,
    };
  };
};

module Selection = {
  open Cursor;
  /* The `pos` in `InCell` identifies which cell the user is actually
     focused on. We cannot rely on `model.pos` here because that field is
     only updated on edit actions (not on click/focus), which causes
     cursor-info and derivation-info to reflect the previously edited cell
     rather than the currently focused one. */
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | TextBox
    | InCell(DerivationExercise.pos, CellEditor.Selection.t);

  let pos_of: t => option(DerivationExercise.pos) =
    fun
    | TextBox => None
    | InCell(pos, _) => Some(pos);

  /* A tree-shape edit, or a switch to another derivation, can leave a selection
     naming no cell. Move it to one that exists, as MapEditor does `model.pos`. */
  let clamp = (~selection: t, model: Model.t): t =>
    switch (selection) {
    | TextBox => TextBox
    | InCell(pos, s) =>
      InCell(DerivationExercise.farthest_pos(pos, model.editors), s)
    };

  let get_cursor_info =
      (~inject: Update.t => Ui_effect.t(unit), ~selection: t, model: Model.t)
      : cursor(Update.t) => {
    switch (selection) {
    | TextBox => empty
    | InCell(pos, s) =>
      switch (DerivationExercise.get_stitched_opt(pos, model.cells)) {
      | None => empty
      | Some(cell_editor) =>
        let+ a =
          CellEditor.Selection.get_cursor_info(
            ~inject=a => inject(Editor(pos, a)),
            ~selection=s,
            cell_editor,
          );
        Update.Editor(pos, a);
      }
    };
  };

  let jump_to_tile =
      (~settings as _: Settings.t, id: Id.t, model: Model.t)
      : option((Update.t, t)) => {
    DerivationExercise.positioned_editors(model.editors)
    |> List.find(~f=((_, e: Editor.t)) =>
         Option.is_some(TermData.root_piece(id, e.syntax.term_data))
       )
    |> Option.map(~f=((pos, _)) =>
         (
           Update.Editor(
             pos,
             MainEditor(Perform(Move(Goal(TileId(id))))),
           ),
           InCell(pos, CellEditor.Selection.MainEditor),
         )
       );
  };

  /* Use the selection's live pos to check whether the cursor is in a
     derivation tree cell. */
  let get_derivation_info = (~selection: t, model: Model.t) =>
    Option.bind(pos_of(selection), ~f=pos =>
      Model.get_derivation_info_at(pos, model)
    );
};

// ====== Exercise ======

module NinjaKeys = {
  open Language;
  open Js_of_ocaml;
  open Util;

  let current_hover_rule = ref(Rule.Assumption);

  let ( let* ) = Js.Opt.case(_, () => Js._false);

  // Wrap a function (to be called by Js setInterval) in a loop call.
  // Clear the interval if the function returns true, or after max_tries calls.
  let loop = (~max_tries=50, f: unit => bool, interval: float) => {
    let id_ref = ref(None: option(_));
    let tries = ref(0);
    id_ref :=
      Some(
        Dom_html.window##setInterval(
          Js.wrap_callback(_ => {
            incr(tries);
            if (tries^ > max_tries || f()) {
              switch (id_ref^) {
              | Some(id) => Dom_html.window##clearInterval(id)
              | None => ()
              };
            };
          }),
          Js.float(interval),
        ),
      );
  };

  let selector = "div.hover-rule-spec";
  let selector_origin = "#page > " ++ selector;
  let selector_copied = "body > " ++ selector;
  let opt_get_origin = () =>
    Dom_html.document##querySelector(Js.string(selector_origin));
  let opt_get_copied = () =>
    Dom_html.document##querySelector(Js.string(selector_copied));

  let try_remove_copied = _ev => {
    let* copied = opt_get_copied();
    let _ =
      Dom_html.document##.body##removeChild((copied :> Js.t(Dom.node)));
    Js._true;
  };

  /* Lazy: module init must not touch the DOM (the test binary links
     this module under node). */
  let elem = Lazy.from_fun(() => JsUtil.get_elem_by_id("ninja-keys-rules"));
  let shadow_root =
      (e: Js.t(Dom_html.element)): option(Js.t(Dom_html.element)) =>
    Js.Opt.to_option(Js.Unsafe.get(e, "shadowRoot"));

  module Open =
         (
           M: {
             let rule_set: RuleImage.rule_set;
             let pos: DerivationExercise.pos;
             let schedule_action: Update.t => Ui_effect.t(unit);
           },
         ) => {
    let copy_hover_rule_spec = (target_elem: Js.t(Dom_html.element), ev) => {
      let action = Js.Unsafe.get(target_elem, "action");
      let id = Js.to_string(action##.id);
      let rule_image = RuleImage.t_of_sexp(Sexplib.Sexp.of_string(id));
      let rule = Option.value_exn(RuleImage.to_rule(M.rule_set, rule_image));
      if (current_hover_rule^ != rule) {
        current_hover_rule := rule;
        Ui_effect.Expert.handle(~on_exn=raise, M.schedule_action(Refresh));
      };
      let* origin = opt_get_origin();
      let _ = try_remove_copied(ev);
      let _ =
        Dom_html.document##.body##appendChild(origin##cloneNode(Js._true));
      let* copied = opt_get_copied();
      let left = int_of_float(Js.to_float(ev##.clientX));
      let bottom =
        Dom_html.window##.innerHeight
        - int_of_float(Js.to_float(ev##.clientY));
      copied##.style##.left := Js.string(sprintf("%dpx", left));
      copied##.style##.bottom := Js.string(sprintf("%dpx", bottom));
      Js._true;
    };

    let bind_event_handler = (action: Js.t(Dom_html.element)) => {
      action##.onmousemove := Dom.handler(copy_hover_rule_spec(action));
      action##.onmouseout := Dom.handler(try_remove_copied);
      /* FIXME: removing this trailing unit breaks the JS interop — investigate
         why the function's return type drifts without it. */
      ();
    };

    /* Returns true once the actions are bound; false means retry. */
    let bind_event_handler_all = () =>
      switch (shadow_root(Lazy.force(elem))) {
      | Some(elem_root) =>
        let actions = elem_root##querySelectorAll(Js.string("ninja-action"));
        actions |> Dom.list_of_nodeList |> List.iter(~f=bind_event_handler);
        actions##.length != 0;
      | None => false
      };

    let bind_event_handler_search = () =>
      switch (shadow_root(Lazy.force(elem))) {
      | Some(elem_root) =>
        Js.Opt.iter(
          elem_root##querySelector(Js.string("ninja-header")), header =>
          switch (shadow_root(header)) {
          | Some(header_root) =>
            Js.Opt.iter(
              Js.Opt.bind(
                header_root##querySelector(Js.string("#search")),
                Dom_html.CoerceTo.input,
              ),
              search =>
              search##.oninput :=
                Dom.handler(_ev => Js.bool(bind_event_handler_all()))
            )
          | None => ()
          }
        )
      | None => ()
      };

    let from_rule =
        (rule: RuleImage.t)
        : {
            .
            "handler": Js.readonly_prop(unit => unit),
            "id": Js.readonly_prop(string),
            "title": Js.readonly_prop(string),
            "section": Js.readonly_prop(Js.optdef(string)),
            "keywords": Js.readonly_prop(string),
          } => {
      open RuleImage;
      [%js
       {
         val id = sexp_of_t(rule) |> Sexplib.Sexp.to_string;
         val title = show(rule);
         val section = Js.Optdef.option(Some(show_kind(of_kind(rule))));
         val handler =
           () =>
             Ui_effect.Expert.handle(
               ~on_exn=raise,
               M.schedule_action(
                 MapEditor(
                   DerivationExercise.switch_rule(
                     ~pos=M.pos,
                     ~rule=Some(rule),
                   ),
                 ),
               ),
             );
         val keywords = keywords(rule) |> String.concat(~sep=" ")
       }
      ];
    };

    let set_data = () => {
      Js.Unsafe.set(
        Lazy.force(elem),
        "data",
        M.rule_set
        |> RuleImage.all_rules_of_rule_set
        |> List.map(~f=from_rule)
        |> Array.of_list
        |> Js.array,
      );
    };
  };

  let open_command_palette = (~rule_set, ~pos, ~inject): unit => {
    module Open =
      Open({
        let rule_set = rule_set;
        let pos = pos;
        let schedule_action = (a: Update.t) => inject(a);
      });
    open Open;
    set_data();
    loop(bind_event_handler_all, 100.);
    bind_event_handler_search();
    Js.Unsafe.meth_call(Lazy.force(elem), "open", [||]);
  };
};

module FakeCode = {
  let token_wrapper = (cls, s) =>
    span(~attrs=[Attr.class_(cls)], [text(s)]);
  let span_exp = token_wrapper("token default Exp poly");
  let span_var = token_wrapper("token default Exp mono");
  let span_pat = token_wrapper("token default Pat mono");
  let span_secondary = token_wrapper("secondary");
  let span_explicit_hole = token_wrapper("token explicit-hole Exp mono");
  let code_wrapper = code =>
    div(
      ~attrs=[Attr.class_("code fakecode")],
      [span(~attrs=[Attr.class_("code-text")], code)],
    );
};

module View = {
  type view_info = (DerivationExercise.pos, DrvGrading.VerifiedTree.info, ed)
  and ed =
    | Just(option(RuleImage.t), CellEditor.Model.t)
    | Abbr(option(int));

  type event =
    | MakeActive(Selection.t);

  let view =
      (
        ~globals: Globals.t,
        ~signal: event => 'b,
        ~inject: Update.t => 'b,
        ~inject_explainthis: ExplainThisUpdate.update => 'b,
        ~selection: option(Selection.t),
        ~scratch_mode: bool=false,
        model: Model.t,
      ) => {
    let eds = model.editors;

    /* History snapshots focus at click time. Keep the old editor focused
       through mousedown so Undo can return the keyboard to it. */
    let keep_focus =
      Attr.on_mousedown_js_of_ocaml(evt => {
        Js_of_ocaml.Dom.preventDefault(evt);
        Effect.Ignore;
      });

    let edit_and_select = (~edit, ~select) =>
      Ui_effect.Many([
        inject(MapEditor(edit)),
        signal(MakeActive(InCell(select, MainEditor))),
        /* The selected editor may only exist after the edit renders. */
        Ui_effect.of_sync_fun(FocusEffect.schedule_cell, ()),
      ]);

    let add_premise_btn_view = (~pos: DerivationExercise.pos, ~index: int) =>
      div(
        ~attrs=[
          Attr.class_("add-premise-btn"),
          keep_focus,
          Attr.on_click_js_of_ocaml(_ =>
            edit_and_select(
              ~edit=DerivationExercise.add_premise(~pos, ~index),
              ~select=DerivationExercise.pos_after_add_premise(~pos, ~index),
            )
          ),
        ],
        [],
      );

    let del_premise_btn_view = (~pos: DerivationExercise.pos) =>
      Widgets.button_named(
        ~attrs=[keep_focus],
        Icons.trash,
        _ =>
          edit_and_select(
            ~edit=DerivationExercise.del_premise(~pos),
            ~select=DerivationExercise.pos_after_del_premise(eds, ~pos),
          ),
        ~tooltip=
          switch (pos) {
          | Trees(_, Value) => "Delete Abbr"
          | _ => "Delete Premise"
          },
      );

    let pop_premise_btn_view = (~pos: DerivationExercise.pos) =>
      Widgets.button_named(
        ~attrs=[keep_focus],
        Icons.export,
        _ =>
          edit_and_select(
            ~edit=DerivationExercise.pop_premise(~pos),
            ~select=DerivationExercise.pos_after_pop_premise(~pos),
          ),
        ~tooltip="Pop out to Abbr",
      );

    let push_premise_btn_view = (~pos: DerivationExercise.pos) =>
      Widgets.button_named(
        ~attrs=[keep_focus],
        Icons.import,
        _ =>
          edit_and_select(
            ~edit=DerivationExercise.push_premise(~pos),
            ~select=pos,
          ),
        ~tooltip="Push back Abbr",
      );

    let rule_to_label =
      fun
      | Some(rule) => RuleImage.repr(rule)
      | None => "?";

    let abbr_to_label = index =>
      FakeCode.code_wrapper([
        switch (index) {
        | Some(index) => FakeCode.span_var("d" ++ string_of_int(index))
        | None => FakeCode.span_explicit_hole("?")
        },
      ]);

    let dropdown_option_abbr_view =
        (~pos: DerivationExercise.pos, ~index: option(int)) =>
      switch (index) {
      | Some(index) =>
        Widgets.button_named(
          abbr_to_label(Some(index)),
          _ =>
            inject(
              MapEditor(
                DerivationExercise.switch_abbr(~pos, ~index=Some(index)),
              ),
            ),
          ~tooltip="Use Abbr d" ++ string_of_int(index),
        )
      | None => Node.none
      };

    let dropdown_switch_rule_view = (~pos: DerivationExercise.pos) =>
      Widgets.button_named(
        Icons.command_palette_sparkle,
        _ => {
          NinjaKeys.open_command_palette(
            ~rule_set=eds.rule_set,
            ~pos,
            ~inject,
          );
          Effect.Ignore;
        },
        ~tooltip="Switch Rule",
      );

    let dropdown_switch_just_view = (~pos: DerivationExercise.pos) =>
      Widgets.button_named(
        Icons.forward,
        _ =>
          inject(
            MapEditor(DerivationExercise.switch_rule(~pos, ~rule=None)),
          ),
        ~tooltip="Cancel Abbr",
      );

    let class_of_result = ({ res, _ }: DrvGrading.VerifiedTree.info) =>
      switch (res) {
      | Incorrect(_) => "incorrect"
      | Correct => "correct"
      | PartialCorrect(_) => "partial-correct"
      | Pending(_) => "pending"
      };

    let pos_is_value =
      fun
      | DerivationExercise.Trees(_, Value) => true
      | _ => false;

    let dropdown_view = (~pos, ~res, ~abbr): t => {
      let index = Option.join(abbr);
      div(
        ~attrs=[
          Attr.class_("dropdown"),
          Attr.class_(class_of_result(res)),
        ],
        (
          DerivationExercise.all_abbrs(pos)
          |> List.filter(~f=abbr => abbr != index)
          |> List.filter(~f=_ => !pos_is_value(pos))
          |> List.map(~f=dropdown_option_abbr_view(~pos, ~index=_))
        )
        @ (
          switch (index) {
          | Some(_) => [dropdown_switch_just_view(~pos)]
          | None => []
          }
        )
        @ (
          switch (abbr) {
          | Some(Some(_)) when !pos_is_value(pos) => [
              push_premise_btn_view(~pos),
            ]
          | Some(_) => []
          | None when !pos_is_value(pos) => [pop_premise_btn_view(~pos)]
          | None => []
          }
        )
        @ (
          !globals.settings.instructor_mode
          && pos == Trees(List.length(eds.trees) - 1, Value)
            ? [] : [del_premise_btn_view(~pos)]
        )
        @ [dropdown_switch_rule_view(~pos)],
      );
    };

    let label_view = (~res, ~label) =>
      div(
        ~attrs=[
          Attr.class_("deduction-label"),
          Attr.class_(class_of_result(res)),
        ],
        [text(label)],
      );

    let result_btn_view = (~res: DrvGrading.VerifiedTree.info) => {
      let status =
        switch (res.res) {
        | Correct => "Pass"
        | PartialCorrect(_) => "Partial"
        | Incorrect(_) => "Fail"
        | Pending(_) => "Indet"
        };
      div(~attrs=[Attr.classes(["test-result", status])], []);
    };

    let label_view = (~pos, ~res, ~label, ~abbr) =>
      div(
        ~attrs=[Attr.class_("deduction-label-wrapper")],
        [label_view(~res, ~label), dropdown_view(~pos, ~res, ~abbr)],
      );

    let premises_view = (~children_node, ~pos, ~res, ~rule) => {
      let label = rule_to_label(rule);
      div(
        ~attrs=[
          Attr.class_("deduction-prems-label"),
          Attr.class_(class_of_result(res)),
        ],
        [
          div(
            ~attrs=[Attr.class_("deduction-prems")],
            (
              children_node
              |> List.mapi(~f=(i, t) =>
                   div(
                     ~attrs=[Attr.class_("deduction-just-wrapper")],
                     [add_premise_btn_view(~pos, ~index=i), t],
                   )
                 )
            )
            @ [
              div(
                ~attrs=[Attr.class_("deduction-just-wrapper")],
                [
                  add_premise_btn_view(
                    ~pos,
                    ~index=List.length(children_node),
                  ),
                ],
              ),
            ],
          ),
        ]
        @ [
          label_view(~pos, ~res, ~label, ~abbr=None),
          if (globals.settings.core.dynamics) {
            result_btn_view(~res);
          } else {
            none;
          },
        ],
      );
    };

    let editor_view =
        (
          ~caption: option(string)=?,
          ~subcaption: option(string)=?,
          ~result_kind=`NoResults,
          ~lines,
          ~scroll_code=?,
          this_pos: DerivationExercise.pos,
          cell: CellEditor.Model.t,
        ) => {
      CellEditor.View.view(
        ~globals,
        ~signal=
          fun
          | MakeActive(a) => signal(MakeActive(InCell(this_pos, a))),
        ~selected=
          switch (selection) {
          | Some(InCell(pos, s)) when pos == this_pos => Some(s)
          | _ => None
          },
        ~inject=a => inject(Editor(this_pos, a)),
        ~result_kind,
        ~scroll_code?,
        ~caption=
          switch (caption) {
          | Some(c) => CellCommon.caption(c, ~rest=?subcaption)
          | None => None
          },
        ~lines,
        cell,
      );
    };

    let conclusion_view = (~pos, ~editor) =>
      div(
        ~attrs=[Attr.class_("deduction-concl")],
        /* a judgment in the tree, not a program: no line numbers */
        [editor_view(~lines=false, ~scroll_code=false, pos, editor)],
      );

    let deduction_view = (~children_node, ~pos, ~res, ~rule, ~editor) =>
      div(
        ~attrs=[Attr.class_("deduction-just")],
        [
          premises_view(~children_node, ~pos, ~res, ~rule),
          conclusion_view(~pos, ~editor),
        ],
      );

    // TODO: Refactor this
    let abbreviation_view = (~pos, ~res, ~index) =>
      div(
        ~attrs=[Attr.class_("deduction-abbr")],
        [
          div(
            ~attrs=[
              Attr.class_("deduction-prems"),
              Attr.class_(class_of_result(res)),
            ],
            [label_view(~pos, ~res, ~label="•", ~abbr=Some(index))],
          ),
          div(
            ~attrs=[Attr.class_("deduction-concl")],
            [abbr_to_label(index)],
          ),
        ],
      );

    let deduction_view = ((pos, res, ed): view_info, children_node: list(t)) =>
      switch (ed) {
      | Just(rule, editor) =>
        deduction_view(~children_node, ~pos, ~res, ~rule, ~editor)
      | Abbr(index) => abbreviation_view(~pos, ~res, ~index)
      };

    let abbr_wrapper = (i, t) => {
      open FakeCode;
      let upper_code =
        [
          span_exp("let"),
          span_secondary(" "),
          span_pat("d" ++ string_of_int(i)),
          span_secondary(" "),
          span_exp("="),
        ]
        |> code_wrapper;
      let lower_code = [span_exp("in")] |> code_wrapper;
      if (i == List.length(eds.trees) - 1) {
        t;
      } else {
        div(
          ~attrs=[Attr.class_("abbr-wrapper")],
          [upper_code, t, lower_code],
        );
      };
    };

    let add_abbr_btn_view = (~index) =>
      div(
        ~attrs=[
          Attr.class_("add-abbr-btn"),
          keep_focus,
          Attr.on_click_js_of_ocaml(_ =>
            edit_and_select(
              ~edit=DerivationExercise.add_abbr(~index),
              ~select=Trees(index, Value),
            )
          ),
        ],
        [
          (
            if (index == List.length(eds.trees)) {
              [];
            } else {
              [FakeCode.span_exp("let"), FakeCode.span_secondary(" ")];
            }
          )
          @ [FakeCode.span_pat("...")]
          |> FakeCode.code_wrapper,
        ],
      );

    // type view_info = (Exercise.pos, VerifiedTree.res, ed)
    // and ed =
    //   | Just(Derivation.Rule.t, Editor.t, Exercise.DynamicsItem.t)
    //   | Abbr(index);

    let info_tree =
      List.map2_exn(eds.trees, model.cells.trees, ~f=Tree.combine)
      |> List.map(
           ~f=
             Tree.map(
               fun
               | (
                   DerivationExercise.Abbr.Just(
                     DerivationExercise.{ rule, _ },
                   ),
                   Some(di),
                 ) => (
                   Just(rule, di): ed
                 )
               | (Abbr(i), _) => Abbr(i)
               | _ =>
                 raise(
                   Failure("DerivationExercise.mk: ed<>di inconsistent"),
                 ),
             ),
         )
      |> (l => List.map2_exn(model.verified_tree, l, ~f=Tree.combine))
      |> List.mapi(~f=i =>
           Tree.mapi((pos, (res, ed)) =>
             (DerivationExercise.Trees(i, pos), res, ed)
           )
         );

    let derivation_view = (i, info_single) =>
      div(
        ~attrs=[Attr.class_("cell-derivation")],
        [add_abbr_btn_view(~index=i)]
        @ [info_single |> Tree.fold_deep(deduction_view) |> abbr_wrapper(i)],
      );

    let derivations_view =
      div(
        ~attrs=[Attr.classes(["cell", "unlocked"])],
        [
          CellCommon.caption("Derivation"),
          div(
            ~attrs=[Attr.classes(["cell-item", "derivation-panel"])],
            (info_tree |> List.mapi(~f=derivation_view))
            @ (
              if (globals.settings.instructor_mode) {
                [
                  div(
                    ~attrs=[Attr.class_("cell-derivation")],
                    [add_abbr_btn_view(~index=List.length(eds.trees))],
                  ),
                ];
              } else {
                [];
              }
            ),
          ),
        ],
      );

    let editing_flags = model.editing_flags;
    let on_focus_textbox = _ => signal(MakeActive(TextBox));

    let title_view =
      InstructorEditViews.title_view(
        ~instructor_mode=globals.settings.instructor_mode,
        ~is_editing=editing_flags.editing_title,
        ~title=eds.title,
        ~on_focus_textbox,
        ~toggle_editing=_ => inject(Instructor(EditingTitle)),
        ~update_title=t => inject(Instructor(UpdateTitle(t))),
      );

    let module_name_view =
      InstructorEditViews.module_name_view(
        ~instructor_mode=globals.settings.instructor_mode,
        ~is_editing=editing_flags.editing_module_name,
        ~module_name=eds.module_name,
        ~on_focus_textbox,
        ~toggle_editing=_ => inject(Instructor(EditingModuleName)),
        ~update_module_name=m => inject(Instructor(UpdateModuleName(m))),
      );

    let prompt_view =
      InstructorEditViews.prompt_view(
        ~globals,
        ~inject_explainthis,
        ~instructor_mode=globals.settings.instructor_mode,
        ~is_editing=editing_flags.editing_prompt,
        ~prompt=eds.prompt,
        ~on_focus_textbox,
        ~toggle_editing=_ => inject(Instructor(EditingPrompt)),
        ~update_prompt=p => inject(Instructor(UpdatePrompt(p))),
      );

    let option_view = (name, n) =>
      option(
        ~attrs=
          String.equal(n, name)
            ? [Attr.create("selected", "selected")] : [],
        [text(n)],
      );

    let rule_set_view = {
      let can_edit = globals.settings.instructor_mode || scratch_mode;
      let control =
        if (can_edit) {
          select(
            ~attrs=[
              Attr.class_("rule-set-select"),
              Attr.title("Toggle Rule Set"),
              Attr.on_change_js_of_ocaml((_, name) => {
                let rule_set = RuleImage.rule_set_of_string(name);
                inject(
                  MapEditor(
                    m =>
                      {
                        ...m,
                        rule_set,
                      },
                  ),
                );
              }),
            ],
            List.map(
              ~f=option_view(RuleImage.show_rule_set(eds.rule_set)),
              RuleImage.all_of_rule_set
              |> List.map(~f=RuleImage.show_rule_set),
            ),
          );
        } else {
          text(RuleImage.show_rule_set(eds.rule_set));
        };
      /* Use .unlocked so the cell picks up the same left-border accent as
         the Setup/Derivation cells above/below it. */
      div(
        ~attrs=[Attr.classes(["cell", "unlocked"])],
        [
          CellCommon.caption("Rule Set"),
          CellCommon.simple_cell_item([control]),
        ],
      );
    };

    let prelude_view =
      editor_view(
        ~lines=true,
        Prelude,
        model.cells.prelude,
        ~subcaption=globals.settings.instructor_mode ? "" : " (Read-Only)",
        ~caption="Prelude",
      );

    let setup_view =
      editor_view(~lines=true, Setup, model.cells.setup, ~caption="Setup");

    if (scratch_mode) {
      [rule_set_view, setup_view, derivations_view];
    } else {
      let score_view =
        Grading.score_view(
          GradeExercise.score_of_verified_tree(
            model.spec,
            model.verified_tree,
          ),
        );
      [
        score_view,
        title_view,
        module_name_view,
        prompt_view,
        rule_set_view,
        prelude_view,
        setup_view,
        derivations_view,
      ];
    };
  };
};
