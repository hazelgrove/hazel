open Haz3lcore;
open Util;
open Poly;

/* One slide's program and what it shows: every program edit (cells,
   outline, agent) and every view change goes through here. */

module Scratchpad = ScratchModel.Scratchpad;
module Focus = ScratchFocus;
module Persist = ScratchPersist;

type code = Scratchpad.code;

/* whether [program]'s statics are its own: a hydrating slide's are a
   placeholder's, which know none of its named rows */
let statics_ready = (program: Program.t): bool => {
  let info_map = Program.statics(program).info_map;
  List.exists(
    ~f=
      (n: OutlineTree.node) =>
        !String.equal(n.o_label, "")
        && (
          switch (n.o_id) {
          | Some(id) => Id.Map.mem(id, info_map)
          | None => false
          }
        ),
    OutlineTree.flatten(OutlineTree.rows(Program.outline(program))),
  );
};

/* a loaded slide's saved view, once statics can resolve it: against the
   placeholder, resolving drops pins */
let saved_view = (~slide_key, code: code): option(Persist.side) =>
  switch (
    Stdlib.Hashtbl.find_opt(Persist.pending_pins, slide_key),
    code.program,
  ) {
  | (Some(saved), Whole(_)) when statics_ready(code.program) => Some(saved)
  | _ => None
  };

module Action = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t =
    /* the whole program's editor; while divided, its result */
    | CellAction(CellEditor.Update.t)
    /* an open cell's header or body */
    | Stack(Haz3lcore.Id.t, ScratchCell.side, CellEditor.Update.t)
    /* open or close an item's cell */
    | FocusToggle(Haz3lcore.Id.t)
    /* one cell for a whole test run */
    | FocusToggleRun(Haz3lcore.Id.t)
    /* open an item unless an open cell holds it (cross-cell jumps) */
    | FocusEnsure(Haz3lcore.Id.t)
    /* drop the pins shown at this level */
    | UnfocusDef
    | ZoomIn(Haz3lcore.Id.t)
    | ZoomOut
    /* a breadcrumb: None = the program */
    | ZoomTo(option(Haz3lcore.Id.t))
    /* the program level: the standard library shown in the slide's
       place (true), or the slide again */
    | ShowLibrary(bool)
    /* the library document's editor, while shown */
    | LibraryAction(CellEditor.Update.t)
    /* the shipped library again, here and in the worker */
    | ResetLibrary
    /* the library's pending edit, once typing pauses */
    | ApplyLibrary
    /* a world's library replaced by the one that runs (an edit applied
       elsewhere) */
    | JoinLibrary
    /* park (true) or unpark the pins at this level */
    | ShowWhole(bool)
    /* open and close cells to match the view (after undo) */
    | RealizeView
    /* a loaded slide's saved view and caret, restored once ready */
    | RestorePins
    | RestoreCaret(Point.t)
    | AgentAction(Agent.Update.Action.t)
    /* the run of the program View as agent shows */
    | LensResult(EvalResult.Update.t)
    | LensMode(AgentLens.mode)
    /* the lens's map: its caret; edits are dropped */
    | LensMap(CellEditor.Update.t)
    | LensMapShown(bool);
};

open Action;

/* whether [action] gives an item's cell the focus: an outline ensure
   while divided, or a toggle that opens one (it closes an item an open
   cell holds) */
let focuses_item = (action: Action.t, program: Program.t): bool =>
  switch (action, program) {
  | (FocusEnsure(_), Divided(_)) => true
  | (FocusToggle(fid), Divided(d)) => Option.is_none(Divided.owner(fid, d))
  | (FocusToggle(_), Whole(_)) => true
  | _ => false
  };

/* a cell's statics: its DefStatics item (analyzed in the program's
   context) scoped to the cell's ids, so id-keyed consumers never see
   foreign ones; unused-binder warnings come from across items */
let project_cell_statics =
    (
      ~settings: Language.CoreSettings.t,
      ~item: Haz3lcore.DefStatics.item,
      ~engine_warnings: list(Haz3lcore.Id.t),
      cell: CellEditor.Model.t,
    )
    : Haz3lcore.CachedStatics.t => {
  let term_data = cell.editor.editor.syntax.term_data;
  let in_cell = id => Haz3lcore.Id.Map.mem(id, term_data);
  let info_map =
    Haz3lcore.Id.Map.filter((id, _) => in_cell(id), item.d_map);
  Haz3lcore.CachedStatics.{
    term: item.d_node,
    elaborated: item.d_elab,
    info_map,
    error_ids: List.filter(~f=in_cell, item.d_error_ids),
    warning_ids:
      List.filter(~f=in_cell, item.d_warning_ids @ engine_warnings),
    /* the cell's own probes: empty targets read as a probe change and
       swapped in a private analysis */
    targets:
      Haz3lcore.CachedStatics.compute_targets(
        ~settings,
        ~info_map,
        ~probe_ids=
          Haz3lcore.CachedStatics.probe_ids_of_zipper(
            cell.editor.editor.state.zipper,
          ),
        (),
      ),
    completion: None,
    pins:
      Haz3lcore.CachedStatics.probe_ids_of_zipper(
        cell.editor.editor.state.zipper,
      ),
  };
};

/* a cell's item: the top-level one whose map knows its id (a module
   member's is its module's) */
let item_of =
    (ds: Haz3lcore.DefStatics.t, e: ScratchCell.t)
    : option(Haz3lcore.DefStatics.item) =>
  List.find(
    ~f=
      (it: Haz3lcore.DefStatics.item) =>
        Id.equal(it.d_id, e.e_id) || Haz3lcore.Id.Map.mem(e.e_id, it.d_map),
    ds.items,
  );

/* [code] showing [v]: its cells opened and closed to match */
let realize = (~info_map, v: SlideView.t, code: code): code => {
  let (view, program) =
    SlideView.realize(
      ~info_map,
      ~outline=Program.outline(code.program),
      v,
      code.program,
    );
  {
    ...code,
    program,
    view,
  };
};

/* change what the slide shows, then open and close cells to match;
   view changes are not undo steps */
let view =
    (f: (OutlineTree.t, Program.t, SlideView.t) => SlideView.t, code: code)
    : Updated.t(code) =>
  realize(
    ~info_map=Program.statics(code.program).info_map,
    f(Program.outline(code.program), code.program, code.view),
    code,
  )
  |> Updated.return(~historic=false);

/* a view change from the outline: the keys go to the cell the stack
   focuses, which a close can move. The vdom gives a closed cell's element
   to the next cell, so the DOM focus follows only through FocusEffect,
   unless the outline holds the keys */
let outline_view = (f, code: code): Updated.t(code) => {
  Haz3lcore.FocusEffect.schedule_cell();
  view(f, code);
};

/* after an edit to the whole program (agent, outline menu): the same
   view again, pins to vanished items dropped */
let resync = (code: Scratchpad.code, program: Program.t): Scratchpad.code => {
  realize(
    ~info_map=Program.statics(program).info_map,
    code.view,
    {
      ...code,
      program,
    },
  );
};

/* [program]'s term as its statics read it, now: they may lag it, or be
   compacted away by undo. A whole editor's without an unparsed buffer,
   from its syntax's pieces when they're current, with its parse cache:
   the statics path's own holds the last program any editor analyzed */
let fresh_term = (program: Program.t): Language.Exp.t => {
  let root = Program.root(program);
  switch (program) {
  | Whole(e) =>
    let z = e.editor.editor.state.zipper;
    let syntax = e.editor.editor.syntax;
    MakeTerm.semantic_term(
      ~root,
      ~shared=syntax.t_cache,
      switch (CachedSyntax.semantic_source(z, syntax)) {
      | Some(seg) => seg
      | None => MakeTerm.semantic_source(z)
      },
    );
  | Divided(d) => MakeTerm.semantic_term(~root, Divided.document(d))
  };
};
/* the context a slide's program is checked in: a world's sees the
   library as its own items (WorldSlide.ctx) */
let ctx_in = (code: code): option(Language.Ctx.t) =>
  Option.map(~f=_ => WorldSlide.ctx(), code.world);

/* top-level ids at which `$prim` is stripped from a world's context */
let hide_prim_at = (code: code): list(Id.t) =>
  Option.value_map(code.world, ~default=[], ~f=slide =>
    WorldSlide.boundary(~slide, Program.document(code.program))
  );

/* [term]'s statics; none with statics off */
let statics_of =
    (
      ~settings: Settings.t,
      ~ctx_in=?,
      ~hide_prim_at=[],
      ~probe_ids,
      term: Language.Exp.t,
    )
    : CachedStatics.t =>
  settings.core.statics
    ? CachedStatics.init_compositional_term(
        ~settings=settings.core,
        ~ctx_in?,
        ~hide_prim_at,
        ~probe_ids,
        term,
      )
    : CachedStatics.empty;
let fresh_info_map =
    (~settings: Settings.t, ~ctx_in=?, ~hide_prim_at=[], program: Program.t)
    : Language.Statics.Map.t =>
  statics_of(
    ~settings,
    ~ctx_in?,
    ~hide_prim_at,
    ~probe_ids=Program.probe_ids(program),
    fresh_term(program),
  ).
    info_map;

/* the program after an outline edit: statics seeded now (the outline
   reads them), manual probes and the caret kept, cells re-cut; or the
   caret beside [caret], in whichever editor holds it */
let with_segment =
    (
      ~settings: Settings.t,
      ~caret: option((Direction.t, Id.t))=?,
      /* probes on pieces [new_seg] adds */
      ~more_probes=[],
      code: Scratchpad.code,
      new_seg: Segment.t,
    )
    : Scratchpad.code => {
  let program = code.program;
  let root = Program.root(program);
  let probes = Program.probes(program) @ more_probes;
  /* the program's parse and measure caches: they hit for the items the
     edit didn't change */
  let fresh =
    switch (program) {
    | Whole(e) =>
      Divided.editor_of(
        ~prev=e,
        ~root,
        ~probes,
        ~anchor=
          switch (caret) {
          | Some(_) => caret
          | None => Divided.anchor_of(e.editor.editor.state.zipper)
          },
        new_seg,
      )
    | Divided(d) =>
      Divided.shell_editor_of(~probes, ~anchor=caret, new_seg, d)
    };
  let statics =
    statics_of(
      ~settings,
      ~ctx_in=?ctx_in(code),
      ~hide_prim_at=
        Option.value_map(code.world, ~default=[], ~f=slide =>
          WorldSlide.boundary(~slide, new_seg)
        ),
      ~probe_ids=
        CachedStatics.probe_ids_of_zipper(fresh.editor.editor.state.zipper),
      MakeTerm.semantic_term(
        ~root,
        ~shared=fresh.editor.editor.syntax.t_cache,
        new_seg,
      ),
    );
  let editor: CellEditor.Model.t = {
    editor: {
      ...fresh.editor,
      statics,
    },
    result: Program.result(program),
  };
  let program =
    switch (program) {
    | Whole(_) => Program.Whole(editor)
    | Divided(d) =>
      switch (
        Divided.resplit(
          ~info_map=statics.info_map,
          ~outline=Program.outline(Whole(editor)),
          editor,
          d,
        )
      ) {
      | Joined(e) => Program.Whole(e)
      | Still(d) => Program.Divided(Divided.with_statics(statics, d))
      }
    };
  let code =
    resync(
      {
        ...code,
        program,
      },
      program,
    );
  switch (caret, code.program) {
  | (Some(c), Divided(d)) => {
      ...code,
      program: Divided(Divided.place_caret(c, d)),
    }
  | _ => code
  };
};

/* the program as an item edit sees it: parsed from the current
   document, which the statics may lag */
let item_ctx =
    (
      ~settings: Settings.t,
      ~ctx_in=?,
      ~hide_prim_at=[],
      ~folds,
      program: Program.t,
    )
    : ItemEdit.ctx => {
  let outline = Program.outline(program);
  {
    mod_root: Program.root(program) == Haz3lcore.Sort.Mod,
    outline,
    info_map:
      lazy(fresh_info_map(~settings, ~ctx_in?, ~hide_prim_at, program)),
    is_open: id => OutlineTree.expanded(~folds, id, outline),
  };
};

/* out to the library: the code that runs becomes the editor's (its
   ids), so its probes see this slide's run. Back into the slide: the
   library as it stands (edits apply as they're made); one that can't be
   baked at all (its shape) keeps the program level */
let show_library = (shown: bool, code: code): Updated.t(code) =>
  switch (shown, code.lib) {
  | (true, _) =>
    let ed = Option.value(code.lib, ~default=LibraryDoc.editor());
    /* a no-op unless the code that runs isn't this editor's */
    ignore(LibraryDoc.apply_editor(ed));
    Updated.return(
      ~is_edit=false,
      {
        ...code,
        lib: Some(ed),
      },
    );
  | (false, None) => code |> Updated.return_quiet
  | (false, Some(ed)) =>
    LibraryDoc.cancel_apply();
    switch (LibraryDoc.apply_editor(ed)) {
    | Ok(_) =>
      Updated.return(
        ~is_edit=false,
        {
          ...code,
          lib: None,
        },
      )
    /* why shows at the program crumb (LibraryDoc.refused); a new record,
       so the view redraws with it */
    | Error(_) =>
      {
        ...code,
        lib: code.lib,
      }
      |> Updated.return_quiet
    };
  };

/* the slide's result, run again */
let rerun = (program: Program.t): Program.t =>
  switch (program) {
  | Whole(ed) =>
    Whole({
      ...ed,
      result: {
        ...ed.result,
        elab: Calc.Pending,
      },
    })
  | Divided(d) =>
    Divided(
      Divided.with_result(
        {
          ...Divided.result(d),
          elab: Calc.Pending,
        },
        d,
      ),
    )
  };

/* a cell action on a whole program; while divided only its
   whole-program result takes actions */
let program_action =
    (~settings: Settings.t, a: CellEditor.Update.t, program: Program.t)
    : Updated.t(Program.t) =>
  Updated.(
    switch (program, a) {
    | (Whole(editor), _) =>
      let* editor = CellEditor.Update.update(~settings, a, editor);
      Program.Whole(editor);
    | (Divided(d), ResultAction(ra)) =>
      let* result =
        EvalResult.Update.update(
          ~settings={
            ...settings,
            core: {
              ...settings.core,
              assist: false,
            },
          },
          ra,
          Divided.result(d),
        );
      Program.Divided(Divided.with_result(result, d));
    | (Divided(_), MainEditor(_)) => return_quiet(program)
    }
  );

let update_code =
    (
      ~settings: Settings.t,
      ~schedule_action: Action.t => unit,
      ~slide_key: string,
      action: Action.t,
      code: code,
    )
    : Updated.t(code) => {
  open Updated;
  /* a step into a function that isn't the slide's (the library's): out to
     the library, which steps in there, its samples the slide's run's */
  let to_library = (a: CellEditor.Update.t) =>
    switch (a) {
    | MainEditor(Perform(Probe(StepInto(_, {fn_def_id: Some(def), _})))) =>
      Haz3lcore.ProbePerform.fn_def_in(
        Program.statics(code.program).info_map,
        def,
      )
      == None
    | _ => false
    };
  let library_step = (a: CellEditor.Update.t) => {
    schedule_action(LibraryAction(a));
    show_library(true, code);
  };
  let cell_update = (id, side, a) =>
    switch (code.program) {
    | Divided(d) =>
      switch (Divided.cell(id, d)) {
      | None => code |> return_quiet
      | Some(e) =>
        let* ed =
          CellEditor.Update.update(~settings, a, ScratchCell.pane(side, e));
        /* the pane an action reaches takes the focus */
        let d =
          d
          |> Divided.update_cell(id, ScratchCell.with_pane(side, ed))
          |> Divided.set_active(id, side);
        let d =
          switch (ed.editor.editor.state.zipper.refractors.stepping) {
          | Some(st) => Divided.keep_stepping(st.span, d)
          | None => d
          };
        {
          ...code,
          program: Divided(d),
        };
      }
    | Whole(_) => code |> return_quiet
    };
  /* the cell now holding [fid] takes the focus, on its body */
  let focusing = (fid, updated: Updated.t(code)): Updated.t(code) =>
    if (focuses_item(action, code.program)) {
      let* after = updated;
      switch (after.program) {
      | Divided(d) =>
        switch (Divided.owner(fid, d)) {
        | Some(e) => {
            ...after,
            program: Divided(Divided.set_active(e.e_id, Body, d)),
          }
        | None => after
        }
      | Whole(_) => after
      };
    } else {
      updated;
    };
  switch (action) {
  | AgentAction(a) =>
    /* the agent reads and edits the whole program: a divided one is joined
       for it, then re-divided with the same cells if it changed anything */
    let editor = Program.whole_memo(code.program);
    let (agent, updated_editor) =
      Agent.Update.update(a, code.agent, editor, settings, a =>
        schedule_action(AgentAction(a))
      );
    let* new_ed = updated_editor;
    let code = {
      ...code,
      agent,
    };
    switch (code.program) {
    | Whole(_) => {
        ...code,
        program: Whole(new_ed),
      }
    | Divided(_) when phys_equal(new_ed, editor) => code
    | Divided(d) =>
      resync(
        code,
        Program.of_close(
          Divided.resplit(
            ~info_map=new_ed.editor.statics.info_map,
            ~outline=Program.outline(Whole(new_ed)),
            new_ed,
            d,
          ),
        ),
      )
    };
  | FocusToggle(fid) =>
    outline_view(
      (outline, program, v) =>
        if (List.mem(
              v.pins,
              SlideView.{
                p_id: fid,
                p_run: false,
              },
              ~equal=Poly.equal,
            )) {
          SlideView.unpin(fid, v);
        } else {
          /* inside an open run cell, the toggle closes the run */
          switch (
            switch (program) {
            | Divided(d) =>
              List.find(
                ~f=
                  (e: ScratchCell.t) =>
                    switch (e.e_kind) {
                    | Run(ids) => List.mem(ids, fid, ~equal=Poly.equal)
                    | Def(_)
                    | Members
                    | Headless(_) => false
                    },
                Divided.cells(d),
              )
            | Whole(_) => None
            }
          ) {
          | Some(run) => SlideView.unpin(run.e_id, v)
          | None => SlideView.pin(~outline, fid, v)
          };
        },
      code,
    )
    |> focusing(fid)
  | FocusToggleRun(fid) =>
    /* the tests container: one cell for the run, or close it (or its
       members open one by one) */
    outline_view(
      (outline, program, v) => {
        let (members, size) =
          switch (
            Focus.test_run_deep(
              ~root=Program.root(program),
              fid,
              Program.document(program),
            )
          ) {
          | Some((_, ms, n)) => (ms, Some(n))
          | None => ([fid], None)
          };
        switch (
          List.find(
            ~f=
              (p: SlideView.pin) =>
                p.p_run && List.mem(members, p.p_id, ~equal=Poly.equal),
            v.pins,
          )
        ) {
        | Some(run) => SlideView.unpin(run.p_id, v)
        | None =>
          let singles =
            List.filter(
              ~f=
                (p: SlideView.pin) =>
                  !p.p_run && List.mem(members, p.p_id, ~equal=Poly.equal),
              v.pins,
            );
          let v =
            List.fold(singles, ~init=v, ~f=(v, p: SlideView.pin) =>
              SlideView.unpin(p.p_id, v)
            );
          Some(List.length(singles)) == size
            ? v : SlideView.pin(~outline, ~run=true, fid, v);
        };
      },
      code,
    )
  | FocusEnsure(fid) =>
    outline_view(
      (outline, program, v) =>
        switch (program) {
        | Divided(d) when Option.is_none(Divided.owner(fid, d)) =>
          SlideView.pin(~outline, fid, v)
        | _ => v
        },
      code,
    )
    |> focusing(fid)
  | UnfocusDef =>
    outline_view((outline, _, v) => SlideView.discard(~outline, v), code)
  | ZoomIn(fid) =>
    outline_view(
      (outline, _, v) => SlideView.zoom_in(~outline, fid, v),
      code,
    )
  | ZoomOut => outline_view((_, _, v) => SlideView.zoom_out(v), code)
  /* a world's library is its own items: the program level */
  | ShowLibrary(shown) when Option.is_some(code.world) =>
    outline_view(
      (outline, _, v) =>
        shown
          ? SlideView.zoom_to(None, v)
          : SlideView.zoom_in(~outline, Option.value_exn(code.world), v),
      code,
    )
  | ShowLibrary(shown) => show_library(shown, code)
  | LibraryAction(a) =>
    switch (code.lib) {
    | Some(ed) =>
      let* ed = CellEditor.Update.update(~settings, a, ed);
      {
        ...code,
        lib: Some(ed),
      };
    | None => code |> return_quiet
    }
  | ApplyLibrary =>
    let applied =
      switch (code.world, code.lib) {
      | (Some(slide), _) =>
        Option.map(
          ~f=
            lib =>
              LibraryDoc.apply_segment(
                Printer.of_segment(~holes="?", lib),
                lib,
              ),
          WorldSlide.library_edit(~slide, Program.document(code.program)),
        )
      | (None, Some(ed)) => Some(LibraryDoc.apply_editor(ed))
      | (None, None) => None
      };
    /* its slide runs again: calculate sees the new generation. A refusal
       shows at the program crumb (LibraryDoc.refused) */
    switch (applied) {
    | Some(Error(_)) =>
      {
        ...code,
        lib: code.lib,
      }
      |> Updated.return_quiet
    | Some(Ok(_))
    | None => code |> Updated.return_quiet
    };
  | JoinLibrary =>
    switch (code.world) {
    | Some(slide) =>
      switch (
        WorldSlide.with_running_library(
          ~slide,
          Program.document(code.program),
        )
      ) {
      | Some(doc) =>
        with_segment(~settings, code, doc) |> return(~historic=false)
      | None => code |> return_quiet
      }
    | None => code |> return_quiet
    }
  | ResetLibrary =>
    LibraryDoc.cancel_apply();
    LibraryDoc.reset();
    Updated.return(
      ~is_edit=false,
      {
        ...code,
        lib: Option.map(~f=_ => LibraryDoc.editor(), code.lib),
      },
    );
  | ZoomTo(m) => outline_view((_, _, v) => SlideView.zoom_to(m, v), code)
  | ShowWhole(parked) =>
    outline_view((_, _, v) => SlideView.park(parked, v), code)
  | RealizeView =>
    /* after undo: against the statics the restored program shows (the
       live program's, Page.carry_over), as view changes read them while
       typing; a snapshot nothing was carried into has none */
    let statics = Program.statics(code.program);
    let info_map =
      Id.Map.is_empty(statics.info_map)
        ? fresh_info_map(
            ~settings,
            ~ctx_in=?ctx_in(code),
            ~hide_prim_at=hide_prim_at(code),
            code.program,
          )
        : statics.info_map;
    realize(~info_map, code.view, code) |> return(~historic=false);
  | RestorePins =>
    /* each slide's saved view waits under its own key, so another
       slide hydrating first can't drop it */
    switch (saved_view(~slide_key, code)) {
    | Some(saved) =>
      Stdlib.Hashtbl.remove(Persist.pending_pins, slide_key);
      view(
        (outline, _, _) =>
          Persist.resolve_view(
            switch (
              Option.bind(code.world, ~f=slide =>
                OutlineTree.label_path(slide, outline)
              )
            ) {
            | Some(root) => Persist.into_world(slide_key, root, saved)
            | None => saved
            },
            outline,
          ),
        code,
      );
    | None => code |> return_quiet /* statics not ready: retry */
    }
  | RestoreCaret(p) when Option.is_some(code.world) =>
    /* a world slide's caret is in its members' cell, once it opens */
    let slide = Option.value_exn(code.world);
    switch (code.program) {
    | Divided(d) when Option.is_some(Divided.cell(slide, d)) =>
      Stdlib.Hashtbl.remove(Persist.pending_caret, slide_key);
      cell_update(slide, Body, MainEditor(Perform(Move(Point(p, None)))));
    | Divided(_)
    | Whole(_) => code |> return_quiet
    };
  | RestoreCaret(p) =>
    /* cleared here, not when scheduled: boot's calculate has a no-op
       scheduler, so the entry must survive until a real loop runs it */
    Stdlib.Hashtbl.remove(Persist.pending_caret, slide_key);
    switch (code.program) {
    | Whole(editor) =>
      let* editor =
        CellEditor.Update.update(
          ~settings,
          MainEditor(Perform(Move(Point(p, None)))),
          editor,
        );
      {
        ...code,
        program: Whole(editor),
      };
    | Divided(_) => code |> return_quiet
    };
  | Stack(_, _, a)
  | CellAction(a) when to_library(a) => library_step(a)
  | Stack(id, side, a) => cell_update(id, side, a)
  | CellAction(a) =>
    let* program = program_action(~settings, a, code.program);
    phys_equal(program, code.program)
      ? code
      : {
        ...code,
        program,
      };
  | LensResult(ra) =>
    switch (code.lens) {
    | Some(l) =>
      let* program = program_action(~settings, ResultAction(ra), l.program);
      {
        ...code,
        lens:
          Some({
            ...l,
            program,
          }),
      };
    | None => code |> return_quiet
    }
  /* handled in [update] */
  | LensMode(_)
  | LensMap(_)
  | LensMapShown(_) => code |> return_quiet
  };
};

/* View as agent shows a request instead of the program: the program and
   its view are the user's, untouched, and the agent keeps working on
   them; what the user does to the shown request is dropped */
let update =
    (
      ~settings: Settings.t,
      ~schedule_action: Action.t => unit,
      ~slide_key: string,
      action: Action.t,
      code: code,
    )
    : Updated.t(code) => {
  let lens_of = (chat_id, seq) =>
    switch (Id.Map.find_opt(chat_id, code.agent.chat_system.chat_map)) {
    | Some(chat) =>
      AgentLens.build(
        ~settings=settings.core,
        ~view=AgentGlobals.view_settings(settings.agent_globals),
        ~live=Option.is_none(seq),
        chat,
        seq,
      )
    | None => None
    };
  let update_code =
    update_code(~settings, ~schedule_action, ~slide_key, action);
  switch (action, code.lens) {
  | (AgentAction(ViewAsAgent(chat_id, seq)), _) =>
    switch (lens_of(chat_id, seq)) {
    | Some(_) as lens =>
      Updated.return(
        ~is_edit=false,
        ~historic=false,
        {
          ...code,
          lens,
        },
      )
    | None => Updated.return_quiet(code)
    }
  | (LensMap(a), Some(l)) =>
    switch (AgentLensMap.update(~settings, a, l.map)) {
    | Some(u) => {
        ...u,
        is_edit: false,
        historic: false,
        model: {
          ...code,
          lens:
            Some({
              ...l,
              map: u.model,
            }),
        },
      }
    | None => Updated.return_quiet(code)
    }
  | (LensMapShown(shown), Some(l)) =>
    AgentLens.map_shown := shown;
    Updated.return(
      ~is_edit=false,
      ~historic=false,
      {
        ...code,
        lens:
          Some({
            ...l,
            map_shown: shown,
          }),
      },
    );
  | (LensMode(mode), Some(l)) =>
    AgentLens.last_mode := mode;
    switch (Id.Map.find_opt(l.chat, code.agent.chat_system.chat_map)) {
    | Some(chat) =>
      Updated.return(
        ~is_edit=false,
        ~historic=false,
        {
          ...code,
          lens: Some(AgentLens.with_mode(chat, mode, l)),
        },
      )
    | None => Updated.return_quiet(code)
    };
  | (AgentAction(LeaveAgentView), _) =>
    Updated.return(
      ~is_edit=false,
      ~historic=false,
      {
        ...code,
        lens: None,
      },
    )
  | (AgentAction(_), Some(l)) =>
    let updated = update_code(code);
    let after = updated.model;
    let followed =
      Option.bind(
        Id.Map.find_opt(l.chat, after.agent.chat_system.chat_map), ~f=chat =>
        AgentLens.follow(
          ~settings=settings.core,
          ~view=AgentGlobals.view_settings(settings.agent_globals),
          chat,
          l,
        )
      );
    switch (followed) {
    | Some(_) as lens => {
        ...updated,
        model: {
          ...after,
          lens,
        },
        recalculate: true,
      }
    | None => updated
    };
  /* the program's own run, and its restores, still land */
  | (
      CellAction(ResultAction(_)) | RestorePins | RestoreCaret(_) |
      LensResult(_),
      _,
    )
  | (_, None) => update_code(code)
  | (_, Some(_)) => Updated.return_quiet(code)
  };
};

/* per-cell calculate memo: a cell physically equal to the last output
   is already calculated (update replaces only edited cells), and reuse
   keeps the identity the view cache keys on */
let calc_entry_memo:
  Stdlib.Hashtbl.t(
    Haz3lcore.Id.t,
    (
      Language.CoreSettings.t,
      Language.Dynamics.Map.t,
      (bool, int),
      ScratchCell.t,
    ),
  ) =
  Stdlib.Hashtbl.create(8);

/* the assembled document's parse, its unchanged items reused (a world
   slide's library items across slides too) */
let spliced_parse = Haz3lcore.MakeTerm.Incr.mk_cache();

/* a program's statics and run; its results come back through
   [dispatch]. [world]: the slide's module when the program is the
   library's world, which runs what its view ([zoom]) needs */
let calculate_program =
    (
      ~settings,
      ~autoprobe_mode,
      /* the ⇓ toggle: the whole program's last expression, or the ⇒
         cell's, probed as an open drawer */
      ~tail_probe,
      ~is_edited,
      ~statics_mode,
      ~calc_entry_memo,
      ~dispatch: EvalResult.Update.t => unit,
      ~world: option(Id.t),
      ~zoom: list(Id.t),
      program: Program.t,
    )
    : Program.t => {
  let ctx = Option.map(~f=_ => WorldSlide.ctx(), world);
  let uses_library = ref(false);
  let worker_request = ref([]);
  let queue_worker =
    Some(
      (req_value: WorkerServer.Request.value) => {
        /* a world runs with `$prim` only when its cut retains library
           items; user-only cuts run against Edited */
        let req_value =
          Option.is_some(world)
            ? {
              ...req_value,
              library: uses_library^ ? Source : Edited,
            }
            : req_value;
        worker_request := worker_request^ @ [("", req_value)];
      },
    );
  let statics_off = (cs: Language.CoreSettings.t) =>
    Language.CoreSettings.{
      ...cs,
      statics: false,
      dynamics: false,
    };
  /* a world runs what its view shows and what that needs, the library
     from the bake; the library's probes are its own items' */
  let run =
    Option.map(
      ~f=
        (slide, s: CachedStatics.t) => {
          let (run_statics, run) = WorldSlide.run_statics(~zoom, s);
          uses_library :=
            (
              switch (run) {
              | Some({whole, cut}) =>
                WorldSlide.cut_uses_library(~slide, ~cut, whole)
              | None => true
              }
            );
          (run_statics, run);
        },
      world,
    );
  let library_targets =
    Option.is_none(world)
      ? LibraryDoc.targets(~settings) : Language.Sample.no_targets;
  let program =
    switch (program) {
    | Whole(editor) =>
      Stdlib.Hashtbl.reset(calc_entry_memo);
      let hide_prim_at =
        Option.value_map(world, ~default=[], ~f=slide =>
          WorldSlide.boundary(~slide, Program.document(program))
        );
      Program.Whole(
        CellEditor.Update.calculate(
          ~settings,
          ~autoprobe_mode,
          ~tail_probe,
          ~proofs=Theorems,
          ~is_edited,
          ~statics_mode,
          ~compositional=true,
          ~ctx?,
          ~hide_prim_at,
          ~run?,
          ~show_value=false,
          ~extra_targets=library_targets,
          ~queue_worker,
          ~stitch=x => x,
          editor,
        ),
      );
    | Divided(d) =>
      /* on statics frames, compositional statics of the assembled
         document, re-analyzing only dirty items: a rename in one cell
         errors its users in others; changed items' cells recapture ctx */
      /* the ⇒ cell's tail probe anchors its expression's current root
         (its key, e_id, follows only on view changes): counted before
         the cell calculates, so this frame's run samples it */
      /* a world slide's members cell is its program's tail */
      let is_world_cell = (e: ScratchCell.t) =>
        e.e_kind == Members && world == Some(e.e_id);
      let is_tail_cell = (e: ScratchCell.t) =>
        tail_probe && (e.e_kind == Headless({js|⇒|js}) || is_world_cell(e));
      let tail_root = (e: ScratchCell.t) =>
        switch (Focus.zip_of_cell(e.e_body)) {
        | [] => None
        /* its last expression, as the cell last read it */
        | _ when is_world_cell(e) =>
          Haz3lcore.AutoProbePerform.tail_id(e.e_body.editor.editor.syntax)
        | seg =>
          try(Some(Segment.root_id(Segment.skel(seg), seg))) {
          | _ => None
          }
        };
      let probe_ids =
        List.fold(
          Divided.cells(d),
          ~init=Program.probe_ids(Divided(d)),
          ~f=(acc, e: ScratchCell.t) =>
          switch (is_tail_cell(e) ? tail_root(e) : None) {
          | Some(id) => Id.Map.add(id, (), acc)
          | None => acc
          }
        );
      let (d, ds, hide_prim_at) =
        if (statics_mode == StaticsMode.Force
            || !Divided.has_fresh_statics(d)
            || !Id.Map.equal((==), probe_ids, Divided.statics(d).pins)) {
          let spliced = Divided.document(d);
          let hide_prim_at =
            Option.value_map(world, ~default=[], ~f=slide =>
              WorldSlide.boundary(~slide, spliced)
            );
          /* read as a whole editor's statics read it: an open form in a
             cell takes none of the items after it */
          let term =
            Haz3lcore.MakeTerm.semantic_term(
              ~root=Divided.root(d),
              /* a world's pieces are its editor's: one parse */
              ~shared=world == None ? spliced_parse : WorldSlide.parse_cache,
              spliced,
            );
          let prev_items =
            switch (
              Haz3lcore.DefStatics.cached(~ctx_in=?ctx, ~hide_prim_at, term)
            ) {
            | Some(p) => p.items
            | None => []
            };
          let ds =
            Haz3lcore.DefStatics.calc_auto(
              ~settings,
              ~ctx_in=?ctx,
              ~hide_prim_at,
              ~probe_ids,
              term,
            );
          let statics = {
            ...
              Haz3lcore.CachedStatics.of_def_statics(
                ~settings,
                ~probe_ids,
                term,
                ds,
              ),
            /* the cells' own pins (probe_ids adds the projectors') */
            pins: probe_ids,
          };
          let fresh = it =>
            !List.exists(~f=p => phys_equal(p, it), prev_items);
          (
            d
            |> Divided.with_statics(statics)
            |> Divided.map_cells((e: ScratchCell.t) =>
                 switch (item_of(ds, e)) {
                 | Some(it) when fresh(it) =>
                   switch (
                     Focus.cell_content(~root=Divided.root(d), e, spliced)
                   ) {
                   | Some(def_seg) =>
                     switch (
                       Focus.captured_ctx(~info_map=it.d_map, e.e_id, def_seg)
                     ) {
                     | Some(ctx) => {
                         ...e,
                         e_ctx: ctx,
                       }
                     | None => e
                     }
                   | None => e
                   }
                 | _ => e
                 }
               ),
            Some(ds),
            Lazy.from_val(hide_prim_at),
          );
        } else {
          (
            d,
            None,
            lazy(
              Option.value_map(world, ~default=[], ~f=slide =>
                WorldSlide.boundary(~slide, Divided.document(d))
              )
            ),
          );
        };
      /* a stepping drawer's probe keeps its function values, in the
         program's run as in a whole editor's */
      let stepping = Divided.stepping(d);
      let d = {
        let st = Divided.statics(d);
        let full = id =>
          switch (stepping) {
          | Some(s) => Id.equal(s.span.probe_id, id)
          | None => false
          };
        Id.Map.exists(
          (id, spec: Language.Sample.capture_spec) => spec.full != full(id),
          st.targets,
        )
          ? Divided.with_statics(
              {
                ...st,
                targets:
                  Id.Map.mapi(
                    (id, spec: Language.Sample.capture_spec) =>
                      {
                        ...spec,
                        full: full(id),
                      },
                    st.targets,
                  ),
              },
              d,
            )
          : d;
      };
      /* the whole program's result keeps evaluating the assembled
         document; requests fire only when its elaboration changed */
      let (run_statics, run) =
        switch (run) {
        | Some(f) => f(Divided.statics(d))
        | None => (Divided.statics(d), None)
        };
      let d =
        Divided.with_result(
          EvalResult.Update.calculate(
            ~settings={
              ...settings,
              assist: false,
            },
            ~queue_worker,
            ~compute_pending=false,
            ~show_value=false,
            ~is_edited,
            ~stepping=
              Option.map(
                ~f=(st: Haz3lcore.ProjectorBase.stepping) => st.span,
                stepping,
              ),
            ~extra_targets=library_targets,
            ~run?,
            run_statics,
            Divided.result(d),
          ),
          d,
        );
      /* the proofs' drawers take the rows their steppers need; a change
         re-lays out the cells (the memo keys on the layout) */
      let _: bool =
        Theorems.fit(
          ~settings,
          (Divided.result(d): EvalResult.Model.t).theorems,
        );
      /* whole-program samples flow into every cell (probes with
         out-of-cell call sites); the memo gates on the dynamics
         map's identity so cells re-render when new samples land */
      let extra_dyn = EvalResult.Model.dynamics(Divided.result(d));
      /* unused-binder warnings span items: once per frame, not per cell */
      let frame_warns =
        lazy(
          Option.map(~f=Haz3lcore.DefStatics.all_warning_ids, ds)
          |> Option.value(~default=[])
        );
      /* a theorem's cell holds its statement: its proof goes under it */
      let program_theorems =
        lazy(
          Haz3lcore.AutoProbePerform.theorems_of_exp(Divided.statics(d).term)
        );
      let calc_entry = (e: ScratchCell.t): ScratchCell.t => {
        /* the stepping drawer's rows follow the program's stepper */
        let fit = c =>
          fst(CellEditor.Update.fit_steps(~settings, Divided.result(d), c));
        let (h, b) = (fit(e.e_header), fit(e.e_body));
        /* identity kept when nothing moved: the memo below keys on it */
        let e =
          phys_equal(h, e.e_header) && phys_equal(b, e.e_body)
            ? e
            : {
              ...e,
              e_header: h,
              e_body: b,
            };
        let reuse =
          statics_mode != StaticsMode.Force
            ? switch (Stdlib.Hashtbl.find_opt(calc_entry_memo, e.e_id)) {
              | Some((s', d', t', prev))
                  when
                    phys_equal(prev, e)
                    && phys_equal(s', settings)
                    && phys_equal(d', extra_dyn)
                    && t' == (is_tail_cell(e), DrawerFit.layout^) =>
                Some(prev)
              | _ => None
              }
            : None;
        switch (reuse) {
        | Some(prev) => prev
        | None =>
          /* a zoomed module's members are a Mod-rooted body */
          let body_is_exp =
            e.e_body.editor.editor.root == Haz3lcore.Sort.Exp
            || e.e_body.editor.editor.root == Haz3lcore.Sort.Mod;
          let body_is_typ = e.e_body.editor.editor.root == Haz3lcore.Sort.Typ;
          /* on statics frames (which always analyze, so [ds] is there)
             cells read their item's analysis instead of re-running a
             private one */
          let item =
            switch (statics_mode, ds) {
            | (Force, Some(ds)) => item_of(ds, e)
            /* a world slide's members read the world's analysis, the
               last one if this frame has none: a private analysis of
               the whole slide is the slide's own cost again */
            | (_, Some(ds)) when is_world_cell(e) => item_of(ds, e)
            | (_, None) when is_world_cell(e) =>
              Option.bind(
                Haz3lcore.DefStatics.cached(
                  ~ctx_in=?ctx,
                  ~hide_prim_at=Lazy.force(hide_prim_at),
                  Divided.statics(d).term,
                ),
                ~f=ds =>
                item_of(ds, e)
              )
            | (Normal | Defer | Force, Some(_) | None) => None
            };
          let project = (c: CellEditor.Model.t) =>
            Option.map(
              ~f=
                item =>
                  project_cell_statics(
                    ~settings,
                    ~item,
                    ~engine_warnings=Lazy.force(frame_warns),
                    c,
                  ),
              item,
            );
          let (proj_header, proj_body) = (
            project(e.e_header),
            project(e.e_body),
          );
          /* dynamics off: a cell shows the whole program's samples, and
             its own run would be on the main thread with no step limit */
          let body_settings =
            body_is_exp || body_is_typ || Option.is_some(proj_body)
              ? Language.CoreSettings.{
                  ...settings,
                  dynamics: false,
                }
              : statics_off(settings);
          /* a module binder: its header's private pat statics would misread
             it as a constructor, so it takes only its item's projected ones */
          let binds_module =
            switch (e.e_kind) {
            | Def({binds_module}) => binds_module
            | Members => true
            | Headless(_)
            | Run(_) => false
            };
          let e' =
            ScratchCell.{
              ...e,
              e_header:
                CellEditor.Update.calculate(
                  ~settings=
                    binds_module && Option.is_none(proj_header)
                      ? statics_off(settings)
                      : Language.CoreSettings.{
                          ...settings,
                          dynamics: false,
                        },
                  ~is_edited,
                  ~statics_mode,
                  ~ctx=e.e_ctx,
                  ~projected=?proj_header,
                  ~queue_worker=None,
                  ~stitch=x => x,
                  e.e_header,
                ),
              e_body:
                CellEditor.Update.calculate(
                  ~settings=body_settings,
                  ~tail_probe=is_tail_cell(e),
                  ~proofs=
                    List.mem(
                      Lazy.force(program_theorems),
                      e.e_id,
                      ~equal=Poly.equal,
                    )
                      ? ProofOf(e.e_id) : Theorems,
                  ~is_edited,
                  ~statics_mode,
                  ~ctx=e.e_ctx,
                  ~projected=?proj_body,
                  ~extra_dynamics=extra_dyn,
                  ~queue_worker=None,
                  ~stitch=x => x,
                  e.e_body,
                ),
            };
          Stdlib.Hashtbl.replace(
            calc_entry_memo,
            e.e_id,
            (settings, extra_dyn, (is_tail_cell(e), DrawerFit.layout^), e'),
          );
          e';
        };
      };
      let d = Divided.map_cells(calc_entry, d);
      /* entries only for the cells still open */
      let open_ids =
        List.map(~f=(e: ScratchCell.t) => e.e_id, Divided.cells(d));
      Stdlib.Hashtbl.filter_map_inplace(
        (id, entry) =>
          List.mem(open_ids, id, ~equal=Poly.equal) ? Some(entry) : None,
        calc_entry_memo,
      );
      Program.Divided(d);
    };
  let dispatch = (_key, action) => dispatch(action);
  EvalRequest.request(
    worker_request^,
    ~pos_of_key=key => key,
    ~dispatch,
    ~on_timeout=
      List.iter(~f=((key, _)) =>
        dispatch(key, UpdateResult(ResultFail(Timeout)))
      ),
  );
  program;
};

/* the lens's cells, memoized apart from the program's */
let lens_entry_memo = Stdlib.Hashtbl.create(8);

let calculate_slide =
    (
      ~settings,
      ~autoprobe_mode,
      ~tail_probe,
      ~schedule_action: Action.t => unit,
      ~is_edited,
      ~statics_mode,
      ~slide_key: string,
      code: code,
    )
    : code => {
  /* restore a loaded slide's saved caret: the Move runs as its own
     follow-up action, after this calculate builds measured */
  switch (
    Stdlib.Hashtbl.find_opt(Persist.pending_caret, slide_key),
    code.world,
  ) {
  /* a world slide's, once its members' cell is open */
  | (Some(p), Some(slide)) =>
    switch (code.program) {
    | Divided(d) when Option.is_some(Divided.cell(slide, d)) =>
      schedule_action(RestoreCaret(p))
    | Divided(_)
    | Whole(_) => ()
    }
  | (Some(p), None) => schedule_action(RestoreCaret(p))
  | (None, _) => ()
  };
  if (Option.is_some(saved_view(~slide_key, code))) {
    schedule_action(RestorePins);
  };
  let calc =
    calculate_program(
      ~settings,
      ~autoprobe_mode,
      ~tail_probe,
      ~world=code.world,
      ~zoom=code.view.zoom,
    );
  {
    ...code,
    program:
      calc(
        ~is_edited,
        ~statics_mode,
        ~calc_entry_memo,
        ~dispatch=a => schedule_action(CellAction(ResultAction(a))),
        code.program,
      ),
    lens:
      Option.map(
        ~f=
          (l: AgentLens.t) => {
            let program =
              calc(
                ~is_edited=false,
                ~statics_mode,
                ~calc_entry_memo=lens_entry_memo,
                ~dispatch=a => schedule_action(LensResult(a)),
                l.program,
              );
            {
              ...l,
              program,
              map: AgentLensMap.calculate(~settings, program, l.map),
            };
          },
        code.lens,
      ),
  };
};

let calculate =
    (
      ~settings,
      ~autoprobe_mode,
      ~tail_probe,
      ~schedule_action: Action.t => unit,
      ~is_edited,
      ~statics_mode,
      ~slide_key: string,
      code: code,
    )
    : code => {
  /* the library, checked, with the slide's samples (its probes are in
     the slide's run); edited, it applies once typing pauses */
  let lib =
    Option.map(
      ~f=
        LibraryDoc.calculate(
          ~settings,
          ~is_edited,
          ~statics_mode,
          ~dynamics=EvalResult.Model.dynamics(Program.result(code.program)),
        ),
      code.lib,
    );
  Option.iter(~f=ed => LibraryDoc.kept := Some(ed), lib);
  if (is_edited && Option.is_some(lib)) {
    LibraryDoc.apply_when_idle(~fire=() => schedule_action(ApplyLibrary));
  };
  /* the library changed since this slide last ran: check and run it
     again, shown or not (its run feeds the library's probes) */
  let stale = code.lib_gen != LibraryDoc.generation^;
  /* a world holding a library that isn't the one that runs: edited here
     (it applies once typing pauses), or applied elsewhere since (this
     world takes it) */
  switch (code.world) {
  | Some(slide) when is_edited || stale =>
    switch (WorldSlide.library_edit(~slide, Program.document(code.program))) {
    | Some(_) when stale => schedule_action(JoinLibrary)
    | Some(_) =>
      LibraryDoc.apply_when_idle(~fire=() => schedule_action(ApplyLibrary))
    | None => ()
    }
  | Some(_)
  | None => ()
  };
  let code =
    calculate_slide(
      ~settings,
      ~autoprobe_mode,
      ~tail_probe,
      ~schedule_action,
      ~is_edited,
      ~statics_mode=stale ? StaticsMode.Force : statics_mode,
      ~slide_key,
      stale
        ? {
          ...code,
          program: rerun(code.program),
          lib_gen: LibraryDoc.generation^,
        }
        : code,
    );
  {
    ...code,
    lib,
  };
};
