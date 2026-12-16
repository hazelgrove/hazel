open Haz3lcore;
open Util;
open Virtual_dom.Vdom;
open Poly;

/* The outline sidebar. Its transient UI state lives in the refs below,
   which the view's handlers write at the event (keys can outrun renders);
   its folds are saved with the slide. */

module Scratchpad = ScratchModel.Scratchpad;
module Persist = ScratchPersist;
module E = OutlineEdit;

/* the context menu: its row, and where (screen x, y) */
let menu: ref(option((E.menu_at, float, float))) = ref(None);
/* its row the keys have selected */
let menu_sel: ref(int) = ref(0);

/* the keyboard cursor: a row path, None for the header row */
let cursor: ref(option(OutlineTree.path)) = ref(None);

/* text mode: the caret and what's typed on its line (OutlineEdit), the
   line it was last drawn on, and how many refusals its line has flashed */
let text: ref(option(E.t)) = ref(None);
let drawn: ref(option(int)) = ref(None);
let flash: ref(int) = ref(0);
/* row mode: the row op last refused, the row and why, shown till the
   cursor moves or the outline acts again */
let refused: ref(option((Id.t, string))) = ref(None);
/* the caret's placements, so a field still shown moves its own caret */
let seq: ref(int) = ref(0);
let next_seq = () => {
  incr(seq);
  seq^;
};

/* the row just created from a `type ` or `module ` name (its keyword
   animates away) */
let created: ref(option((Id.t, string))) = ref(None);

/* the slide the state above belongs to */
let owner: ref(option(string)) = ref(None);

/* the folds of the level above the slide: its own, for the session */
let above_folds: ref(OutlineTree.folds) = ref([]);
/* row [path] of the level above's [outline]: its fold as shown, flipped */
let fold_above = (outline: OutlineTree.t, path: OutlineTree.path): unit =>
  Option.iter(
    ~f=f => above_folds := OutlineTree.choose(path, f, above_folds^),
    OutlineTree.flipped(~folds=above_folds^, path, outline),
  );

module Action = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t =
    /* flip a branch's fold */
    | Collapse(OutlineTree.path)
    | DefOp(E.def_op, Id.t)
    | Save(E.save, E.after)
    /* a New line's definition, its keyword given and a hole for its
       name, the editor's caret in that */
    | Create(E.line, string)
    /* a key on a new definition's line, as the editor takes it there */
    | Type(E.line, E.edit)
    /* a new definition's line left: a blank name takes its definition
       with it, a name that isn't one is refused */
    | Settle(E.line, E.fresh, E.after)
    /* a new definition remade as a keyword's kind (none: a value) */
    | Rekind(E.line, string)
    /* a new definition's line moved a level in or out, from a line to
       another, the caret there already: its definition remade there, its
       name kept */
    | Shift(E.line, E.line)
    /* a new definition dropped with its line */
    | Discard(E.line, Id.t)
    /* the refs above moved: draw them */
    | Redraw
    /* give the outline keyboard focus */
    | Focus;
};

open Action;

/* the scratch or documentation slides, with the prefix their saved
   state is keyed by */
type deck = (string, ScratchModel.Model.t);

let current = ((_, m): deck): option(Scratchpad.t) =>
  List.nth(m.scratchpads, m.current);

let slide_name = (deck: deck): string =>
  switch (current(deck)) {
  | Some(sp) => sp.name
  | None => ""
  };

/* the slide's module, if its program is the library's world */
let world_of = (deck: option(deck)): option(Id.t) =>
  switch (Option.bind(deck, ~f=current)) {
  | Some({kind: Code({world, _}), _}) => world
  | Some({kind: Drv(_), _})
  | None => None
  };

/* a world's rows folded by default: the slides other than the one open
   and the library's modules, so the tree reads as its folders and slides
   (the slide open stays open) */
let world_defaults = (deck: option(deck)) => {
  let slides =
    lazy(
      switch (deck) {
      | Some((_, m)) =>
        List.map(
          ~f=(sp: Scratchpad.t) => WorldDeck.slide_id(sp.name),
          m.scratchpads,
        )
      | None => []
      }
    );
  (current: option(Id.t), path: OutlineTree.path, n: OutlineTree.node) =>
    switch (current, n.o_id) {
    | (None, _)
    | (_, None) => None
    | (Some(open_), Some(id)) when id == open_ => Some(false)
    | (Some(_), Some(id))
        when List.mem(Lazy.force(slides), id, ~equal=Poly.equal) =>
      Some(true)
    | (Some(_), Some(id)) =>
      List.length(path) == 1
      && n.o_kind == KModule
      && !List.mem(WorldSlide.tree_heads, id, ~equal=Poly.equal)
        ? Some(true) : None
    };
};

/* the program the slide shows: View as agent's request, else its own */
let program_of = (deck: option(deck)): option(Program.t) =>
  switch (Option.bind(deck, ~f=current)) {
  | Some({kind: Code({lens: Some(l), _}), _}) => Some(l.program)
  | Some({kind: Code({program, _}), _}) => Some(program)
  | _ => None
  };

let folds = (deck: option(deck)): OutlineTree.folds =>
  switch (deck, Option.bind(deck, ~f=current)) {
  | (_, Some({kind: Code({lens: Some(l), _}), _})) => l.folds
  | (Some((prefix, _) as d), _) => Persist.folds(prefix, slide_name(d))
  | (None, _) => []
  };

/* an item whose definition holds only holes (or an empty module): its
   name erased, Backspace removes it */
let blank_body = (program: Program.t, id: Id.t): bool =>
  switch (
    ScratchFocus.find_def(
      ~root=Program.root(program),
      id,
      Program.document(program),
    )
  ) {
  | Some(def) => EntryLayout.blank_def(def)
  | None => false
  };

/* where the editor shows item [id]: lines of the editor holding it, or
   its open cell */
let spot = (program: Program.t, id: Id.t): option(OutlineFollow.spot) => {
  let lines = (cell: CellEditor.Model.t) => {
    let m = cell.editor.editor.syntax.measured;
    Option.is_none(Measured.chunk_for_id(id, m))
      ? None
      : Measured.find_by_id(id, m)
        |> Option.map(~f=(m: Measured.measurement) =>
             (m.origin.row, m.last.row)
           );
  };
  switch (program) {
  | Whole(e) =>
    Option.map(~f=rows => OutlineFollow.Lines(None, rows), lines(e))
  | Divided(d) =>
    switch (Divided.owner(id, d)) {
    | None => None
    | Some(c) =>
      let i =
        Option.value(
          List.findi(Divided.cells(d), ~f=(_, e: ScratchCell.t) =>
            Id.equal(e.e_id, c.e_id)
          )
          |> Option.map(~f=fst),
          ~default=0,
        );
      switch (Id.equal(c.e_id, id) ? None : lines(c.e_body)) {
      | Some(rows) => Some(Lines(Some(i), rows))
      | None => Some(Cell(i))
      };
    }
  };
};

/* what the editor shows for row [id] in [outline] */
let shown = (id: Id.t, outline: OutlineTree.t): option(Id.t) =>
  Option.bind(OutlineTree.node_of(id, outline), ~f=E.shown_of_node);

/* the editor whose caret is in new definition [d]'s name: how its actions
   go, its zipper, and [d] (none: the zipper is the name, a cell's header) */
let live_pane =
    (program: Program.t, d: Id.t)
    : option(
        (CellEditor.Update.t => Workspace.Action.t, Zipper.t, option(Id.t)),
      ) =>
  switch (program) {
  | Whole(e) =>
    Some((
      (a => Workspace.Action.CellAction(a)),
      e.editor.editor.state.zipper,
      Some(d),
    ))
  | Divided(dv) =>
    Option.map(
      ~f=
        ((cell: ScratchCell.t, side: ScratchCell.side)) =>
          (
            a => Workspace.Action.Stack(cell.e_id, side, a),
            ScratchCell.pane(side, cell).editor.editor.state.zipper,
            Id.equal(cell.e_id, d) && Poly.equal(side, Header)
              ? None : Some(d),
          ),
      Divided.focused(dv),
    )
  };

/* new definition [d]'s name, the caret's place in it and the selection's,
   from the editor */
let live_name = (program: Program.t, d: Id.t): option(E.live) =>
  Option.bind(live_pane(program, d), ~f=((_, z, def)) =>
    ItemEdit.name_at(~def, z)
    |> Option.map(~f=((l_name, l_at, l_anchor)) =>
         E.{
           l_name,
           l_at,
           l_anchor,
         }
       )
  );

/* why new definition [f]'s name, [name], won't do: a blank one will (it
   goes) */
let name_refusal = (f: E.fresh, name: string): option(string) => {
  let name = String.strip(name);
  String.equal(name, "")
    ? None
    : OutlineRename.check_name(
        ItemEdit.rename_kind(fst(E.new_kind(f.f_kw))),
        name,
      );
};

/* why the caret's line [t] can't be saved as it stands: what's typed on a
   row's line, or a new definition's name ([live]) */
let refusal =
    (
      ~statics_on: bool,
      ~mod_root: bool,
      ~info_map: Lazy.t(Language.Statics.Map.t),
      ~outline: OutlineTree.t,
      ~seg: Lazy.t(Segment.t),
      ~live: option(E.live),
      t: E.t,
    )
    : option(string) =>
  switch (t.line, t.fresh, t.pending) {
  | (New(_), Some(f), _) =>
    Option.bind(live, ~f=(l: E.live) => name_refusal(f, l.l_name))
  | (Row(_, Some(Item(row))), _, Some(typed))
      when Option.is_some(OutlineTree.node_of(row, outline)) =>
    switch (
      ItemEdit.plan_rename(~mod_root, ~info_map, ~outline, ~seg, row, typed)
    ) {
    | Error(why) => Some(why)
    | Ok(Some(_)) when !statics_on => Some("renaming needs statics on")
    | Ok(_) => None
    }
  | _ => None
  };

/* one action by the editor whose caret is in new definition [d]'s name,
   the caret kept there: None when it would leave */
let live_step =
    (
      ~settings: Settings.t,
      ~schedule_workspace,
      ~slide_key: string,
      d: Id.t,
      code: Scratchpad.code,
      a: Haz3lcore.Action.t,
    )
    : option(Updated.t(Scratchpad.code)) =>
  switch (live_pane(code.program, d)) {
  | None => None
  | Some((route, _, _)) =>
    switch (
      Workspace.update(
        ~settings,
        ~schedule_action=schedule_workspace,
        ~slide_key,
        route(MainEditor(Perform(a))),
        code,
      )
    ) {
    | u when Option.is_some(live_name(u.model.program, d)) => Some(u)
    | _ => None
    | exception (Haz3lcore.Action.Failure.Exception(_)) => None
    }
  };

/* [a] by that editor until the caret is at [target] in [d]'s name,
   toward [side] (a character can span units): as far as it gets */
let live_until =
    (
      ~settings: Settings.t,
      ~schedule_workspace,
      ~slide_key: string,
      d: Id.t,
      a: Haz3lcore.Action.t,
      side: Direction.t,
      target: int,
      u: Updated.t(Scratchpad.code),
    )
    : Updated.t(Scratchpad.code) => {
  let name = (code: Scratchpad.code) => live_name(code.program, d);
  let rec go = (u: Updated.t(Scratchpad.code), n) =>
    switch (name(u.model)) {
    | Some({l_at, _})
        when n > 0 && (Poly.equal(side, Left) ? l_at > target : l_at < target) =>
      switch (
        live_step(~settings, ~schedule_workspace, ~slide_key, d, u.model, a)
      ) {
      | Some(u) => go(u, n - 1)
      | None => u
      }
    | _ => u
    };
  go(
    u,
    Option.value_map(name(u.model), ~default=0, ~f=(l: E.live) =>
      E.units(l.l_name)
    ),
  );
};

let live_move = (side: Direction.t) =>
  Haz3lcore.Action.Move(Local(side, ByChar));

/* [edit] on new definition [d]'s name, applied as the editor applies
   typing: None when no editor has its caret in the name, or the edit
   would take the caret (or the selection) out of it, or a paste isn't a
   name's text. Words and the name's ends are reached a character at a
   time: the editor's word keys go by whole tokens */
let live_edit =
    (
      ~settings: Settings.t,
      ~schedule_workspace,
      ~slide_key: string,
      d: Id.t,
      edit: E.edit,
      code: Scratchpad.code,
    )
    : option(Updated.t(Scratchpad.code)) => {
  let name = (code: Scratchpad.code) => live_name(code.program, d);
  let step = live_step(~settings, ~schedule_workspace, ~slide_key, d);
  let until = live_until(~settings, ~schedule_workspace, ~slide_key, d);
  let move = live_move;
  let select = side => Haz3lcore.Action.Select(Resize(Local(side, ByChar)));
  let erase = side => Haz3lcore.Action.Destruct(Local(side, ByChar));
  switch (name(code)) {
  | None => None
  | Some({l_name, l_at, l_anchor}) =>
    let len = E.units(l_name);
    let sel = l_anchor != l_at;
    let inside = side =>
      Direction.equal(side, Direction.Left) ? l_at > 0 : l_at < len;
    let quiet = code |> Updated.return_quiet;
    let target = (side, r) => E.reach_to(l_name, l_at, side, r);
    switch (edit) {
    | Insert(s) => step(code, Insert(s))
    /* the paste's text in the name, at the selection, and nothing more */
    | Paste(s) =>
      let (lo, hi) = (min(l_at, l_anchor), max(l_at, l_anchor));
      Option.bind(E.fragment(s), ~f=s =>
        switch (step(code, Paste(s))) {
        | Some(u) as pasted
            when
              name(u.model)
              == Some({
                   l_name:
                     E.slice(l_name, 0, lo) ++ s ++ E.slice(l_name, hi, len),
                   l_at: lo + E.units(s),
                   l_anchor: lo + E.units(s),
                 }) => pasted
        | _ => None
        }
      );
    | Erase(side, _) when sel => step(code, erase(side))
    /* nothing there: refused */
    | Erase(side, _) when !inside(side) => None
    | Erase(side, Char) => step(code, erase(side))
    | Erase(side, r) =>
      step(
        until(select(side), side, target(side, r), quiet).model,
        erase(side),
      )
    | Step(side, Char) =>
      sel || inside(side) ? step(code, move(side)) : None
    /* a selection collapses toward [side] first, as a character step's
       does, and the reach is from there */
    | Step(side, r) =>
      Option.map(
        ~f=
          (u: Updated.t(Scratchpad.code)) =>
            switch (name(u.model)) {
            | Some(l) =>
              until(
                move(side),
                side,
                E.reach_to(l.l_name, l.l_at, side, r),
                u,
              )
            | None => u
            },
        sel ? step(code, move(side)) : Some(quiet),
      )
    /* at the name's end: no further */
    | Select(side, r) =>
      Some(until(select(side), side, target(side, r), quiet))
    | Cut => sel ? step(code, erase(Left)) : Some(quiet)
    /* from the name's start: a selection collapses there first */
    | SelectAll =>
      Option.map(
        ~f=
          u =>
            until(
              select(Right),
              Right,
              len,
              until(move(Left), Left, 0, u),
            ),
        sel ? step(code, move(Left)) : Some(quiet),
      )
    };
  };
};

/* the program as [seg], new definition [d] in it with the editor's caret
   in its name. A stack whose cells hold none of it gives it a cell of its
   own, pinned once it's named (Settle): it has no row to pin till then */
let with_fresh =
    (~settings: Settings.t, d: Id.t, seg: Segment.t, code: Scratchpad.code)
    : Scratchpad.code => {
  let caret =
    Option.map(
      ~f=id => (Direction.Left, id),
      ItemEdit.name_slot(
        ~mod_root=Sort.equal(Program.root(code.program), Sort.Mod),
        d,
        seg,
      ),
    );
  let code = Workspace.with_segment(~settings, ~caret?, code, seg);
  switch (code.program) {
  | Divided(dv) when Option.is_none(Divided.owner(d, dv)) =>
    let st = Program.statics(code.program);
    switch (
      Divided.open_(
        ~info_map=st.info_map,
        ~outline=Program.outline(code.program),
        d,
        dv,
      )
    ) {
    | Some(dv) => {
        ...code,
        program:
          Divided(
            Option.value_map(caret, ~default=dv, ~f=c =>
              Divided.place_caret(c, dv)
            ),
          ),
      }
    | None => code
    };
  | _ => code
  };
};

/* new line [line]'s definition, a hole for its name, the editor's caret
   in it: unless the caret has moved on from the line meanwhile. One undo
   step, with the name typed after it; a tentative one, taken back if the
   name is left blank */
/* the new definition the outline made last, and the program before it */
let blank_from: ref(option((Id.t, Segment.t))) = ref(None);

let create =
    (~settings: Settings.t, line: E.line, kw: string, code: Scratchpad.code)
    : Updated.t(Scratchpad.code) =>
  switch (line, text^) {
  | (New(anchor, place), Some(t))
      when E.same_line(t.line, line) && Option.is_none(t.fresh) =>
    let program = code.program;
    let ctx =
      Workspace.item_ctx(
        ~settings,
        ~ctx_in=?Workspace.ctx_in(code),
        ~hide_prim_at=Workspace.hide_prim_at(code),
        ~folds=[],
        program,
      );
    switch (
      ItemEdit.edit(
        ctx,
        Blank(place, anchor, fst(E.new_kind(kw))),
        Program.document(program),
      )
    ) {
    | Ok((seg, Some(d))) =>
      blank_from := Some((d, Program.document(program)));
      let code = with_fresh(~settings, d, seg, code);
      text :=
        Some({
          ...t,
          fresh:
            Some({
              f_id: d,
              f_kw: kw,
            }),
          seq: next_seq(),
        });
      code |> Updated.return(~tentative=true);
    | Ok((_, None))
    | Error(_) =>
      /* refused: the caret back on its row */
      incr(flash);
      text :=
        Option.map(
          ~f=
            path =>
              E.at(
                Row(path, Some(Item(anchor))),
                ~col=
                  Option.value_map(
                    OutlineTree.node_of(anchor, ctx.outline),
                    ~default=0,
                    ~f=(n: OutlineTree.node) =>
                    E.units(n.o_label)
                  ),
                ~seq=next_seq(),
              ),
          OutlineTree.label_path(anchor, ctx.outline),
        );
      code |> Updated.return_quiet;
    };
  | _ => code |> Updated.return_quiet
  };

/* new definition [f] remade as [kw]'s kind on line [to_]: its own line,
   or one a level in or out, where its definition then goes. A keyword
   typed before the name (or erased) remakes it blank; a moved line
   [keep_name]s, the editor's caret where it was in it. Still the step
   that made it. None: refused */
let remake =
    (
      ~settings: Settings.t,
      ~schedule_workspace,
      ~slide_key: string,
      ~keep_name: bool,
      to_: E.line,
      f: E.fresh,
      kw: string,
      code: Scratchpad.code,
    )
    : option(Updated.t(Scratchpad.code)) =>
  switch (to_) {
  | New(anchor, place) =>
    let program = code.program;
    let col =
      switch (keep_name, live_name(program, f.f_id)) {
      | (true, Some({l_name, l_at, _}))
          when !String.equal(String.strip(l_name), "") => l_at
      | _ => 0
      };
    let made =
      ItemEdit.remake(
        ~mod_root=Sort.equal(Program.root(program), Sort.Mod),
        ~keep=keep_name,
        place,
        anchor,
        ItemEdit.rename_kind(fst(E.new_kind(kw))),
        f.f_id,
        Program.document(program),
      );
    switch (made, text^) {
    | (Ok((seg, Some(d))), Some(t)) =>
      let code =
        live_until(
          ~settings,
          ~schedule_workspace,
          ~slide_key,
          d,
          live_move(Right),
          Right,
          col,
          with_fresh(~settings, d, seg, code) |> Updated.return_quiet,
        ).
          model;
      let f: E.fresh = {
        f_id: d,
        f_kw: kw,
      };
      /* a refusal shown follows the name: blank, or kept, as remade */
      text :=
        Some({
          ...t,
          line: to_,
          fresh: Some(f),
          error:
            Option.bind(t.error, ~f=_ =>
              Option.bind(live_name(code.program, d), ~f=l =>
                name_refusal(f, l.l_name)
              )
            ),
          seq: next_seq(),
        });
      Some(code |> Updated.return(~historic=false));
    | _ => None
    };
  | Row(_) => None
  };

/* row [path] folded, or not, by hand, as the slide keeps it */
let set_folded =
    (~prefix: string, ~name: string, path: OutlineTree.path, folded: bool) => {
  let cur = Persist.folds(prefix, name);
  if (!
        Poly.equal(
          List.Assoc.find(cur, path, ~equal=Poly.equal),
          Some(folded),
        )) {
    Stdlib.Hashtbl.replace(
      Persist.slide_folds,
      Persist.content_key(prefix, name),
      OutlineTree.choose(path, folded, cur),
    );
    Persist.write_folds(prefix, name);
  };
};

/* row [id] unfolded where [outline] has it: an item went into it */
let unfold = (~prefix, ~name, id: Id.t, outline: OutlineTree.t) =>
  Option.iter(
    ~f=path => set_folded(~prefix, ~name, path, false),
    OutlineTree.label_path(id, outline),
  );

/* the run of tests row [id] is in, unfolded: it went into it */
let unfold_run = (~prefix, ~name, id: Id.t, outline: OutlineTree.t) =>
  Option.iter(
    ~f=path => set_folded(~prefix, ~name, path, false),
    OutlineTree.run_of(id, outline),
  );

/* new definition [d] gone with its line [line], its insertion's step
   taken back from the history: as if it had never been made. The
   editor's caret goes beside the line's anchor */
let drop =
    (~settings: Settings.t, line: E.line, d: Id.t, code: Scratchpad.code)
    : Updated.t(Scratchpad.code) => {
  let program = code.program;
  let ctx =
    Workspace.item_ctx(
      ~settings,
      ~ctx_in=?Workspace.ctx_in(code),
      ~hide_prim_at=Workspace.hide_prim_at(code),
      ~folds=[],
      program,
    );
  switch (ItemEdit.edit(ctx, Op(Delete, d), Program.document(program))) {
  | Ok((seg, _)) =>
    /* as if it had never been made: the program from before it, when
       only it changed since (its gaps were laid out for it) */
    let solid = seg =>
      Printer.of_segment(~holes="?", seg)
      |> Stdlib.String.to_seq
      |> Seq.filter(c => !Char.equal(c, ' ') && !Char.equal(c, '\n'))
      |> Stdlib.String.of_seq;
    let seg =
      switch (blank_from^) {
      | Some((id, before))
          when Id.equal(id, d) && solid(before) == solid(seg) => before
      | _ => seg
      };
    blank_from := None;
    let caret =
      switch (line) {
      | New(anchor, _) => Some((Direction.Right, anchor))
      | Row(_) => None
      };
    Workspace.with_segment(~settings, ~caret?, code, seg)
    |> Updated.return(~historic=false, ~retract=true);
  | Error(_) => code |> Updated.return_quiet
  };
};

let update =
    (
      ~settings: Settings.t,
      ~schedule_workspace: Workspace.Action.t => unit,
      ~prefix: string,
      ~name: string,
      action: Action.t,
      code: Scratchpad.code,
    )
    : Updated.t(Scratchpad.code) => {
  switch (action) {
  | Redraw => ()
  | _ => refused := None
  };
  switch (action) {
  | Redraw => code |> Updated.return_quiet
  /* View as agent is read-only, and leaves the user's folds alone */
  | _ when Option.is_some(code.lens) => code |> Updated.return_quiet
  /* the row's fold as shown, flipped: by hand, else its kind's default */
  | Collapse(path) =>
    Option.iter(
      ~f=set_folded(~prefix, ~name, path),
      OutlineTree.flipped(
        ~folds=Persist.folds(prefix, name),
        path,
        Program.outline(code.program),
      ),
    );
    code |> Updated.return_quiet;
  | DefOp(op, fid) =>
    let from_menu = menu^;
    menu := None;
    let program = code.program;
    /* text mode's caret on the op's row */
    let on_row =
      switch (text^) {
      | Some({line: Row(_, Some(Item(id))), _}) => Id.equal(id, fid)
      | _ => false
      };
    let typing = Option.is_some(text^);
    let ctx =
      Workspace.item_ctx(
        ~settings,
        ~ctx_in=?Workspace.ctx_in(code),
        ~hide_prim_at=Workspace.hide_prim_at(code),
        ~folds=Persist.folds(prefix, name),
        program,
      );
    /* the op came from the row of [fid]'s run, a run of one, by its keys
       or its menu: that row keeps the cursor and its fold. Its fold as
       shown, if so */
    let from_run = {
      let run = OutlineTree.run_of(fid, ctx.outline);
      let lone =
        Option.bind(run, ~f=OutlineTree.node_at(_, ctx.outline))
        |> Option.map(~f=OutlineTree.item_of)
        |> Poly.equal(Some(Some(fid)));
      let at_row =
        switch (from_menu, text^) {
        | (Some((On_run(a, b, _), _, _)), _) => a == fid && b == fid
        | (Some(_), _) => false
        | (None, Some({line: Row(_, Some(Run(a))), _})) => a == fid
        | (None, Some(_)) => false
        | (None, None) => cursor^ == run
        };
      lone && at_row
        ? Option.map(
            ~f=
              path =>
                OutlineTree.folded(
                  ~folds=Persist.folds(prefix, name),
                  path,
                  KTests,
                ),
            run,
          )
        : None;
    };
    /* a delete leaves the cursor where the row was: its old path names
       another row when names repeat */
    let successor =
      Poly.equal(op, Delete)
        ? OutlineTree.successor(fid, ctx.outline) : None;
    switch (ItemEdit.edit(ctx, Op(op, fid), Program.document(program))) {
    | Error(why) =>
      incr(flash);
      if (!typing) {
        refused := Some((fid, why));
      };
      code |> Updated.return_quiet;
    | Ok((new_seg, target)) =>
      let code = Workspace.with_segment(~settings, code, new_seg);
      let new_outline = Program.outline(code.program);
      let col = Option.value_map(text^, ~default=0, ~f=(t: E.t) => t.col);
      /* the caret, or the cursor, onto row [id]: what's typed moves with
         it, or ([fresh]) a column on a line of its own */
      let put = (~fresh=?, id: option(Id.t)) => {
        let path =
          Option.bind(id, ~f=id => OutlineTree.label_path(id, new_outline));
        switch (text^, path, id) {
        | (Some(t), Some(path), Some(id)) =>
          let line = E.Row(path, Some(Item(id)));
          text :=
            Some(
              switch (fresh) {
              | Some(col) => E.at(line, ~col, ~seq=next_seq())
              | None => {
                  ...t,
                  line,
                  seq: next_seq(),
                }
              },
            );
          OutlineFollow.wanted := shown(id, new_outline);
        /* the last row gone */
        | (Some(_), None, _) when Poly.equal(op, Delete) => text := None
        | (Some(_), _, _) => ()
        | (None, _, _) => cursor := path
        };
      };
      /* the caret, or the cursor, onto the run at [path], folded as
         [was] */
      let put_run = (path, was) => {
        if (OutlineTree.folded(
              ~folds=Persist.folds(prefix, name),
              path,
              KTests,
            )
            != was) {
          set_folded(~prefix, ~name, path, was);
        };
        let run = OutlineTree.node_at(path, new_outline);
        switch (text^) {
        | Some(t) =>
          text :=
            Some({
              ...t,
              line: Row(path, Option.bind(run, ~f=E.key_of_node)),
              seq: next_seq(),
            });
          OutlineFollow.wanted := Option.bind(run, ~f=E.shown_of_node);
        | None => cursor := Some(path)
        };
      };
      let run_after =
        Option.bind(target, ~f=t => OutlineTree.run_of(t, new_outline));
      switch (op, target, from_run, run_after) {
      | (Delete, _, _, _) when !typing || on_row || Option.is_some(from_run) =>
        put(~fresh=col, successor)
      | (MoveUp | MoveDown | Duplicate, _, Some(was), Some(path)) =>
        put_run(path, was)
      | (MoveUp | MoveDown | Indent | Outdent, Some(_), _, _)
          when !typing || on_row =>
        put(target)
      | (NewTestBelow | NewTestAbove, Some(_), _, _) => put(~fresh=0, target)
      | (Duplicate, Some(_), _, _) when on_row => put(~fresh=col, target)
      | _ => ()
      };
      /* an item landing in a folded row unfolds it, so its row shows:
         Tab's, in a module or value; any op's, in a run of tests (a new
         run starts folded) */
      switch (op, Option.bind(target, ~f=ItemEdit.parent_row(new_outline))) {
      | (Indent, Some((parent, _))) =>
        unfold(~prefix, ~name, parent, new_outline)
      | _ => ()
      };
      if (Option.is_none(from_run)) {
        Option.iter(
          ~f=id => unfold_run(~prefix, ~name, id, new_outline),
          target,
        );
      };
      /* a new item opens as a cell, as new definitions do */
      switch (op, target, code.program) {
      | (MoveUp | MoveDown | Indent | Outdent, _, _) => ()
      | (_, Some(id), Whole(_)) => schedule_workspace(FocusToggle(id))
      | (_, Some(id), Divided(d)) when Option.is_none(Divided.owner(id, d)) =>
        schedule_workspace(FocusEnsure(id))
      | _ => ()
      };
      code |> Updated.return;
    };
  | Save(sv, after) =>
    /* nothing reaches the program until here: a rename is one
       refactoring, a kind change with it. Refused, the caret comes back
       with what was typed and why; or, leaving anyway ([Done]), the name
       stays as it was and its row flashes */
    let refuse = why => {
      if (Poly.equal(after, Done)) {
        incr(flash);
      } else {
        text :=
          Some({
            ...E.at(sv.sv_line, ~col=sv.sv_col, ~pending=sv.sv_text),
            error: Some(why),
            seq: next_seq(),
          });
      };
      code |> Updated.return_quiet;
    };
    let program = code.program;
    let ctx =
      Workspace.item_ctx(
        ~settings,
        ~ctx_in=?Workspace.ctx_in(code),
        ~hide_prim_at=Workspace.hide_prim_at(code),
        ~folds=[],
        program,
      );
    /* the save landed: row mode's cursor on the row, if it was left */
    let landed = (code: Scratchpad.code, id: Id.t) =>
      if (E.exits(after)) {
        cursor := OutlineTree.label_path(id, Program.outline(code.program));
      };
    switch (sv.sv_line) {
    | Row(_, Some(Item(row)))
        when Option.is_some(OutlineTree.node_of(row, ctx.outline)) =>
      let seg = Program.document(program);
      switch (
        ItemEdit.plan_rename(
          ~mod_root=ctx.mod_root,
          ~info_map=ctx.info_map,
          ~outline=ctx.outline,
          ~seg=Lazy.from_val(seg),
          row,
          sv.sv_text,
        )
      ) {
      | Error(why) => refuse(why)
      | Ok(None) =>
        landed(code, row);
        code |> Updated.return_quiet;
      | Ok(Some(_)) when !settings.core.statics =>
        refuse("renaming needs statics on")
      | Ok(Some(rn)) =>
        switch (ItemEdit.apply_rename(~mod_root=ctx.mod_root, rn, row, seg)) {
        | Error(why) => refuse(EntryEdit.describe(why))
        | Ok(new_seg) =>
          let code = Workspace.with_segment(~settings, code, new_seg);
          landed(code, row);
          /* a kind's keyword leaves as a new definition's does */
          if (Option.is_some(rn.rn_kind)) {
            created := Some((row, fst(E.split_typed(sv.sv_text))));
          };
          code |> Updated.return;
        }
      };
    /* a new definition's name is the program's already (Settle) */
    | Row(_)
    | New(_) => code |> Updated.return_quiet
    };
  | Create(line, kw) => create(~settings, line, kw, code)
  | Type(line, edit) =>
    switch (text^) {
    | Some({line: on, fresh: Some(f), _} as t) when E.same_line(on, line) =>
      switch (
        live_edit(
          ~settings,
          ~schedule_workspace,
          ~slide_key=Persist.content_key(prefix, name),
          f.f_id,
          edit,
          code,
        )
      ) {
      /* one undo step with its definition's insertion. A refusal shown
         follows the name as it's typed */
      | Some(u) =>
        text :=
          Some({
            ...t,
            error:
              Option.bind(t.error, ~f=_ =>
                Option.bind(live_name(u.model.program, f.f_id), ~f=l =>
                  name_refusal(f, l.l_name)
                )
              ),
          });
        {
          ...u,
          historic: false,
        };
      | None =>
        incr(flash);
        code |> Updated.return_quiet;
      }
    /* typed toward a line that never came, or has gone */
    | _ => code |> Updated.return_quiet
    }
  | Settle(line, f, after) =>
    let program = code.program;
    /* leaving anyway ([Done]), a name that won't do is the hole again,
       which the blank rule drops, the line's row flashing */
    let name =
      switch (
        Option.map(
          ~f=pat => String.strip(EntryLayout.text(pat)),
          ScratchFocus.find_pat(
            ~root=Program.root(program),
            f.f_id,
            Program.document(program),
          ),
        )
      ) {
      | Some(n)
          when Poly.equal(after, Done) && Option.is_some(name_refusal(f, n)) =>
        incr(flash);
        Some("");
      | name => name
      };
    switch (name) {
    /* gone already (undone) */
    | None => code |> Updated.return_quiet
    | Some("") => drop(~settings, line, f.f_id, code)
    | Some(n) =>
      switch (name_refusal(f, n)) {
      | Some(why) =>
        text :=
          Some({
            ...E.at(line, ~fresh=f, ~seq=next_seq()),
            error: Some(why),
          });
        code |> Updated.return_quiet;
      | None =>
        /* a type or module's keyword leaves as its row comes */
        created := String.equal(f.f_kw, "") ? None : Some((f.f_id, f.f_kw));
        let outline = Program.outline(program);
        /* a cell of its own stays open, pinned now it has a row */
        let code =
          switch (program) {
          | Divided(dv)
              when
                Option.is_some(Divided.cell(f.f_id, dv))
                && !
                     List.exists(
                       ~f=(p: SlideView.pin) => Id.equal(p.p_id, f.f_id),
                       code.view.pins,
                     ) =>
            Workspace.realize(
              ~info_map=
                Workspace.fresh_info_map(
                  ~settings,
                  ~ctx_in=?Workspace.ctx_in(code),
                  ~hide_prim_at=Workspace.hide_prim_at(code),
                  program,
                ),
              SlideView.pin(~outline, f.f_id, code.view),
              code,
            )
          | _ => code
          };
        switch (after, text^) {
        /* the next line, below it or first inside it, unless the keys
           moved on meanwhile */
        | (Next, Some({line: New(a, _) as next, fresh: None, _}))
            when Id.equal(a, f.f_id) =>
          create(~settings, next, "", code)
        | _ =>
          if (E.exits(after)) {
            cursor := OutlineTree.label_path(f.f_id, outline);
          };
          /* its row shows the name now, not when the statics catch up */
          switch (OutlineTree.node_of(f.f_id, Program.outline(program))) {
          | Some(n') when n'.o_label == n => code |> Updated.return_quiet
          | _ =>
            CodeWithStatics.StaticsDebounce.force_on_next := true;
            code |> Updated.return_quiet(~recalculate=true);
          };
        };
      }
    };
  | Rekind(line, kw) =>
    switch (text^) {
    | Some({line: on, fresh: Some(f), _})
        when E.same_line(on, line) && f.f_kw != kw =>
      /* the name still the keyword typed, or blank to go back */
      switch (live_name(code.program, f.f_id)) {
      | Some({l_name, _})
          when
            String.equal(kw, "")
              ? String.equal(l_name, "") : l_name ++ " " == kw =>
        switch (
          remake(
            ~settings,
            ~schedule_workspace,
            ~slide_key=Persist.content_key(prefix, name),
            ~keep_name=false,
            line,
            f,
            kw,
            code,
          )
        ) {
        | Some(u) => u
        | None =>
          incr(flash);
          code |> Updated.return_quiet;
        }
      | _ => code |> Updated.return_quiet
      }
    | _ => code |> Updated.return_quiet
    }
  | Shift(from, to_) =>
    switch (text^) {
    /* the caret went there with the key */
    | Some({line: on, fresh: Some(f), _} as t) when E.same_line(on, to_) =>
      switch (
        remake(
          ~settings,
          ~schedule_workspace,
          ~slide_key=Persist.content_key(prefix, name),
          ~keep_name=true,
          to_,
          f,
          f.f_kw,
          code,
        )
      ) {
      | Some(u) =>
        /* into a folded row: unfolded, for the definition it then shows */
        switch (to_) {
        | New(m, Last) =>
          unfold(~prefix, ~name, m, Program.outline(u.model.program))
        | _ => ()
        };
        u;
      /* refused: the caret back where its definition still is */
      | None =>
        text :=
          Some({
            ...t,
            line: from,
          });
        incr(flash);
        code |> Updated.return_quiet;
      }
    | _ => code |> Updated.return_quiet
    }
  | Discard(line, d) => drop(~settings, line, d, code)
  | Focus =>
    JsUtil.focus_outline();
    code |> Updated.return_quiet;
  };
};

/* where row [r] shows in [outline]: itself, or the outermost row
   above it that's folded (a run of tests by its label) */
let shown_row = (~folds: OutlineTree.folds, r: Id.t, outline): E.key => {
  let rec go = (path, chain) =>
    switch (chain) {
    | [(n: OutlineTree.node, seg), ...rest] =>
      let path = path @ [seg];
      switch (E.key_of_node(n)) {
      | Some(k)
          when
            !Option.equal(Id.equal, n.o_id, Some(r))
            && OutlineTree.folded(~folds, path, n.o_kind) => k
      | _ => go(path, rest)
      };
    | [] => Item(r)
    };
  switch (OutlineTree.find_path(r, outline)) {
  | Some(chain) => go([], chain)
  | None => Item(r)
  };
};

/* the walk, kept while the outline, row and folds are (this runs every
   render) */
let shown_memo = Util.Slot.mk();

/* the row holding the editor's caret, or where it shows when folded away
   (OutlineFollow) */
let mark = (~deck: option(deck), ~zipper: Zipper.t): option(E.key) =>
  switch (program_of(deck)) {
  | None => None
  | Some(p) =>
    let statics = Program.statics(p);
    let outline = Program.outline(p);
    let row_of = id =>
      OutlineTree.enclosing_row(~info_map=statics.info_map, id, outline);
    /* the indicated term, else the enclosing tiles, else the
       neighbours (a caret in a comment or between items) */
    let candidates =
      Option.to_list(Indicated.index(zipper))
      @ List.map(
          ~f=((a: Ancestor.t, _)) => a.id,
          zipper.relatives.ancestors,
        )
      @ (
        switch (Siblings.neighbors(zipper.relatives.siblings)) {
        | (l, r) =>
          List.filter_map(~f=x => Option.map(~f=Piece.id, x), [r, l])
        }
      );
    let row =
      switch (List.find_map(~f=row_of, candidates), p) {
      | (Some(r), _) => Some(r)
      | (None, Divided(d)) => Option.map(~f=fst, Divided.active(d))
      | (None, Whole(_)) => None
      };
    let folds = folds(deck);
    Option.map(
      ~f=
        r =>
          Util.Slot.get(
            ~same=
              ((t, r, f), (t', r', f')) =>
                phys_equal(t, t') && r == r' && phys_equal(f, f'),
            shown_memo,
            (outline, r, folds),
            () => shown_row(~folds, r, outline),
          ),
      row,
    );
  };

/* the path of the row [k] names in [outline]: a run's is its tests' parent */
let key_path = (k: E.key, outline): option(OutlineTree.path) =>
  switch (k) {
  | Item(id) => OutlineTree.label_path(id, outline)
  | Run(first) => OutlineTree.run_of(first, outline)
  };

/* single-slot vdom memo: building the outline is O(program), but its
   inputs change on edits, statics frames and outline use, not per caret
   move.
   the statics' info map (the record is new every frame), the outline and
   test results compare by identity, the rest by value */
let memo = Util.Slot.mk();
/* the cell code's refusals of the rows: per program, not per frame */
let refusals = Util.Slot.mk();
let same =
    (
      (((info_map, error_ids), outline), results, rest),
      (((info_map', error_ids'), outline'), results', rest'),
    ) =>
  phys_equal(info_map, info_map')
  && error_ids == error_ids'
  && phys_equal(outline, outline')
  && Option.equal(phys_equal, results, results')
  && rest == rest';

/* a level above the slide (OutlineSidebar.above): whether it's shown in
   the slide's place, the way up (true) and back, and its chip's click */
type enclosing = {
  e_above: OutlineSidebar.above,
  e_shown: bool,
  e_go: bool => Effect.t(unit),
  e_chip: Effect.t(unit),
};

let level =
    (~enclosing: option(enclosing), deck: option(deck))
    : OutlineSidebar.level =>
  switch (enclosing, deck) {
  | (Some(e), Some(d)) when e.e_shown => Enclosing(e.e_above, slide_name(d))
  | (Some(e), Some(_)) => InSlide(e.e_above)
  | (Some(_), None)
  | (None, _) => Plain
  };

/* the outline of the slide's whole program in Scratch and Documentation,
   else of the current editor's [statics] and [segment]: so too at a
   level above the slide, for navigating only */
let view =
    (
      ~arrows: bool,
      ~deck: option(deck),
      ~statics: CachedStatics.t,
      ~segment: Segment.t,
      ~inject: Action.t => Effect.t(unit),
      ~inject_workspace: Workspace.Action.t => Effect.t(unit),
      ~jump: Id.t => Effect.t(unit),
      ~leave: Effect.t(unit),
      ~statics_on: bool,
      ~enclosing: option(enclosing)=?,
      (),
    )
    : Node.t => {
  let level = level(~enclosing, deck);
  let deck =
    switch (level) {
    | Enclosing(_) => None
    | Plain
    | InSlide(_) => deck
    };
  let program = program_of(deck);
  let statics =
    switch (program) {
    | Some(p) => Program.statics(p)
    | None => statics
    };
  let is_deck = Option.is_some(deck);
  let name = Option.value_map(deck, ~default="", ~f=slide_name);
  /* a menu, cursor or name being typed doesn't follow you to another
     slide */
  let slide =
    Option.map(
      ~f=((prefix, _) as d) => Persist.content_key(prefix, slide_name(d)),
      deck,
    );
  if (slide != owner^) {
    owner := slide;
    menu := None;
    cursor := None;
    text := None;
    drawn := None;
    created := None;
    flash := 0;
    refused := None;
    blank_from := None;
    /* seq stays: it only ever counts up */
  };
  /* the item text mode's caret went to, found in the editor */
  switch (OutlineFollow.wanted^, program) {
  | (Some(id), Some(p)) =>
    OutlineFollow.wanted := None;
    OutlineFollow.spot := spot(p, id);
  | _ => ()
  };
  let world_folded = world_defaults(deck, world_of(deck));
  let folds =
    switch (level) {
    | Enclosing(_) => above_folds^
    | Plain
    | InSlide(_) => folds(deck)
    };
  let focused =
    switch (deck) {
    | Some((_, m)) => ScratchModel.Model.focused_names(m)
    | None => []
    };
  let slide_view =
    switch (deck) {
    | Some((_, m)) => ScratchModel.Model.current_view(m)
    | None => None
    };
  let results =
    Option.bind(program, ~f=p =>
      EvalResult.Model.test_results(Program.result(p))
    );
  /* a new definition's name, as the editor has it: it changes as the
     program does, not the statics */
  let live =
    switch (text^, program) {
    | (Some({fresh: Some(f), _}), Some(p)) => live_name(p, f.f_id)
    | _ => None
    };
  /* this slide's program, never another document's */
  let outline =
    switch (program) {
    | Some(p) => Program.outline(p)
    | None => Outline.of_program(~root=Sort.Exp, segment)
    };
  let key = (
    ((statics.info_map, statics.error_ids), outline),
    results,
    (
      arrows,
      focused,
      is_deck,
      name,
      folds,
      menu^,
      menu_sel^,
      slide_view,
      cursor^,
      text^,
      flash^,
      refused^,
      created^,
      live,
      statics_on,
      level,
      WorldSummaries.version^,
    ),
  );
  Util.Slot.get(
    ~same,
    memo,
    key,
    () => {
      let (error_items, error_subtree) =
        OutlineTree.error_badges(
          ~info_map=statics.info_map,
          statics.error_ids,
          outline,
        );
      /* the World's unloaded slides, by their summaries */
      let error_subtree =
        switch (deck) {
        | Some((prefix, _)) when prefix == WorldDeck.prefix =>
          error_subtree @ WorldSummaries.error_rows()
        | Some(_)
        | None => error_subtree
        };
      /* in the library's world, the slide's module goes by the slide's
         name, and the program by the level above's crumb */
      let world = world_of(deck);
      let label = id =>
        switch (OutlineTree.node_of(id, outline)) {
        | _ when world == Some(id) =>
          SlidePath.leaf(SlidePath.of_string(name))
        | Some(n) => n.o_label
        | None => ""
        };
      let (h_open, h_parked) =
        switch (slide_view) {
        | Some(v) =>
          let n = List.length(SlideView.visible(~outline, v));
          v.parked ? (0, n) : (n, 0);
        | None => (0, 0)
        };
      let props: OutlineSidebar.props = {
        arrows,
        stack_controls: is_deck,
        refusal: {
          let refused =
            lazy(
              Util.Slot.get(
                ~same=
                  ((p, t), (p', t')) =>
                    Option.equal(phys_equal, p, p') && phys_equal(t, t'),
                refusals,
                (program, outline),
                () =>
                  ScratchFocus.refusals(
                    /* outside a slide, an editor is expression-rooted */
                    ~root=
                      Option.value_map(
                        program,
                        ~default=Sort.Exp,
                        ~f=Program.root,
                      ),
                    ~want=id => Id.Map.mem(id, OutlineTree.row_ids(outline)),
                    switch (program) {
                    | Some(Divided(d)) => Divided.document(d)
                    | _ => segment
                    },
                  ),
              )
            );
          id => Id.Map.find_opt(id, Lazy.force(refused));
        },
        folded: (path, n) =>
          switch (
            List.Assoc.find(folds, path, ~equal=Poly.equal),
            world_folded(path, n),
          ) {
          | (Some(f), _) => f
          | (None, Some(f)) => f
          | (None, None) => OutlineTree.folded(~folds, path, n.o_kind)
          },
        header: {
          h_level: level,
          h_program: Option.is_none(world) ? name : "",
          h_trail:
            switch (slide_view) {
            | Some(v) => List.map(~f=id => (id, label(id)), v.zoom)
            | None => []
            },
          h_open,
          h_parked,
        },
        zoom_root: Option.bind(slide_view, ~f=SlideView.zoom_root),
        cursor: cursor^,
        created: created^,
        flash: flash^,
        refused: refused^,
        pinned:
          switch (slide_view) {
          | Some(v) => List.map(~f=(p: SlideView.pin) => p.p_id, v.pins)
          | None => []
          },
        focused_entries: focused,
        error_items,
        error_subtree,
        menu: menu^,
        menu_sel: menu_sel^,
        /* live ✓/✗ for test rows, from the whole program's result */
        test_status: id =>
          Option.bind(results, ~f=(tr: Language.TestResults.t) =>
            Language.TestMap.lookup(id, tr.test_map)
            |> Option.map(~f=Language.TestMap.joint_status)
          ),
        blank: id =>
          switch (program) {
          | Some(p) => blank_body(p, id)
          | None => false
          },
        live,
        check:
          refusal(
            ~statics_on,
            ~mod_root=
              Option.value_map(program, ~default=false, ~f=p =>
                Sort.equal(Program.root(p), Sort.Mod)
              ),
            ~info_map=Lazy.from_val(statics.info_map),
            ~outline,
            ~seg=
              lazy(
                Option.value_map(
                  program,
                  ~default=segment,
                  ~f=Program.document,
                )
              ),
            ~live,
          ),
      };
      /* a row inside an open cell can't open on its own: go to it there */
      let nested = id =>
        switch (program) {
        | Some(Divided(d)) =>
          switch (Divided.owner(id, d)) {
          | Some(e) => !Id.equal(e.e_id, id)
          | None => false
          }
        | _ => false
        };
      /* the toggle's: inside a zoomed module's members view an item still
         opens its own cell (a world slide is always one) */
      let nested_in_item = id =>
        switch (program) {
        | Some(Divided(d)) =>
          switch (Divided.owner(id, d)) {
          | Some(e) => e.e_id != id && e.e_kind != Members
          | None => false
          }
        | Some(Whole(_))
        | None => false
        };
      let redraw = inject(Redraw);
      /* row mode's cursor for a line: its row's, or a new definition's
         anchor */
      let path_of = (line: E.line) =>
        switch (line) {
        | Row(path, key) =>
          switch (
            Option.bind(E.item_of(key), ~f=id =>
              OutlineTree.label_path(id, outline)
            )
          ) {
          | Some(_) as p => p
          | None => Some(path)
          }
        | New(a, _) => OutlineTree.label_path(a, outline)
        };
      /* what saves [t]'s line as the caret leaves it ([after]): the name
         typed there, or a new definition's check */
      let save = (t: E.t, after: E.after) =>
        switch (t.fresh, t.pending) {
        | (Some(f), _) => inject(Settle(t.line, f, after))
        | (None, Some(s)) =>
          inject(
            Save(
              {
                sv_line: t.line,
                sv_text: s,
                sv_col: t.col,
              },
              after,
            ),
          )
        | (None, None) => Effect.Ignore
        };
      let save_current = (after: E.after) =>
        Option.value_map(text^, ~default=Effect.Ignore, ~f=t =>
          save(t, after)
        );
      /* a New line's definition, made as the line starts */
      let create = (line: E.line, kw: string) =>
        switch (line) {
        | New(_) => inject(Create(line, kw))
        | Row(_) => Effect.Ignore
        };
      let on: OutlineSidebar.handlers = {
        jump,
        /* a plain click with cells open adds (or moves to) that cell; it
           never replaces them */
        focus: id =>
          nested(id) ? jump(id) : inject_workspace(FocusEnsure(id)),
        toggle: id =>
          nested_in_item(id)
            ? jump(id) : inject_workspace(FocusToggle(id)),
        toggle_run: id => inject_workspace(FocusToggleRun(id)),
        toggle_collapse: path =>
          switch (level) {
          | Enclosing(_) =>
            Effect.Many([
              Effect.of_sync_fun(fold_above(outline), path),
              redraw,
            ])
          | Plain
          | InSlide(_) => inject(Collapse(path))
          },
        zoom_to: m => inject_workspace(ZoomTo(m)),
        go_above: up =>
          Option.value_map(
            ~default=Effect.Ignore,
            ~f=e => e.e_go(up),
            enclosing,
          ),
        above_chip:
          Option.value_map(
            ~default=Effect.Ignore,
            ~f=e => e.e_chip,
            enclosing,
          ),
        zoom_in: id => inject_workspace(ZoomIn(id)),
        show_whole: b => inject_workspace(ShowWhole(b)),
        discard: inject_workspace(UnfocusDef),
        zoom_out: inject_workspace(ZoomOut),
        get_cursor: () => cursor^,
        /* a row's flash stays with it */
        set_cursor: c => {
          cursor := c;
          created := None;
          flash := 0;
          refused := None;
          redraw;
        },
        /* the outline starts at the row holding the caret */
        focused:
          Effect.Many([
            Effect.of_sync_fun(
              () =>
                switch (OutlineFollow.mark^) {
                | Some(k) => cursor := key_path(k, outline)
                | None => ()
                },
              (),
            ),
            redraw,
          ]),
        leave,
        text: {
          current: text^,
          get: () => text^,
          set: (~placed=false, t) => {
            text :=
              placed
                ? Option.map(
                    ~f=
                      (t: E.t) =>
                        {
                          ...t,
                          seq: next_seq(),
                        },
                    t,
                  )
                : t;
            created := None;
            flash := 0;
            redraw;
          },
          start: (~kw="", line, col) => {
            let req = save_current(Stay);
            text := Some(E.at(line, ~col, ~seq=next_seq()));
            created := None;
            flash := 0;
            /* a new member's line unfolds its module, where it lands */
            let unfold =
              switch (line) {
              | New(m, First | Last)
                  when !OutlineTree.expanded(~folds, m, outline) =>
                Option.value_map(
                  OutlineTree.label_path(m, outline),
                  ~default=Effect.Ignore,
                  ~f=p =>
                  inject(Collapse(p))
                )
              | _ => Effect.Ignore
              };
            Effect.Many([req, unfold, create(line, kw), redraw]);
          },
          go: (~discard=false, line, col, col_target) => {
            let req = discard ? Effect.Ignore : save_current(Stay);
            text :=
              Some({
                ...E.at(line, ~col, ~seq=next_seq()),
                col_target,
              });
            created := None;
            flash := 0;
            Effect.Many([req, create(line, ""), redraw]);
          },
          save: after =>
            switch (text^) {
            | None => Effect.Ignore
            | Some(t) =>
              let req = save(t, after);
              switch (after, t.fresh) {
              | (Leave | Done, _) =>
                text := None;
                cursor := path_of(t.line);
              /* the next line waits for its definition */
              | (Next, Some(f)) =>
                text := Some(E.at(E.next_line(f), ~seq=next_seq()))
              | (Stay | Next, _) =>
                /* the save takes what's typed; a refusal brings it back */
                text :=
                  Some({
                    ...t,
                    pending: None,
                    error: None,
                  })
              };
              flash := 0;
              Effect.Many([req, redraw]);
            },
          abandon: () => {
            let drop =
              switch (text^) {
              | Some({fresh: Some(f), line, _}) =>
                inject(Discard(line, f.f_id))
              | _ => Effect.Ignore
              };
            Option.iter(~f=(t: E.t) => cursor := path_of(t.line), text^);
            text := None;
            Effect.Many([drop, redraw]);
          },
          discard: d =>
            switch (text^) {
            | Some(t) => inject(Discard(t.line, d))
            | None => Effect.Ignore
            },
          type_: edit =>
            switch (text^) {
            | Some(t) => inject(Type(t.line, edit))
            | None => Effect.Ignore
            },
          /* read as the editor's ⌘V reads it. The read is async: the text
             is for the line it was pasted on, if the caret is still there */
          paste: () =>
            switch (text^) {
            | Some(t) =>
              Effect.bind(JsUtil.read_clipboard(), ~f=s =>
                inject(Type(t.line, Paste(s)))
              )
            | None => Effect.Ignore
            },
          rekind: kw =>
            switch (text^) {
            | Some(t) => inject(Rekind(t.line, kw))
            | None => Effect.Ignore
            },
          /* the caret on its line there at once, for the keys after */
          shift: to_ =>
            switch (text^) {
            | Some(t) =>
              text :=
                Some({
                  ...t,
                  line: to_,
                });
              Effect.Many([inject(Shift(t.line, to_)), redraw]);
            | None => Effect.Ignore
            },
          op: (op, id) =>
            switch (text^) {
            | None => inject(DefOp(op, id))
            | Some(t) =>
              /* a delete drops what's typed; other ops save it first */
              let req =
                Poly.equal(op, Delete) ? Effect.Ignore : save(t, Stay);
              text :=
                Some({
                  ...t,
                  pending: None,
                  error: None,
                });
              Effect.Many([req, inject(DefOp(op, id))]);
            },
          flash:
            Effect.Many([
              Effect.of_sync_fun(() => incr(flash), ()),
              redraw,
            ]),
          relocate: t => text := Some(t),
          note: i => drawn := Some(i),
          last: () => drawn^,
        },
        menu_open: (at, x, y) => {
          menu := Some((at, x, y));
          menu_sel := 0;
          redraw;
        },
        menu_close:
          Effect.Many([
            Effect.of_sync_fun(
              () => {
                menu := None;
                menu_sel := 0;
              },
              (),
            ),
            redraw,
          ]),
        menu_select: i => {
          menu_sel := i;
          redraw;
        },
        get_menu: () => menu^,
        get_menu_sel: () => menu_sel^,
        def_op: (op, id) => inject(DefOp(op, id)),
      };
      OutlineSidebar.view(~props, ~on, outline);
    },
  );
};
