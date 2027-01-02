open Haz3lcore;
module Edit = Test_ItemCompletionLaw;
module Order = Test_TypingOrder;
let require = Edit.require;

/* A row ends in a freshly allocated display newline. Its id belongs
   to neither input. Compare the actual newlines with the other ids. */
let same_piece = (a, b) =>
  Poly.equal(a, b) || Piece.is_linebreak(a) && Piece.is_linebreak(b);

/* Every row has the same width, contents, position and line number. */
let same_rows = (m: Measured.t, whole: Measured.t) =>
  Int.equal(Measured.total_rows(m), List.length(whole.piece_rows))
  && Measured.Rows.equal(Poly.equal, m.rows, whole.rows)
  && List.equal(List.equal(same_piece), m.piece_rows, whole.piece_rows)
  && Poly.equal(Measured.line_numbers(m), Measured.line_numbers(whole));

/* Every source id, including the ones just deleted, gives the same
   span and the same individual shard positions. */
let same_places = (ids, m, whole) =>
  List.for_all(ids, ~f=id =>
    Bool.equal(
      Measured.has_id(m, id),
      Option.is_some(Measured.find_opt_by_id(id, whole)),
    )
    && Poly.equal(
         Measured.find_opt_by_id(id, m),
         Measured.find_opt_by_id(id, whole),
       )
    && Poly.equal(Measured.shards(id, m), Measured.shards(id, whole))
    && Poly.equal(Measured.secondary(id, m), Measured.secondary(id, whole))
    && Poly.equal(Measured.projector(id, m), Measured.projector(id, whole))
  );

/* Draw with the very same whole measurement that supplied the positions. */
let checked_whole = (prior, seg, shapes, drawers, m) => {
  let whole = Measured.of_segment(seg, shapes, drawers);
  require("row contents and line numbers", same_rows(m, whole));
  require(
    "positions and shards",
    same_places(Segment.ids(seg) @ prior, m, whole),
  );
  whole;
};
let whole_for = (prior, s: CachedSyntax.t) =>
  checked_whole(prior, s.segment, s.shape_map, s.refractor_rows, s.measured);
let check = (prior, seg, shapes, drawers, m) =>
  ignore(checked_whole(prior, seg, shapes, drawers, m));

module H = Virtual_dom_test_helpers.Node_helpers;

/* Both drawings use the same geometry. A negative extent invalidates
   an SVG even if the trees agree. */
let valid_box = box =>
  switch (String.split(~on=' ', box)) {
  | [_, _, width, height] =>
    Float.(of_string(width) >= 0.0 && of_string(height) >= 0.0)
  | _ => false
  };

/* Compare the actual rendered tree, including whitespace. Drop just the
   spans grouping a measured line and the callbacks on interactive nodes. */
let rec visible = (node: H.t) =>
  switch (node) {
  | Element(e) =>
    Option.iter(
      List.Assoc.find(e.attributes, "viewBox", ~equal=String.Caseless.equal),
      ~f=box =>
      require("valid_box " ++ box, valid_box(box))
    );
    let children = List.concat_map(e.children, ~f=visible);
    if (H.has_class(~cls="code-run", node)
        || H.has_class(~cls="mark-run", node)) {
      require(
        "plain groups",
        List.is_empty(e.styles)
        && List.is_empty(e.hooks)
        && List.is_empty(e.handlers),
      );
      children;
    } else if (H.has_class(~cls="code-chunk", node)) {
      if (H.has_class(~cls="single-row", node)) {
        require(
          "the break stays outside a row's box",
          !String.contains(H.inner_text(node), '\n'),
        );
      };
      require(
        "a plain grouping span",
        String.Caseless.equal(e.tag_name, "span")
        && List.is_empty(e.styles)
        && List.is_empty(e.hooks)
        && List.is_empty(e.handlers),
      );
      children;
    } else {
      [
        H.Element({
          ...e,
          children,
          hooks: [],
          handlers: [],
        }),
      ];
    };
  | Text(_)
  | Widget => [node]
  };

let paint = (~globals, ~statics, editor: Editor.t, syntax) =>
  DrawingWork.view(
    ~globals,
    Web.CodeWithStatics.Model.mk(
      ~statics,
      {
        ...editor,
        syntax,
      },
    ),
  )
  |> H.unsafe_convert_exn
  |> visible;

/* Read the display source again from the current zipper. The two
   pictures share the supplied fold sizes and probe heights. The whole
   measurement has no reusable lines and the read has no saved operands. */
let same_picture =
    (~globals, ~statics, editor: Editor.t, s: CachedSyntax.t, whole) => {
  let z = editor.state.zipper;
  let segment = Zipper.unselect_and_zip(z);
  let selection_ids = Selection.selection_ids(z.selection);
  require("current display source", Poly.equal(segment, s.segment));
  require(
    "current selection",
    List.equal(Id.equal, selection_ids, s.selection_ids),
  );
  require(
    "current missing shards",
    Poly.equal(Segment.global_missing_shards(segment), s.missing_shards),
  );
  let fresh = MakeTerm.go_impl(segment);
  Edit.check_records(
    (field, same) => require("display " ++ field, same),
    {
      term: MakeTerm.go(segment).term,
      terms: s.terms,
      projectors: s.projectors,
      projector_list: s.projector_list,
      term_data: s.term_data,
    },
    fresh,
  );
  let MakeTerm.{ term: _, terms, projectors, projector_list, term_data } = fresh;
  let draw = paint(~globals, ~statics, editor);
  /* Make fresh site lists too. They own the last visibility answers. */
  let statics: CachedStatics.t = {
    ...statics,
    error_ids: List.map(statics.error_ids, ~f=Fn.id),
    warning_ids: List.map(statics.warning_ids, ~f=Fn.id),
  };
  let reference = paint(~globals, ~statics, editor);
  Poly.equal(
    draw(s),
    reference({
      ...s,
      segment,
      selection_ids,
      terms,
      term_data,
      projectors,
      projector_list,
      measured: whole,
    }),
  );
};

let observations = QuickAndSlow.aim(~minimum=200, "states compared");
let observe = (~root, z, prior, s: CachedSyntax.t) => {
  let whole = whole_for(prior, s);
  let editor = Editor.Model.mk(~root, z);
  require(
    "whole drawing after key",
    same_picture(
      ~globals=Test_HighlightProjector.globals,
      ~statics=CachedStatics.empty,
      editor,
      s,
      whole,
    ),
  );
  QuickAndSlow.reach(observations);
  s;
};

/* Read the displayed pieces and the semantic source independently.
   An unparsed buffer can occur in just the former. */
let refresh = (~root, previous, z) => {
  Edit.after_key(~root, z);
  let (prior, fresh) =
    switch (previous) {
    | None => ([], CachedSyntax.init(z))
    | Some(s: CachedSyntax.t) => (
        Segment.ids(s.segment),
        CachedSyntax.calculate(
          ~show_implicit_quantifiers=false,
          z,
          Id.Map.empty,
          Id.Map.empty,
          CachedSyntax.mark_old(s),
        ),
      )
    };
  observe(~root, z, prior, fresh);
};

let step = (~root, (z, syntax), a) => {
  let next = Order.perform_at(~root, ~syntax, z, a);
  (next, refresh(~root, Some(syntax), next));
};

let follow = (~root, z, actions) =>
  List.fold(actions, ~init=(z, refresh(~root, None, z)), ~f=step(~root));

/* A key can leave an unfinished or unchanged program. Compare every prefix. */
let sequence = ((root, text, actions)) => {
  let z = String.is_empty(text) ? Zipper.init() : Edit.loaded(~root, text);
  ignore(follow(~root, z, actions));
  true;
};

let edits = size =>
  QCheck.make(Order.gen_actions(~size), ~print=Edit.show_edit);
let law =
  QuickAndSlow.law(
    /* Each move and edit draws a reference frame. Try two sequences
       in quick and keep all ten batches of longer sequences in full. */
    ~quick=2,
    ~count=150,
    ~parts=10,
    ~slow_cases=edits(5),
    ~aims=[observations],
    "each edited layout and picture agree with drawing the whole program",
    edits(2),
    sequence,
  );

/* Moving a complete line must keep its local work and change its origin. */
let shifted = () => {
  let row = Test_Memo.parse_segment("1\n");
  let before = [Piece.mk_secondary(Id.mk(), "\n"), ...row];
  let after = [Piece.mk_secondary(Id.mk(), "\n"), ...before];
  let measure = seg =>
    Measured.of_program_segment(seg, Id.Map.empty, Id.Map.empty);
  let old = measure(before);
  ignore(measure(Test_Memo.parse_segment("another editor")));
  let now =
    Measured.of_program_segment(
      ~previous=old,
      after,
      Id.Map.empty,
      Id.Map.empty,
    );
  let get = m => Measured.line_at(row, m) |> Option.value_exn |> fst;
  Alcotest.(
    check(bool, "line shared", true, phys_equal(get(old), get(now)))
  );
  check(Segment.ids(before), after, Id.Map.empty, Id.Map.empty, now);
};

/* Changes to a fold and to a drawer can move the same untouched suffix. */
let reshaped = () => {
  let z =
    PersistentZipper.parse_text(
      ~source="draw",
      ~root=Exp,
      "let a = 1 in\nlet b = ^^fold(2) in\nb",
    )
    |> Option.value_exn;
  let s = CachedSyntax.init(z);
  let tile = Test_HighlightProjector.tile("b", s.segment) |> Option.value_exn;
  Alcotest.(check(int, "one fold", 1, Id.Map.length(s.projectors)));
  let previous = ref(s.measured);
  /* Walk the heights in alternating directions so only the fold
     changes at a turn. Otherwise a new drawer hides a stale fold. */
  let heights = [0, 3, 1];
  List.iteri(
    ProjectorCore.Shape.[Inline, Block(2), Tab(2), Tab(1), Block(1)],
    ~f=(i, vertical) => {
      let shapes =
        Id.Map.map(s.projectors, ~f=_ =>
          ProjectorCore.Shape.{
            horizontal: 3,
            vertical,
          }
        );
      List.iter(
        i mod 2 == 0 ? heights : List.rev(heights),
        ~f=height => {
          let drawers = Id.Map.singleton(tile, height);
          let m =
            Measured.of_program_segment(
              ~previous=previous^,
              s.segment,
              shapes,
              drawers,
            );
          previous := m;
          check([], s.segment, shapes, drawers, m);
        },
      );
    },
  );
};

/* Looking up the first two written parents or the first visible one
   agrees with inspecting the full ancestry, including inside a fold. */
let same_ancestors = (~info_map, measured, whole) =>
  Id.Map.for_alli(
    info_map,
    ~f=(~key as id, ~data as info) => {
      let parents = Language.Info.ancestors_of(info);
      let shown =
        List.find([id, ...parents], ~f=id =>
          Option.is_some(Measured.find_opt_by_id(id, whole))
        );
      List.equal(
        Id.equal,
        Language.Info.first_ancestors(~n=2, info),
        List.take(parents, 2),
      )
      && Option.equal(
           Id.equal,
           Language.Info.parent_id_of(info),
           List.hd(parents),
         )
      && Option.equal(
           Id.equal,
           ErrorSites.located(~info_map, ~measured, id),
           shown,
         );
    },
  );

let picture = (~globals, ~statics: CachedStatics.t, editor: Editor.t) => {
  let z = editor.state.zipper;
  let s =
    CachedSyntax.calculate(
      ~show_implicit_quantifiers=false,
      z,
      statics.info_map,
      Id.Map.empty,
      ~elaborated=Some(statics.elaborated),
      CachedSyntax.mark_old(editor.syntax),
    );
  let whole = whole_for(Segment.ids(editor.syntax.segment), s);
  require(
    "first two written parents and nearest visible ancestor",
    same_ancestors(~info_map=statics.info_map, s.measured, whole),
  );
  require(
    "whole editor drawing",
    same_picture(~globals, ~statics, editor, s, whole),
  );
};

let frames = QuickAndSlow.aim(~minimum=150, "full editor frames");
let frame = (model: Web.History.Model.t, statics) => {
  let editor = Web.Page.Update.get_editor(model.current).editor;
  let globals = model.current.globals;
  let globals = {
    ...globals,
    settings: {
      ...globals.settings,
      line_numbers: true,
    },
  };
  picture(~globals, ~statics, editor);
  QuickAndSlow.reach(frames);
};

let page = (member, spec) => {
  let text =
    Edit.history_text(member, spec)
    |> String.substr_replace_all(~pattern="; ", ~with_=";\n")
    |> String.substr_replace_all(~pattern="{ ", ~with_="{\n")
    |> String.substr_replace_first(
         ~pattern="let b = a",
         ~with_="let b = ^^fold(a)",
       );
  let z =
    PersistentZipper.parse_text(~source="draw", ~root=Exp, text)
    |> Option.value_exn;
  let id =
    Test_HighlightProjector.tile("1", Zipper.zip(z)) |> Option.value_exn;
  let z = {
    ...z,
    refractors: {
      ...z.refractors,
      manuals: [(id, Refractors.mk_entry(Probe))],
    },
  };
  let model = DrawingWork.model(z, "1");
  let s = CachedSyntax.init(z);
  require(
    "fold and probe are present",
    !Id.Map.is_empty(s.projectors) && !List.is_empty(z.refractors.manuals),
  );
  (model, EditorWork.statics(~is_dynamic_term=false, z));
};

/* Edit over a member boundary and walk the real history both ways.
   Keep the previous type check visible until the new one arrives. */
let history = ((member, spec, paste, redo)) => {
  let (initial, statics) = page(member, spec);
  frame(initial, statics);
  let step = (model, a) => {
    let next = Test_Undo.apply(model, a);
    frame(next, statics);
    next;
  };
  let right = Edit.edit(Select(Resize(Local(Right, ByChar))));
  let selected = step(step(initial, right), right);
  let z = Web.Page.Update.get_editor(selected.current).editor.state.zipper;
  require(
    "selected the separator and the newline",
    String.equal(Order.selected(z), ";\n"),
  );
  let replaced = step(selected, Edit.edit(Paste(paste)));
  require(
    "paste changed text",
    !String.equal(Test_Undo.text_of(initial), Test_Undo.text_of(replaced)),
  );
  let back = step(replaced, Test_Undo.undo);
  require(
    "undo restored text",
    String.equal(Test_Undo.text_of(initial), Test_Undo.text_of(back)),
  );
  let end_ = redo ? step(back, Test_Undo.redo) : replaced;
  let z = Web.Page.Update.get_editor(end_.current).editor.state.zipper;
  frame(end_, EditorWork.statics(~is_dynamic_term=false, z));
  true;
};
let pages =
  QuickAndSlow.law(
    ~quick=1,
    ~count=30,
    ~aims=[frames],
    "whole drawing after selection, paste and undo with a folded reference and a probe in a submodule",
    QCheck.make(Edit.history_draw, ~print=((member, spec, paste, redo)) =>
      Printf.sprintf(
        "%s paste %S redo %b",
        Edit.history_text(member, spec),
        paste,
        redo,
      )
    ),
    history,
  );

let draw_code =
    (
      ~on_line=?,
      ~refine_sort=(_, x) => x,
      ~buffer_ids=[],
      ~font_metrics=Web.FontMetrics.init,
      ~settings=Web.Settings.Model.init,
      s: CachedSyntax.t,
      measured,
    ) =>
  Web.Code.view(
    ~on_line?,
    ~refine_sort,
    ~settings,
    ~measured,
    ~buffer_ids,
    ~term_data=s.term_data,
    ~font_metrics,
    ~shape_map=s.shape_map,
    ~refractor_rows=s.refractor_rows,
    s.segment,
  );

let span = n => H.has_class(~cls="code-chunk", H.unsafe_convert_exn(n));
let flatten = List.concat_map(~f=n => visible(H.unsafe_convert_exn(n)));

/* Every transition changes the displayed text or its classes. The
   cached lines agree with drawing the same request without any lines. */
let pictures = (what, s: CachedSyntax.t, states, draw) => {
  let whole = Measured.of_segment(s.segment, s.shape_map, s.refractor_rows);
  let step = (prior, state) => {
    let now = draw(state, s.measured);
    require(what ++ " exercises a reusable line", List.exists(now, ~f=span));
    let actual = flatten(now);
    require(
      what ++ " matches a whole drawing",
      Poly.equal(actual, flatten(draw(state, whole))),
    );
    require(
      what ++ " visibly changed the line",
      Option.for_all(prior, ~f=before => !Poly.equal(before, actual)),
    );
    Some(actual);
  };
  ignore(List.fold(states, ~init=None, ~f=step));
};

/* Match by source id, even when an inserted row moves the line. */
let line_nodes = (s: CachedSyntax.t) => {
  let nodes = ref(Id.Map.empty);
  let on_line = (line, node) => {
    let key = Piece.id(List.hd_exn(Measured.pieces(line)));
    nodes := Id.Map.set(nodes^, ~key, ~data=(line, node));
  };
  ignore(draw_code(~on_line, s, s.measured));
  nodes^;
};

let shared = QuickAndSlow.aim(~minimum=100, "unchanged spans");
/* A line with the same pieces, layout and visible attributes keeps its node. */
let same_nodes = (prior, current) =>
  Id.Map.for_alli(current, ~f=(~key, ~data as (line, node)) =>
    switch (Id.Map.find(prior, key)) {
    | Some((old, before))
        when
          Poly.equal(Measured.pieces(old), Measured.pieces(line))
          && Int.equal(
               Measured.line_height(old),
               Measured.line_height(line),
             )
          && Poly.equal(flatten([before]), flatten([node])) =>
      QuickAndSlow.reach(shared);
      phys_equal(before, node);
    | _ => true
    }
  );

/* Keep the first check on screen through a burst. Redraw with the new
   check at the end so a mark can change far from the edit. */
let burst = ((shape, n, actions)) => {
  let (token, text) = EditorWork.drawing_program(~brackets=true, shape, n);
  let model = DrawingWork.model(EditorWork.zipper_of(text), token);
  let globals = model.current.globals;
  let globals = {
    ...globals,
    settings: {
      ...globals.settings,
      line_numbers: true,
    },
  };
  let editor = Web.Page.Update.get_editor(model.current).editor;
  let z = editor.state.zipper;
  let statics = EditorWork.statics(~is_dynamic_term=false, z);
  let initial = CachedSyntax.init(z);
  let see = (z, s, statics) =>
    require(
      "whole grouped picture",
      same_picture(
        ~globals,
        ~statics,
        Editor.Model.mk(~root=Exp, z),
        s,
        whole_for([], s),
      ),
    );
  see(z, initial, statics);
  let step = ((z, s, nodes), action) => {
    let z = Order.perform_at(~root=Exp, ~syntax=s, z, action);
    let next =
      CachedSyntax.calculate(
        ~show_implicit_quantifiers=false,
        z,
        statics.info_map,
        Id.Map.empty,
        CachedSyntax.mark_old(s),
      );
    see(z, next, statics);
    let current = line_nodes(next);
    require("same line gives the same node", same_nodes(nodes, current));
    (z, next, current);
  };
  let nodes = line_nodes(initial);
  require("at least eight measured lines", Id.Map.length(nodes) >= 8);
  let (z, s, _) = List.fold(actions, ~init=(z, initial, nodes), ~f=step);
  see(z, s, EditorWork.statics(~is_dynamic_term=false, z));
  true;
};

let bursts = {
  open QCheck.Gen;
  let inputs = length =>
    QCheck.make(
      {
        let* shape = oneof_list(["module", "chain"]);
        let* n = int_range(11, 15);
        let+ edits = Order.wide_edits(length);
        (
          shape,
          n,
          [
            Action.Insert("1"),
            Project(SetIndicated(Specific(Fold))),
            ...edits,
          ],
        );
      },
      ~print=((shape, n, edits)) =>
      Edit.show_edit((
        Exp,
        snd(EditorWork.drawing_program(~brackets=true, shape, n)),
        edits,
      ))
    );
  QuickAndSlow.law(
    ~quick=1,
    ~count=30,
    ~aims=[shared],
    ~slow_cases=inputs(int_range(2, 8)),
    "grouped drawings agree with whole drawings and reuse unchanged lines",
    inputs(return(1)),
    burst,
  );
};

/* A change of spelling at the same caret row leaves all numbers alone. */
let same_gutter = () => {
  let model =
    DrawingWork.model(
      AtOnce.zipper("let a = 1 in\nlet b = 2 in\na + b"),
      "2",
    );
  let before = Web.Page.Update.get_editor(model.current);
  let changed = Test_Undo.apply(model, Edit.edit(Insert("3")));
  let after = Web.Page.Update.get_editor(changed.current);
  let z = after.editor.state.zipper;
  let syntax =
    CachedSyntax.calculate(
      ~show_implicit_quantifiers=false,
      z,
      Id.Map.empty,
      Id.Map.empty,
      CachedSyntax.mark_old(before.editor.syntax),
    );
  let after = {
    ...after,
    editor: {
      ...after.editor,
      syntax,
    },
  };
  require(
    "edited the middle line",
    String.is_substring(Test_Undo.text_of(changed), ~substring="23"),
  );
  let gutter = model =>
    Web.LineNumbers.View.view(model, false, true) |> List.hd_exn;
  let initial = gutter(before);
  require(
    "same numbering gives the same gutter",
    phys_equal(initial, gutter(after)),
  );
};

let recolour = () => {
  let s = CachedSyntax.init(AtOnce.zipper("let x = 0 in\n1 +\nx"));
  let id = Test_HighlightProjector.tile("1", s.segment) |> Option.value_exn;
  let node = () => List.find_exn(draw_code(s, s.measured), ~f=span);
  let saved = node();
  require("one cached span", phys_equal(saved, node()));
  pictures("sort from the caller", s, [false, true, false], (use, m) =>
    draw_code(
      ~refine_sort=(k, sort) => use && Id.equal(k, id) ? Sort.Pat : sort,
      s,
      m,
    )
  );
  pictures("unparsed buffer", s, [[], [id], []], (buffer_ids, m) =>
    draw_code(~buffer_ids, s, m)
  );
  let settings = Web.Settings.Model.init;
  pictures("whitespace", s, [true, false, true], (secondary_icons, m) =>
    draw_code(
      ~settings={
        ...settings,
        secondary_icons,
      },
      s,
      m,
    )
  );
};

let separator = () => {
  let s =
    CachedSyntax.init(
      AtOnce.zipper("module A = {\n  let a = 1;\n  let b = 2\n} in\nA.b"),
    );
  let id = Test_HighlightProjector.tile(";", s.segment) |> Option.value_exn;
  let old = Id.Map.find_exn(s.term_data, id);
  let changed =
    Id.Map.set(
      s.term_data,
      ~key=id,
      ~data={
        ...old,
        sort: Pat,
      },
    );
  pictures(
    "separator sort", s, [s.term_data, changed, s.term_data], (term_data, m) =>
    draw_code(
      {
        ...s,
        term_data,
      },
      m,
    )
  );
};

let suggestion = () => {
  let s =
    CachedSyntax.init(AtOnce.zipper("let a = 1 in\nlet b = 2 in\na + b"));
  let items = List.group(s.segment, ~break=(p, _) => Segment.ends_item(p));
  Alcotest.(check(int, "three items", 3, List.length(items)));
  pictures(
    "suggestion range",
    s,
    [3, 2, 1, 2, 3, 0, 3],
    (n, m) => {
      let buffer_ids = Segment.ids(List.concat(List.take(items, n)));
      draw_code(~buffer_ids, s, m);
    },
  );
};

/* Force a complete line between two real breaks so these settings
   reach the cache even for a one-line term. */
let on_line = seg =>
  CachedSyntax.init(
    Zipper.unzip(
      [Piece.mk_secondary(Id.mk(), "\n"), ...seg]
      @ [Piece.mk_secondary(Id.mk(), "\n")],
    ),
  );

let refinement = () => {
  let root = Sort.Drv(Exp);
  let z = Order.typed_zipper(~root, "[] |- A /\\ B") |> Option.value_exn;
  let s = on_line(MakeTerm.semantic_source(z));
  let info =
    Test_Statics_Prelude.statics(MakeTerm.from_zip_for_sem(z, ~root).term);
  pictures(
    "refined judgement", s, [Id.Map.empty, info, Id.Map.empty], (info_map, m) =>
    draw_code(
      ~refine_sort=
        (id, out) =>
          Language.Info.refine_sort_from_mold(~info_map, ~id, out),
      s,
      m,
    )
  );
};

let quantifiers = () => {
  let s =
    AtOnce.zipper("let id : poly a -> a -> a = fun x -> x in id")
    |> MakeTerm.semantic_source
    |> Zipper.MapPiece.of_segment(
         fun
         | Tile({ form: Compound(Poly), _ } as t) => [
             Tile({
               ...t,
               id: Id.mk_implicit(),
             }),
           ]
         /* Only the quantifier should acquire an implicit id. */
         | p => [p],
       )
    |> on_line;
  require(
    "implicit tile",
    List.exists(Segment.ids(s.segment), ~f=Id.is_implicit),
  );
  let settings = Web.Settings.Model.init;
  pictures(
    "implicit quantifier",
    s,
    [true, false, true],
    (show_implicit_quantifiers, m) =>
    draw_code(
      ~settings={
        ...settings,
        core: {
          ...settings.core,
          show_implicit_quantifiers,
        },
      },
      s,
      m,
    )
  );
};

/* A mark shared between frames cannot carry a previous caller's
   attributes. Its class, font and position are part of the drawing. */
let marks = () => {
  let z = Test_Memo.parse_zipper("let x = 0 in\n1 +\nx");
  let s = CachedSyntax.init(z);
  let tile =
    Test_Editing.find_tiles_by_label(["1"], s.segment) |> List.hd_exn;
  let fresh = {
    ...s,
    measured: Measured.of_segment(s.segment, s.shape_map, s.refractor_rows),
  };
  /* A single sign can be the whole term or have an arm on either side. */
  let count = tile =>
    List.length(
      Web.Arms.term(~syntax=s, ~font_metrics=Web.FontMetrics.init, tile),
    );
  let plus =
    Test_Editing.find_tiles_by_label(["+"], s.segment) |> List.hd_exn;
  Alcotest.(
    check(int, "one shard and no paths", 1, count(tile));
    check(int, "one shard and both paths", 3, count(plus))
  );
  let mark =
      (~attr=?, ~refine_sort=?, ~font_metrics=Web.FontMetrics.init, syntax) =>
    Web.Arms.term(~syntax, ~attr?, ~refine_sort?, ~font_metrics, tile)
    |> List.hd_exn;
  let first = mark(s);
  Alcotest.(
    check(bool, "reused the mark", true, phys_equal(first, mark(s)))
  );
  let compare = (claim, draw) => {
    let actual = H.unsafe_convert_exn(draw(s));
    require(
      claim ++ " visibly changed the mark",
      !Poly.equal(actual, H.unsafe_convert_exn(first)),
    );
    require(claim, Poly.equal(actual, H.unsafe_convert_exn(draw(fresh))));
  };
  compare("font size", s =>
    mark(
      ~font_metrics={
        ...Web.FontMetrics.init,
        col_width: 21.0,
      },
      s,
    )
  );
  compare("sort", s => mark(~refine_sort=(_, _) => Sort.Pat, s));
  compare("custom attribute", s =>
    mark(
      ~attr=[Virtual_dom.Vdom.Attr.create("data-test", "only this mark")],
      s,
    )
  );
};

/* Swapping two equally wide tokens leaves every width and every line
   length unchanged. Their ids must resolve on their new lines. */
let exchange = () => {
  let word = () => List.hd_exn(Test_Memo.parse_segment("1"));
  let a = word();
  let b = word();
  let gap = () => Piece.mk_secondary(Id.mk(), " ");
  let newline = () => Piece.mk_secondary(Id.mk(), "\n");
  let prefix = newline();
  let (s, t) = (gap(), gap());
  let (first, last) = (newline(), newline());
  let stay = newline();
  Alcotest.(
    check(bool, "different ids", false, Id.equal(Piece.id(a), Piece.id(b)))
  );
  let lines = (a, b) => [prefix, stay, s, a, first, t, b, last];
  let before = lines(a, b);
  let after = lines(b, a);
  let previous =
    Measured.of_program_segment(before, Id.Map.empty, Id.Map.empty);
  let m =
    Measured.of_program_segment(~previous, after, Id.Map.empty, Id.Map.empty);
  check(Segment.ids(before), after, Id.Map.empty, Id.Map.empty, m);
  /* The same id on different lines has no single owner. Test the
     initial index and an update with one surviving line. */
  let shared = (~previous=?, seg) => {
    let m =
      Measured.of_program_segment(
        ~previous?,
        seg,
        Id.Map.empty,
        Id.Map.empty,
      );
    check(Segment.ids(before), seg, Id.Map.empty, Id.Map.empty, m);
  };
  shared(lines(a, a));
  shared(~previous, lines(b, b));
  /* The first and last rows have no saved line. An id there can
     still belong to a line in the middle, even one we retained. */
  shared([a, b, prefix, b, last]);
  shared(~previous, before @ [a]);
};

/* A mark can reach its two ends in the opposite order to the
   measured columns. It must still have a nonnegative width. */
let reversed = () => {
  let s = CachedSyntax.init(Test_Memo.parse_zipper("1 + 2"));
  let marks =
    Web.Highlight.of_segment(
      ~measured=s.measured,
      ~shape_map=s.shape_map,
      ~font_metrics=Web.FontMetrics.init,
      ~shape_init=None,
      ~clss=[],
      List.rev(s.segment),
    );
  require("one reversed mark", List.length(marks) == 1);
  ignore(visible(H.unsafe_convert_exn(List.hd_exn(marks))));
};

/* When an opening bracket wraps part of a delimiter, every frame
   agrees with a fresh reading and drawing, even before types catch up. */
let wrap = ((text, col, left, bracket)) => {
  let z = Test_Memo.parse_zipper(text);
  let statics = EditorWork.statics(~is_dynamic_term=false, z);
  let step = (model, action) => {
    let next = Edit.history_step(model, Edit.edit(action));
    frame(next, statics);
    next;
  };
  let at = Util.Point.mk(~row=0, ~col);
  let start = step(DrawingWork.from_zipper(z), Move(Point(at, None)));
  let selected =
    List.fold(
      List.init(left, ~f=_ => Action.Select(Resize(Local(Left, ByChar)))),
      ~init=start,
      ~f=step,
    );
  let zipper = (m: Web.History.Model.t) =>
    Web.Page.Update.get_editor(m.current).editor.state.zipper;
  let before = zipper(selected);
  let expected = String.slice(text, col - left, col);
  require(
    "selected " ++ expected ++ ", got " ++ Order.selected(before),
    String.equal(Order.selected(before), expected),
  );
  let wrapped = step(selected, Insert(bracket));
  let after = zipper(wrapped);
  Order.check_selection(before, Insert(bracket), after);
  let openings = m =>
    String.count(Edit.history_source(m), ~f=Char.equal(bracket.[0]));
  require(
    "inserted the bracket",
    openings(wrapped) == openings(selected) + 1,
  );
  frame(wrapped, EditorWork.statics(~is_dynamic_term=false, after));
  true;
};

let partial = {
  open QCheck.Gen;
  let keywords =
    Order.forms(E)
    |> List.filter_map(~f=form =>
         switch (String.lsplit2(form, ~on=' ')) {
         | Some((word, _))
             when
               String.length(word) > 1
               && String.for_all(word, ~f=Char.is_alpha) =>
           Some((form, String.length(word) + 1))
         | _ => None
         }
       );
  let* (form, col) = oneof_list(keywords);
  let+ tree = Order.gen_tree(~forms=_ => [form], E, 1)
  and+ left = int_range(2, col - 1)
  and+ bracket = oneof_list(["(", "[", "{"]);
  (Order.text_of(tree), col, left, bracket);
};

let wrapped_delimiters =
  QuickAndSlow.law(
    ~quick=1,
    ~count=50,
    "wrap a selection starting inside the first keyword",
    QCheck.make(partial, ~print=((text, col, left, bracket)) =>
      Printf.sprintf(
        "%S at %d shift-left %d type %s",
        text,
        col,
        left,
        bracket,
      )
    ),
    wrap,
  );

/* Reuse the actual pieces on either side of a change of context,
   including when that earlier context comes back. */
let back_and_forth = (~root, first, next) => {
  let read = (old, z) => Some(refresh(~root, old, z));
  ignore(List.fold([first, next, first], ~init=None, ~f=read));
};

let pieces = (root, text) =>
  Order.typed_zipper(~root, text)
  |> Option.value_exn
  |> MakeTerm.semantic_source;

let first_member = () => {
  let both = pieces(Mod, "let a = 1; let b = 2)");
  let (_, tail) = List.split_while(both, ~f=p => !Piece.is_semi(p));
  let last = List.tl_exn(tail);
  require(
    "one member left",
    String.equal(String.strip(Order.print(last)), "let b = 2)"),
  );
  back_and_forth(~root=Mod, Zipper.unzip(both), Zipper.unzip(last));
};

let broken_body = () => {
  let seg = pieces(Mod, "module M = { : }");
  let prefix =
    pieces(Mod, "let x = 1; 2")
    |> List.group(~break=(p, _) => Segment.ends_item(p))
    |> List.hd_exn;
  let more =
    Zipper.MapPiece.of_segment(
      fun
      | Tile({ form: Compound(ModBody), children: [body], _ } as t) => [
          Tile({
            ...t,
            children: [prefix @ body],
          }),
        ]
      /* Insert the sibling inside the braces. Preserve the outer pieces. */
      | p => [p],
      seg,
    );
  require(
    "new sibling in the body",
    String.is_substring(Order.print(more), ~substring="let x = 1;"),
  );
  back_and_forth(~root=Mod, Zipper.unzip(seg), Zipper.unzip(more));
};

/* An unchanged last line becomes an internal line. Check the
   trailing empty row and the text node that keeps it visible. */
let last_row = () => {
  let z = AtOnce.zipper_at(~root=Mod, "let a = 1;\nlet b = 2");
  let s = CachedSyntax.init(z);
  let (prefix, rest) =
    List.split_while(s.segment, ~f=p => !Piece.is_linebreak(p));
  let first = prefix @ [List.hd_exn(rest)];
  /* A displayed fragment ending in a semicolon has no operand hole.
     Only the editor loader would add it. Keep the fragment as is. */
  let show = (previous, segment) => {
    let draw =
      draw_code({
        ...s,
        segment,
      });
    let m =
      Measured.of_program_segment(
        ~previous,
        segment,
        s.shape_map,
        s.refractor_rows,
      );
    let cold = Measured.of_segment(segment, s.shape_map, s.refractor_rows);
    check(Segment.ids(s.segment), segment, s.shape_map, s.refractor_rows, m);
    let actual = flatten(draw(m));
    require("last row", Poly.equal(actual, flatten(draw(cold))));
    require(
      "terminal line box",
      Poly.equal(List.last(actual), Some(H.Text("\xe2\x80\x8b"))),
    );
    m;
  };
  ignore(List.fold([first, s.segment, first], ~init=s.measured, ~f=show));
  back_and_forth(~root=Mod, Edit.loaded(~root=Mod, "let a = 1;\n"), z);
};

let source = () => {
  let z = AtOnce.zipper("1");
  let hint = [Piece.mk_secondary(Id.mk(), "#x#")];
  let unparsed = {
    ...z,
    selection: Selection.mk_buffer(Unparsed, hint),
  };
  let selected = {
    ...z,
    selection: Selection.mk(hint),
  };
  require(
    "the unparsed suggestion stays out of the reading",
    Poly.equal(
      MakeTerm.semantic_source(unparsed),
      MakeTerm.semantic_source(z),
    ),
  );
  require(
    "the selection belongs to the reading",
    !
      Poly.equal(
        MakeTerm.semantic_source(selected),
        MakeTerm.semantic_source(z),
      ),
  );
  back_and_forth(~root=Exp, unparsed, selected);
  back_and_forth(~root=Exp, z, AtOnce.zipper("2"));
};

let member_projectors = () => {
  let pair = "^^slider(1); ^^fold(2)";
  List.iter(
    [
      (Sort.Mod, pair, 2),
      (Exp, "module M = { " ++ pair ++ " } in M", 2),
      (Mod, pair ++ "; ^^slider(3); ^^slider(4)", 4),
    ],
    ~f=((root, text, n)) => {
      let s = refresh(~root, None, AtOnce.zipper_at(~root, text));
      Alcotest.(
        check(int, "several projectors", n, List.length(s.projector_list))
      );
    },
  );
};

let member_lines = () =>
  List.iter(
    [Sort.Exp, Mod],
    ~f=root => {
      let close = Sort.equal(root, Mod) ? "};\nM.a" : "} in\nM.a";
      let text =
        "module M = {\n  let a = 1;\n  #note#\n\n  let d = 4 in\n  a + d\n"
        ++ close;
      ignore(refresh(~root, None, AtOnce.zipper_at(~root, text)));
    },
  );

let different_root = () => {
  List.iter(
    ["1; 2", "x", "f(1\nlet y=2"],
    ~f=text => {
      let z = AtOnce.zipper(text);
      let read = (old, root) => Some(refresh(~root, old, z));
      ignore(List.fold([Sort.Exp, Mod, Exp], ~init=None, ~f=read));
    },
  );
};

/* Wrapping just the equals puts the shards of one let on different
   levels. Check both readings and the drawing at every selection. */
let wrapped_middle = () => {
  let z = AtOnce.zipper("let x = 1 in 2");
  let (after, _) =
    follow(
      ~root=Exp,
      z,
      [
        Move(Point(Util.Point.mk(~row=0, ~col=9), None)),
        Select(Resize(Line(Left))),
        Select(Resize(Local(Right, ByToken))),
        Insert("["),
      ],
    );
  Alcotest.(
    check(
      string,
      "wrapped equals",
      "let[ x = 1] in 2",
      Order.print(MakeTerm.semantic_source(after)),
    )
  );
};

/* A line is a sequence of whole pieces. The same id cannot stand
   for another form, sort, set of shards, shard position or child. */
let changed_shards = () => {
  let t =
    Test_Editing.find_tiles_by_label(
      ["(", ")"],
      Zipper.zip(AtOnce.zipper("(1)")),
    )
    |> List.hd_exn;
  let newline = () => Piece.mk_secondary(Id.mk(), "\n");
  let end_ = newline();
  let row = x => [Piece.Tile(x), end_];
  let old =
    Measured.of_program_segment(
      [newline(), ...row(t)],
      Id.Map.empty,
      Id.Map.empty,
    );
  let matches = x => Option.is_some(Measured.line_at(row(x), old));
  require(
    "an equal copy",
    matches({
      ...t,
      shards: [0, 1],
    }),
  );
  List.iter(
    [
      (
        "form",
        {
          ...t,
          form: Compound(ModBody),
        },
      ),
      (
        "sort",
        {
          ...t,
          sort: Typ,
        },
      ),
      (
        "opener",
        {
          ...t,
          shards: [0],
          children: [],
        },
      ),
      (
        "closer",
        {
          ...t,
          shards: [1],
          children: [],
        },
      ),
      (
        "id",
        {
          ...t,
          id: Id.mk(),
        },
      ),
      ("children", Tile.map_children(s => fst(Segment.IDs.replace(s)), t)),
    ],
    ~f=((why, changed)) =>
    require("miss on changed " ++ why, !matches(changed))
  );
};

let chunks = (s: CachedSyntax.t) =>
  List.filter(draw_code(s, s.measured), ~f=span);

let redraw = (before, after) => {
  let redraws =
    List.fold2_exn(before, after, ~init=0, ~f=(n, a, b) =>
      phys_equal(a, b) ? n : n + 1
    );
  Alcotest.(check(int, "one chunk redrawn", 1, redraws));
};

/* Change a member without changing its id. Check the results against
   the whole pass before counting the items read and lines redrawn. */
let change_member = (~root, source, ~lines, ()) => {
  let read = Test_CompletionItems.observed(~sort=root);
  let initial = refresh(~root, None, AtOnce.zipper_at(~root, source));
  ignore(read(initial.segment));
  let nodes = chunks(initial);
  Alcotest.(
    check(int, "lines between real breaks", lines, List.length(nodes))
  );
  let step = ((needle, old: CachedSyntax.t, nodes), value) => {
    let seg = DefinitionExamples.replace(old.segment, needle, value);
    let next = refresh(~root, Some(old), Zipper.unzip(seg));
    let changed = chunks(next);
    let items = read(seg);
    /* A nested member belongs to both a brace body and a module binding. */
    Alcotest.(
      check(
        int,
        "member and its enclosing levels",
        Sort.equal(root, Exp) ? 3 : 1,
        List.length(items),
      )
    );
    List.iter(items, ~f=item =>
      require(
        "only read the changed member or one of its ancestors",
        List.length(Test_Editing.find_tiles_by_label([value], item)) == 1,
      )
    );
    if (lines > 0) {
      redraw(nodes, changed);
    };
    require(
      "the displayed parse is shared",
      phys_equal(next.terms, MakeTerm.go(seg).terms),
    );
    (value, next, changed);
  };
  ignore(
    List.fold(
      ["220", "221", "222", "223"],
      ~init=("22", initial, nodes),
      ~f=step,
    ),
  );
};

let member_changes = {
  open Alcotest;
  let file = "let a = 11;\nlet b = 22;\nlet c = 33";
  let inline = "let a = 11; let b = 22; let c = 33";
  [
    test_case("a changed shard under the same id", `Quick, changed_shards),
    test_case(
      "edit a definition in a module",
      `Quick,
      change_member(
        ~root=Exp,
        "module A = {\n  let a = 11;\n  let b = 22;\n  let c = 33\n} in\nmodule B = {\n  let d = 44;\n  let e = 55\n} in\nA.b",
        ~lines=5,
      ),
    ),
    test_case(
      "edit the middle member of a file",
      `Quick,
      change_member(~root=Mod, file, ~lines=1),
    ),
    test_case(
      "keep both neighbouring lines",
      `Quick,
      change_member(
        ~root=Mod,
        "let first = 0;\n" ++ file ++ ";\nlet last = 4",
        ~lines=3,
      ),
    ),
    test_case(
      "keep both neighbours in one line",
      `Quick,
      change_member(~root=Mod, inline, ~lines=0),
    ),
    test_case(
      "keep both neighbours in one module",
      `Quick,
      change_member(
        ~root=Exp,
        "module M = { " ++ inline ++ " } in M.b",
        ~lines=0,
      ),
    ),
  ];
};

let changes_of_context = {
  open Alcotest;
  let broken = (root, text) =>
    test_case("a broken item in " ++ text, `Quick, () =>
      ignore(refresh(~root, None, Zipper.unzip(pieces(root, text))))
    );
  [
    test_case("a member becomes first", `Quick, first_member),
    test_case("a module body absorbs a lone colon", `Quick, broken_body),
    test_case("an unchanged last line", `Quick, last_row),
    test_case("the zipper for the semantic source", `Quick, source),
    test_case("projectors in different members", `Quick, member_projectors),
    test_case("a comment above a member's let chain", `Quick, member_lines),
    test_case("new root, same pieces", `Quick, different_root),
    test_case("a wrapped equals inside a let", `Quick, wrapped_middle),
    broken(Exp, "1; x = 2"),
    broken(Mod, "let a 1"),
  ];
};

let tests = (
  "DrawingLaw",
  [
    Alcotest.test_case("brace over part or all of let", `Quick, () =>
      List.iter([2, 4], ~f=n => ignore(wrap(("let y = 1 in y", 4, n, "{"))))
    ),
    Alcotest.test_case("one mark with its ends reversed", `Quick, reversed),
    Alcotest.test_case("two ids exchange lines", `Quick, exchange),
    Alcotest.test_case("a mark belongs to this frame", `Quick, marks),
    Alcotest.test_case("same numbering after a key", `Quick, same_gutter),
    Alcotest.test_case("the same line can change colour", `Quick, recolour),
    Alcotest.test_case("a nested separator changes sort", `Quick, separator),
    Alcotest.test_case(
      "a suggestion shrinks and grows back",
      `Quick,
      suggestion,
    ),
    Alcotest.test_case(
      "statics refines the colour of a judgement",
      `Quick,
      refinement,
    ),
    Alcotest.test_case(
      "the implicit poly setting changes",
      `Quick,
      quantifiers,
    ),
    Alcotest.test_case("a shifted line is measured once", `Quick, shifted),
    Alcotest.test_case(
      "folds and probe rows invalidate their own lines",
      `Quick,
      reshaped,
    ),
  ]
  @ changes_of_context
  @ member_changes
  @ law
  @ pages
  @ bursts
  @ wrapped_delimiters,
);
