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
  Measured.Rows.equal(Poly.equal, m.rows, whole.rows)
  && List.equal(List.equal(same_piece), m.piece_rows, whole.piece_rows)
  && Poly.equal(Measured.line_numbers(m), Measured.line_numbers(whole));

/* Every source id, including the ones just deleted, gives the same
   span and the same individual shard positions. */
let same_places = (ids, m, whole) =>
  List.for_all(ids, ~f=id =>
    Poly.equal(
      Measured.find_opt_by_id(id, m),
      Measured.find_opt_by_id(id, whole),
    )
    && Bool.equal(
         Measured.has_id(id, m),
         Option.is_some(Measured.find_opt_by_id(id, whole)),
       )
    && Poly.equal(
         Measured.shards(id, m),
         TypingWork.from_scratch(() => Measured.shards(id, whole)),
       )
    && Poly.equal(Measured.secondary(id, m), Measured.secondary(id, whole))
    && Poly.equal(Measured.projector(id, m), Measured.projector(id, whole))
  );

let check = (prior, seg, shapes, drawers, m) => {
  let whole = Measured.of_segment(seg, shapes, drawers);
  require("row contents and line numbers", same_rows(m, whole));
  require(
    "positions and shards",
    same_places(Segment.ids(seg) @ prior, m, whole),
  );
};

module H = Virtual_dom_test_helpers.Node_helpers;

/* Both drawings use the same geometry. A negative extent invalidates
   an SVG even if the trees agree. */
let valid_box = box =>
  switch (String.split(~on=' ', box)) {
  | [_, _, width, height] =>
    Float.(of_string(width) >= 0.0 && of_string(height) >= 0.0)
  | _ => false
  };

/* A browser may lay out a run on its own only when it has no
   internal line break. H.inner_text would trim the last one. */
let rec one_row = (node: H.t) =>
  switch (node) {
  | Text(s) => !String.contains(s, '\n')
  | Element(e) => List.for_all(e.children, ~f=one_row)
  | Widget => true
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
    if (H.has_class(~cls="code-chunk", node)) {
      if (H.has_class(~cls="code-row", node)) {
        require("one_row", one_row(node));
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
  let fresh = Edit.check_display(~check=require, s, segment);
  let MakeTerm.{ term: _, terms, projectors, projector_list, term_data } = fresh;
  let draw = paint(~globals, ~statics, editor);
  Poly.equal(
    draw(s),
    TypingWork.from_scratch(() =>
      draw({
        ...s,
        segment,
        selection_ids,
        terms,
        term_data,
        projectors,
        projector_list,
        measured: whole,
      })
    ),
  );
};

let observations = QuickAndSlow.aim(~minimum=200, "states compared");
let observe = (~root, z, prior, s: CachedSyntax.t) => {
  check(prior, s.segment, s.shape_map, s.refractor_rows, s.measured);
  let editor = Editor.Model.mk(~root, z);
  let whole = Measured.of_segment(s.segment, s.shape_map, s.refractor_rows);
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

/* A key can leave an unfinished or unchanged program. Compare every prefix. */
let sequence = ((root, text, actions)) => {
  let z = String.is_empty(text) ? Zipper.init() : Edit.loaded(~root, text);
  ignore(
    List.fold(
      actions,
      ~init=(z, observe(~root, z, [], CachedSyntax.init(z))),
      ~f=((z, syntax), a) => {
        let next = Edit.perform(~root, ~syntax, z, a);
        let fresh =
          CachedSyntax.calculate(
            ~show_implicit_quantifiers=false,
            next,
            Id.Map.empty,
            Id.Map.empty,
            CachedSyntax.mark_old(syntax),
          );
        (next, observe(~root, next, Segment.ids(syntax.segment), fresh));
      },
    ),
  );
  true;
};

let edits = size =>
  QCheck.make(Order.gen_actions(~size), ~print=Edit.show_edit);
let law =
  QuickAndSlow.law(
    ~quick=3,
    ~count=150,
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
  /* A second view with the same first piece can stop early, or
     continue with completely different text after this newline. */
  let first = List.hd_exn(row);
  require(
    "no match for a fragment",
    Option.is_none(Measured.line_at([first], now)),
  );
  let suffix = Test_Memo.parse_segment("2");
  let (_, rest) = Measured.line_at(row @ suffix, now) |> Option.value_exn;
  require("the caller's suffix", phys_equal(suffix, rest));
  let id = Piece.id(first);
  let shards = map => Measured.shards(id, map) |> Option.value_exn;
  let original = shards(old);
  require(
    "same placement for both marks",
    phys_equal(original, shards(old)),
  );
  require("new placement after Enter", !Poly.equal(original, shards(now)));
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

/* Looking only as far as the first visible ancestor gives the same
   mark as inspecting every written ancestor, including inside a fold. */
let same_ancestors = (~info_map, measured, whole) =>
  Id.Map.for_alli(
    info_map,
    ~f=(~key as id, ~data as info) => {
      let parents = Language.Info.ancestors_of(info);
      let past_parent = id =>
        !Option.exists(List.hd(parents), ~f=Id.equal(id));
      let shown =
        List.find([id, ...parents], ~f=id =>
          Option.is_some(Measured.find_opt_by_id(id, whole))
        );
      Option.equal(
        Id.equal,
        Language.Info.parent_id_of(info),
        List.hd(parents),
      )
      && Option.equal(
           Id.equal,
           Language.Info.find_ancestor(~within=2, ~f=past_parent, info),
           List.find(List.take(parents, 2), ~f=past_parent),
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
  let whole = Measured.of_segment(s.segment, s.shape_map, s.refractor_rows);
  check(
    Segment.ids(editor.syntax.segment),
    s.segment,
    s.shape_map,
    s.refractor_rows,
    s.measured,
  );
  require(
    "immediate and nearest visible parents",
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
    /* A result can be displayed between the keystroke and redraw. */
    Edit.display_result();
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
    "whole drawing after selection, paste and undo in a folded submodule with a probe",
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

/* A new type check or a change of display settings can recolour the
   same syntax. Only a drawing with the same answers may be reused. */
let recolour = () => {
  let z = Test_Memo.parse_zipper("let x = 0 in\n1 +\n# a\n b #\n\"c\nd\"\nx");
  let s = CachedSyntax.init(z);
  let id = Test_HighlightProjector.tile("1", s.segment) |> Option.value_exn;
  let draw =
      (
        ~term_data=s.term_data,
        ~refine_sort=(_, x) => x,
        ~buffer_ids=[],
        ~settings=Web.Settings.Model.init,
        measured,
      ) =>
    Web.Code.view(
      ~refine_sort,
      ~settings,
      ~measured,
      ~buffer_ids,
      ~term_data,
      ~font_metrics=Web.FontMetrics.init,
      ~shape_map=s.shape_map,
      ~refractor_rows=s.refractor_rows,
      s.segment,
    );
  let find =
    List.find_exn(~f=n =>
      H.has_class(~cls="code-chunk", H.unsafe_convert_exn(n))
    );
  let old = find(draw(s.measured));
  let first = H.unsafe_convert_exn(old);
  require("line break outside the single row", one_row(first));
  require(
    "browser may lay out this row alone",
    H.has_class(~cls="code-row", first),
  );
  Alcotest.(
    check(
      bool,
      "one cached span",
      true,
      phys_equal(old, find(draw(s.measured))),
    )
  );
  let whole = Measured.of_segment(s.segment, s.shape_map, s.refractor_rows);
  let compare = (claim, render) => {
    let original = draw(s.measured);
    let now = render(s.measured);
    let flatten = List.concat_map(~f=n => visible(H.unsafe_convert_exn(n)));
    require(
      claim ++ " visibly changed the line",
      !Poly.equal(flatten(original), flatten(now)),
    );
    require(claim, Poly.equal(flatten(now), flatten(render(whole))));
  };
  compare("sort from the caller", m =>
    draw(~refine_sort=(k, sort) => Id.equal(k, id) ? Sort.Pat : sort, m)
  );
  /* Each answer can change without the other. A derivation sort
     stays consistent with the original expression. */
  compare("sort alone", m =>
    draw(
      ~refine_sort=(k, sort) => Id.equal(k, id) ? Sort.Drv(Pat) : sort,
      m,
    )
  );
  let data = Id.Map.find_exn(s.term_data, id);
  let term_data =
    Id.Map.set(
      s.term_data,
      ~key=id,
      ~data={
        ...data,
        sort: Pat,
      },
    );
  compare("consistency alone", m => draw(~term_data, m));
  compare("unparsed buffer", m => draw(~buffer_ids=[id], m));
  let settings = Web.Settings.Model.init;
  compare("whitespace", m =>
    draw(
      ~settings={
        ...settings,
        secondary_icons: !settings.secondary_icons,
      },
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
  let count = (~syntax=s, tile) =>
    List.length(
      Web.Arms.term(~syntax, ~font_metrics=Web.FontMetrics.init, tile),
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
  let missing = {
    ...s,
    term_data: Id.Map.remove(s.term_data, tile.id),
  };
  require("a removed term has no mark", count(~syntax=missing, tile) == 0);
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

/* A label's mark follows its projection only while the dot is visible.
   Reuse the list of marked ids through a new type check and a fold. */
let visibility = () => {
  let z = Test_Memo.parse_zipper("let t=(a=1) in t.c");
  let s = CachedSyntax.init(z);
  let info_map = EditorWork.statics(~is_dynamic_term=false, z).info_map;
  let tile =
    Test_Editing.find_tiles_by_label(["c"], s.segment) |> List.hd_exn;
  let ids = [tile.id];
  let require_sites = (info_map, measured, expected) => {
    let draw = () => ErrorSites.drawn(~info_map, ~measured, ids);
    let actual = draw();
    require(
      "sites match a fresh search",
      List.equal(Id.equal, actual, TypingWork.from_scratch(draw)),
    );
    require(
      "mark on the intended tile",
      List.equal(Id.equal, actual, expected),
    );
  };
  let dot =
    Test_Editing.find_tiles_by_label(["."], s.segment) |> List.hd_exn;
  require_sites(Id.Map.empty, s.measured, ids);
  require_sites(info_map, s.measured, [dot.id]);
  let show = measured => ErrorSites.drawn(~info_map, ~measured, ids);
  let fresh = Measured.of_segment(s.segment, s.shape_map, s.refractor_rows);
  require(
    "the same sites survive a fresh layout",
    phys_equal(show(s.measured), show(fresh)),
  );
  require_sites(
    info_map,
    Measured.of_segment([Tile(tile)], Id.Map.empty, Id.Map.empty),
    ids,
  );
  require_sites(info_map, s.measured, [dot.id]);
  require_sites(info_map, Measured.empty, []);
  require_sites(info_map, s.measured, [dot.id]);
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
  /* Use the two different shards of a pair. Repeating one shard
     would be a malformed tile, rejected even by the whole reader. */
  let pair =
    switch (List.hd_exn(Test_Memo.parse_segment("(1)"))) {
    | Piece.Tile(t) => t
    | _ => Alcotest.fail("expected parentheses")
    };
  let shard = i => Piece.Tile(Tile.shard_of(pair, i));
  let seg = lines(shard(0), shard(1));
  let shared = (~previous=?, prior) => {
    let m =
      Measured.of_program_segment(
        ~previous?,
        seg,
        Id.Map.empty,
        Id.Map.empty,
      );
    check(Segment.ids(prior), seg, Id.Map.empty, Id.Map.empty, m);
  };
  shared(before);
  let prior = lines(shard(0), b);
  let previous =
    Measured.of_program_segment(prior, Id.Map.empty, Id.Map.empty);
  shared(~previous, prior);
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

let tests = (
  "DrawingLaw",
  [
    Alcotest.test_case("brace over part or all of let", `Quick, () =>
      List.iter([2, 4], ~f=n => ignore(wrap(("let y = 1 in y", 4, n, "{"))))
    ),
    Alcotest.test_case("one mark with its ends reversed", `Quick, reversed),
    Alcotest.test_case(
      "a projection disappears before its label",
      `Quick,
      visibility,
    ),
    Alcotest.test_case("two ids exchange lines", `Quick, exchange),
    Alcotest.test_case("a mark belongs to this frame", `Quick, marks),
    Alcotest.test_case("the same line can change colour", `Quick, recolour),
    Alcotest.test_case("a shifted line is measured once", `Quick, shifted),
    Alcotest.test_case(
      "folds and probe rows invalidate their own lines",
      `Quick,
      reshaped,
    ),
  ]
  @ law
  @ pages
  @ wrapped_delimiters,
);
