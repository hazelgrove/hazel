open Haz3lcore;
open Test_ItemCompletionLaw;
open DefinitionExamples;
module Draw = Test_DrawingLaw;
module Fuzz = Test_RoundtripFuzz;

/* Retain the final blank line and put the caret after the program. */
let loaded_at_end = (~root, text) => {
  let z =
    PersistentZipper.parse_text(~root, ~source="item edits", text ++ "\n")
    |> Option.value_exn;
  {
    ...Zipper.unzip(Zipper.zip(z)),
    refractors: z.refractors,
  };
};

let small_programs = (name, programs, load) =>
  Alcotest.test_case(name, `Quick, () =>
    QuickAndSlow.share(~quick=2, ~key=name, programs)
    |> List.iter(~f=((_, text)) =>
         ignore(Draw.refresh(~root=Exp, None, load(text)))
       )
  );

/* A changed operator can keep its id and shift by one or two spaces. */
let operators = ((at_module, op, n)) => {
  let root = at_module ? Sort.Mod : Exp;
  let load = AtOnce.zipper_at(~root);
  let z = load("1 + 2 * 3");
  let t =
    Test_Editing.find_tiles_by_label(
      [op],
      Zipper.zip(load("1 " ++ op ++ " 2")),
    )
    |> List.hd_exn;
  let before = Draw.refresh(~root, None, z);
  let next =
    Zipper.MapPiece.of_segment(
      fun
      | Tile(old) when Tile.has_label(old, ["+"]) =>
        List.init(n, ~f=_ => Piece.Secondary(Secondary.mk_space(Id.mk())))
        @ [
          Tile({
            ...t,
            id: old.id,
          }),
        ]
      | p => [p],
      before.segment,
    );
  let spaces = String.make(n, ' ');
  require(
    "made the chosen change",
    String.equal(Order.print(next), "1 " ++ spaces ++ op ++ " 2 * 3"),
  );
  ignore(Draw.refresh(~root, Some(before), Zipper.unzip(next)));
  true;
};

let grouping =
  QuickAndSlow.law(
    ~quick=2,
    ~count=90,
    "changed operators and shifted whitespace keep the whole grouping",
    QCheck.(
      triple(
        bool,
        oneof_list(~print=Print.string, ["+", "*", "-", "==", "++", "<"]),
        int_bound(2),
      )
    ),
    operators,
  );

/* Add edits of member boundaries, comments and projector literals to
   the ordinary edits, probes, selections and both kinds of deletion. */
let item_edits = (~root) => {
  let programs = item_programs(~root);
  let draw =
    QCheck.Gen.(
      oneof_weighted([
        (
          1,
          map(c => [Action.Insert(c)], oneof_list(["{", "}", ";", "#"])),
        ),
        (
          1,
          map(
            s => [Action.Paste(s)],
            oneof_list([
              "1 + 2",
              "let y = 2 in\ny",
              "#note#\n\n",
              "^^slider(42)",
            ]),
          ),
        ),
        (18, EditorKeys.burst),
      ])
    );
  let actions = ((start, left, keys)) => (programs[start], left, keys);
  let show = case => {
    let (text, left, edits) = actions(case);
    Printf.sprintf(
      "%S, %d tokens left, %s",
      text,
      left,
      String.concat(~sep=", ", List.map(edits, ~f=Action.show)),
    );
  };
  let small =
    QCheck.(
      triple(
        int_bound(5),
        int_bound(4),
        EditorKeys.walk(~min=1, ~max=2, draw),
      )
    );
  (
    QCheck.set_print(show, small),
    QCheck.set_print(
      show,
      Fuzz.edits_of(~edits=EditorKeys.walk(~min=1, ~max=8, draw), programs),
    ),
    actions,
  );
};

/* At every edit, even a refused one, compare the semantic and
   displayed programs, all their records, the layout and the picture. */
let after_edits = (~root) => {
  let changed = QuickAndSlow.aim(~minimum=100, "edits changing text");
  let (cases, slow_cases, actions) = item_edits(~root);
  let holds = case => {
    let (text, left, edits) = actions(case);
    let z = loaded_at_end(~root, text);
    let at =
      Fn.apply_n_times(
        ~n=left,
        z => perform(~root, z, Move(Local(Left, ByToken))),
        z,
      );
    let step = (state, a) => {
      let (_, s) as next = Draw.step(~root, state, a);
      if (!
            String.equal(
              Order.print(snd(state).segment),
              Order.print(s.segment),
            )) {
        QuickAndSlow.reach(changed);
      };
      next;
    };
    ignore(List.fold(edits, ~init=Draw.follow(~root, at, []), ~f=step));
    true;
  };
  QuickAndSlow.law(
    ~quick=1,
    ~count=250,
    ~parts=12,
    ~slow_cases,
    ~aims=[changed],
    "each edited item agrees with a whole read and drawing at "
    ++ Sort.show(root),
    cases,
    holds,
  );
};

/* A stray closer can take the preceding members into its operand.
   Preserve each earlier pattern through this edit and the next two digits. */
let stray = (~root, example, closer) => {
  let (text, move, keys) = stray_closer(~root, ~closer, example);
  let z = loaded_at_end(~root, text);
  let initial = Draw.follow(~root, z, [move]);
  let (before, _, _, _) = example;
  let anchors =
    List.init(before + 1, ~f=i =>
      Test_Editing.find_tiles_by_label(
        ["v" ++ Int.to_string(i)],
        snd(initial).segment,
      )
      |> List.hd_exn
    );
  let step = (state, key) => {
    let (_, s) as next = Draw.step(~root, state, key);
    require(
      "inserted " ++ Action.show(key),
      !
        String.equal(
          Order.print(s.segment),
          Order.print(snd(state).segment),
        ),
    );
    List.iter(anchors, ~f=(t: Tile.t) =>
      require(
        "kept each earlier pattern",
        phys_equal(
          Id.Map.find_exn(snd(initial).terms, t.id),
          Id.Map.find_exn(s.terms, t.id),
        ),
      )
    );
    next;
  };
  ignore(List.fold(keys, ~init=initial, ~f=step));
};

let strays = (~root) => {
  let cases = n =>
    QCheck.(quad(int_bound(n), int_bound(n), int_bound(8), bool));
  let closers =
    QuickAndSlow.share(~quick=1, ~key=Sort.show(root), [")", "]", "}"]);
  QuickAndSlow.law(
    ~quick=1,
    ~count=30,
    ~slow_cases=cases(3),
    "a stray closer keeps earlier operands at " ++ Sort.show(root),
    cases(0),
    example => {
      List.iter(closers, ~f=stray(~root, example));
      true;
    },
  );
};

/* Check the syntax actually installed on the page. Recalculating it
   before checking would hide a stale selection or resized projector. */
let current = (m: Web.History.Model.t) =>
  Web.Page.Update.get_editor(m.current);

let check_page = (m: Web.History.Model.t) => {
  let { editor, statics, dynamics, _ }: Web.CodeWithStatics.Model.t =
    current(m);
  let s = editor.syntax;
  let z = editor.state.zipper;
  let globals = m.current.globals;
  let fresh =
    CachedSyntax.mk(
      ~show_implicit_quantifiers=
        globals.settings.core.show_implicit_quantifiers,
      ~info_map=statics.info_map,
      ~dyn_map=dynamics,
      ~elaborated=Some(statics.elaborated),
      z,
    );
  require(
    "projector shapes",
    Id.Map.equal(Poly.equal, fresh.shape_map, s.shape_map),
  );
  require(
    "display rows",
    Id.Map.equal(Int.equal, fresh.refractor_rows, s.refractor_rows),
  );
  after_key(~root=editor.root, z);
  let whole = Draw.whole_for([], s);
  require(
    "installed picture",
    Draw.same_picture(~globals, ~statics, editor, s, whole),
  );
  m;
};

module History = Test_Undo;
module Debounce = Web.CodeWithStatics.StaticsDebounce;

let calculate = (~now, ~is_edited, model) => {
  Debounce.force_on_next := now;
  Web.History.Update.calculate(
    ~schedule_action=_ => (),
    ~is_edited,
    ~dynamics=false,
    model,
  )
  |> check_page;
};

let apply = (~now=false, model, action) => {
  let updated = History.update(model, action);
  calculate(~now, ~is_edited=updated.is_edit, updated.model);
};

let restored = (before, changed) => {
  let pieces = m => current(m).editor.syntax.segment;
  let back = apply(changed, History.undo);
  require("undo restores ids", Poly.equal(pieces(before), pieces(back)));
  let again = apply(back, History.redo);
  require("redo restores ids", Poly.equal(pieces(changed), pieces(again)));
  again;
};

let with_debounce = run => {
  let saved = Debounce.force_on_next^;
  let timer = Debounce.timer_id^;
  let committed = Util.AgentPulse.projector_commit^;
  Debounce.timer_id := None;
  Exn.protect(
    ~f=run,
    ~finally=() => {
      Debounce.force_on_next := true;
      ignore(Debounce.consume(~is_edited=false, ~schedule_refresh=() => ()));
      Debounce.timer_id := timer;
      Debounce.force_on_next := saved;
      Util.AgentPulse.projector_commit := committed;
    },
  );
};

/* Undo and redo a paste before and after its type check, then type
   into a binding and repeat. Every frame agrees with a whole drawing. */
let delayed = ((text, n)) =>
  with_debounce(() => {
    let head = "let x = " ++ Int.to_string(n);
    let initial = apply(~now=true, History.mk_model(), edit(Paste("0")));
    let start = apply(initial, edit(Select(All)));
    let before = current(start).statics.info_map;
    let pending = apply(start, edit(Paste(head ++ " in\n" ++ text)));
    require(
      "statics pending",
      phys_equal(before, current(pending).statics.info_map),
    );
    require(
      "paste changed the code",
      !String.equal(History.text_of(start), History.text_of(pending)),
    );
    let refresh = calculate(~now=true, ~is_edited=false);
    let ready = restored(start, pending) |> refresh;
    require(
      "late statics arrived",
      !phys_equal(before, current(ready).statics.info_map),
    );
    ignore(restored(start, ready));
    let at =
      apply(
        ready,
        edit(
          Move(
            Point(Util.Point.mk(~row=0, ~col=String.length(head)), None),
          ),
        ),
      );
    let typed = apply(at, edit(Insert("7")));
    require(
      "edited the pasted definition",
      String.is_prefix(History.text_of(typed), ~prefix=head ++ "7"),
    );
    ignore(restored(at, typed) |> refresh);
    true;
  });

let history = {
  let slide = name =>
    lazy({
      let path = "hazel-programs/docs/b2t2/table-api-" ++ name ++ ".hz";
      In_channel.read_all(
        Stdlib.Sys.file_exists(path) ? path : Filename.concat("..", path),
      );
    });
  let full =
    List.map(Array.to_list(item_programs(~root=Exp)), ~f=s => lazy(s))
    @ [slide("properties-nrows"), slide("access-subcomponents-getrow")];
  let draws = texts =>
    QCheck.(
      pair(
        oneof_list(texts) |> map(Lazy.force) |> set_print(Print.string),
        int_bound(999),
      )
    );
  QuickAndSlow.law(
    ~quick=1,
    ~count=36,
    ~slow_cases=draws(full),
    "paste, undo and redo still agree when statics arrive late",
    draws([lazy("^^fold(42)")]),
    delayed,
  );
};

/* Projector and drawer sizes change while the entire segment stays put.
   Then the next calculation discards the old sizes. */
let discard = (z, old: CachedSyntax.t, shape_map, refractor_rows, id) => {
  let measured =
    Measured.of_program_segment(
      ~previous=old.measured,
      old.segment,
      shape_map,
      refractor_rows,
    );
  let stale = {
    ...old,
    measured,
    shape_map,
    refractor_rows,
    shape_info_map: Id.Map.singleton(id, Test_ProbeDrawer.statics),
  };
  let s =
    CachedSyntax.calculate(
      ~show_implicit_quantifiers=false,
      z,
      Id.Map.empty,
      Id.Map.empty,
      stale,
    );
  require(
    "refreshed shapes",
    Id.Map.equal(Poly.equal, old.shape_map, s.shape_map),
  );
  require(
    "refreshed drawers",
    Id.Map.equal(Int.equal, old.refractor_rows, s.refractor_rows),
  );
  Draw.check([], s.segment, s.shape_map, s.refractor_rows, s.measured);
};

/* Every displayed line agrees with a fresh rendering at the current
   font, suggestion range, heights and choice of whitespace icons. */
let redisplay = (s: CachedSyntax.t, shapes, rows) => {
  let measured =
    Measured.of_program_segment(
      ~previous=s.measured,
      s.segment,
      shapes,
      rows,
    );
  let s = {
    ...s,
    measured,
    shape_map: shapes,
    refractor_rows: rows,
  };
  let whole = Draw.whole_for([], s);
  (
    ~font_metrics=Web.FontMetrics.init,
    ~settings=Web.Settings.Model.init,
    ~buffer_ids=[],
    (),
  ) => {
    let draw = m =>
      Draw.draw_code(~settings, ~buffer_ids, ~font_metrics, s, m);
    let nodes = draw(measured);
    require("a saved row is displayed", List.exists(nodes, ~f=Draw.span));
    require(
      "whole visible text and colour",
      Poly.equal(Draw.flatten(nodes), Draw.flatten(draw(whole))),
    );
    s;
  };
};

let presentation = ((at_module, cols, n)) => {
  let root = at_module ? Sort.Mod : Exp;
  let text =
    "module M = {\n  let x = ^^slider(42);\n  #漢#\n\n  let y = ^^fold(1)\n}"
    ++ (at_module ? ";\nM.y" : " in\nM.y");
  let z = loaded_at_end(~root, text);
  let s = Draw.refresh(~root, None, z);
  let slider =
    List.find_exn(s.projector_list, ~f=id =>
      Poly.equal(Id.Map.find_exn(s.projectors, id).kind, Slider)
    );
  let outer = Piece.id(List.hd_exn(s.segment));
  let others = List.tl_exn(Segment.ids(s.segment));
  let inner = List.nth_exn(others, n mod List.length(others));
  let h = 1 + n mod 3;
  let rows = Id.Map.of_list([(outer, h), (inner, h + 1)]);
  let shape = vertical =>
    Id.Map.singleton(
      slider,
      ProjectorCore.Shape.{
        horizontal: cols + 1,
        vertical,
      },
    );
  let tab = shape(Tab(h));
  let block = shape(Block(h));
  discard(z, s, block, s.refractor_rows, slider);
  discard(z, s, s.shape_map, rows, slider);
  let empty = Id.Map.empty;
  let first = redisplay(s, empty, empty, ());
  let second = redisplay(first, tab, empty, ());
  let third = redisplay(second, block, empty, ());
  let draw = redisplay(third, block, rows);
  let font = Web.FontMetrics.init;
  let settings = Web.Settings.Model.init;
  ignore(draw());
  ignore(
    draw(
      ~font_metrics={
        ...font,
        col_width: font.col_width +. 2.0,
      },
      (),
    ),
  );
  ignore(draw(~buffer_ids=Segment.ids(s.segment), ()));
  ignore(draw(~buffer_ids=[outer], ()));
  ignore(draw());
  let icons =
    draw(
      ~settings={
        ...settings,
        secondary_icons: !settings.secondary_icons,
      },
      (),
    );
  ignore(redisplay(icons, empty, empty, ()));
  true;
};

let displays =
  QuickAndSlow.law(
    ~quick=1,
    ~count=80,
    "resizing displays and moving suggestions preserves the whole text and every position",
    QCheck.(triple(bool, int_bound(5), int_bound(300))),
    presentation,
  );

/* A drawer attached to the break itself adds height to the next row.
   Check both a fresh measurement and reuse after clearing the drawer. */
let at_break =
  Alcotest.test_case(
    "a newline carries its drawer into the next row",
    `Quick,
    () => {
      let line = () => Piece.Secondary(Secondary.mk_newline(Id.mk()));
      let middle = line();
      let seg = [line(), middle, line()];
      let empty = Id.Map.empty;
      let update = (previous, rows) => {
        let m = Measured.of_program_segment(~previous, seg, empty, rows);
        Draw.check([], seg, empty, rows, m);
        m;
      };
      let plain = Measured.of_segment(seg, empty, empty);
      let before = update(plain, empty);
      let shown = update(before, Id.Map.singleton(Piece.id(middle), 2));
      Alcotest.(check(int))(
        "drawer height",
        Measured.total_rows(plain) + 2,
        Measured.total_rows(shown),
      );
      ignore(update(shown, empty));
    },
  );

let tests = (
  "ItemDrawing",
  [
    small_programs("complete programs", edge_programs, AtOnce.zipper),
    small_programs("unfinished programs", incomplete_programs, text =>
      MarkerParse.of_text(~root=Exp, text) |> Option.value_exn
    ),
  ]
  @ history
  @ displays
  @ [at_break]
  @ grouping
  @ List.concat_map([Sort.Exp, Mod], ~f=root =>
      strays(~root) @ after_edits(~root)
    ),
);
