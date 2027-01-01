/* A law for the connecting lines drawn by Web.Arms between two points on
 * different rows (issue 1889). */
open Alcotest;
open Util;
open Haz3lcore;

let shard_at = ((row, col)): Measured.Shards.shard => (
  0,
  Measured.{
    origin: Point.mk(~row, ~col),
    last: Point.mk(~row, ~col=col + 3),
  },
);

/* The points a connector passes through, relative to the first delimiter. */
let points = (path: SvgUtil.Path.t): list((float, float)) =>
  path
  |> List.fold_left(
       ~init=[],
       ~f=(points, cmd: SvgUtil.Path.cmd) => {
         let (x, y) = List.hd(points) |> Option.value(~default=(0., 0.));
         let next =
           switch (cmd) {
           | M(p) => (p.x, p.y)
           | H(h) => (h.x, y)
           | V(v) => (x, v.y)
           | L_(d) => (x +. d.dx, y +. d.dy)
           | Z
           | M_(_)
           | L(_)
           | H_(_)
           | V_(_)
           | A_(_) => fail("command not expected in a connector")
           };
         [next, ...points];
       },
     )
  |> List.rev;

/* The three connectors of a term: from its left edge to its first delimiter,
 * from one delimiter to the next, and from its last delimiter to its right
 * edge. `first` and `last` below are the two ends of whichever it is. */
type kind =
  | Left
  | Inner
  | Right;

let connectors = (kind, ~min_col, ~first: Point.t, ~last: Point.t) => {
  let hx = 0.192;
  switch (kind) {
  | Left =>
    Web.Arms.l_path(~flip=false, ~hx, ~min_col, ~first, ~last)
    |> Option.to_list
    |> List.map(~f=((_, path)) => points(path))
  | Inner =>
    Web.Arms.inner_lines(
      ~shard_rows=[
        [shard_at((first.row, first.col))],
        [shard_at((last.row, last.col))],
      ],
      ~hx,
      ~min_col,
    )
    |> List.map(~f=((_, path)) => points(path))
  | Right =>
    /* The last point is the tip of the closing hook, which turns back up. */
    Web.Arms.r_path(~hx, ~min_col, ~first, ~last)
    |> Option.to_list
    |> List.map(~f=((_, path)) => points(path) |> List.drop_last_exn)
  };
};

/* A connector never goes back up, goes left only under the first line (so it
 * strikes through nothing there), and ends at its other end. There is none only
 * between two delimiters that touch: consecutive rows, both at min_col. */
let check_connector = (kind, ~min_col, ~first_col, ~rows, ~last_col) => {
  let case =
    Printf.sprintf(
      "%s, min_col %d, from column %d down %d rows to column %d",
      switch (kind) {
      | Left => "left"
      | Inner => "inner"
      | Right => "right"
      },
      min_col,
      first_col,
      rows,
      last_col,
    );
  let touch =
    switch (kind) {
    | Inner => rows == 1 && first_col == min_col && last_col == min_col
    | Left
    | Right => false
    };
  switch (
    connectors(
      kind,
      ~min_col,
      ~first=Point.mk(~row=0, ~col=first_col),
      ~last=Point.mk(~row=rows, ~col=last_col),
    )
  ) {
  | [] => check(bool, case ++ ": no connector, so they touch", true, touch)
  | [points] =>
    check(bool, case ++ ": a connector, so they don't touch", false, touch);
    let ys = List.map(~f=snd, points);
    check(
      bool,
      case ++ ": never goes back up",
      true,
      List.is_sorted(ys, ~compare=Float.compare),
    );
    check(
      bool,
      case ++ ": goes left only under the first line",
      true,
      List.for_all(
        List.zip_exn(List.drop_last_exn(points), List.tl_exn(points)),
        ~f=(((x0, y0), (x1, y1))) =>
        !(Float.equal(y0, y1) && Float.(x1 < x0)) || Float.equal(y0, 1.)
      ),
    );
    let (x, y) = List.last_exn(points);
    check(
      bool,
      case ++ ": ends at its other end",
      true,
      Float.equal(x, Float.of_int(last_col - first_col))
      && Float.(y >= of_int(rows) && y <= of_int(rows) + 1.),
    );
  | _ => fail(case ++ ": more than one connector")
  };
};

/* Every small position, so no random generator is needed. */
let test_connectors = () =>
  for (min_col in 0 to 3) {
    for (first_col in min_col to min_col + 3) {
      for (last_col in min_col to min_col + 3) {
        for (rows in 1 to 3) {
          let at = check_connector(~min_col, ~first_col, ~rows, ~last_col);
          at(Left);
          at(Inner);
          /* A right connector leaves from the end of a delimiter, so never
           * from min_col. */
          if (first_col > min_col) {
            at(Right);
          };
        };
      };
    };
  };

/* --- Projection error drawing (issue 3709) --- */

module H = Virtual_dom_test_helpers.Node_helpers;

type projection = {
  dot_id: Id.t,
  dot_tile: Tile.t,
  dot_m: Measured.measurement,
  term_l: Measured.Point.t,
  term_r: Measured.Point.t,
  label_ids: list(Id.t),
  is_typ: bool,
};

let label_error_ids = (label: Language.Label.t): list(Id.t) =>
  switch (label.term) {
  | MultiHole(tms) => [
      Language.Label.rep_id(label),
      ...List.map(tms, ~f=Language.Any.rep_id),
    ]
  | Label(_)
  | Invalid(_)
  | EmptyHole
  | ExplicitNonlabel => [Language.Label.rep_id(label)]
  };

let measured_projections = (editor: Editor.Model.t): list(projection) => {
  let { term_data, terms, measured, _ }: CachedSyntax.t = editor.syntax;
  Id.Map.to_alist(terms)
  |> List.filter_map(~f=((id, any: Language.Any.t)) => {
       let projection =
         switch (any) {
         | Language.Grammar.Exp({ term: Dot(_, label), _ }) =>
           Some((false, label))
         | Typ(ty) =>
           switch (Language.Typ.written_term(ty)) {
           | ProdProjection(_, label)
           | Path(Select(_, _, label)) => Some((true, label))
           | _ => None
           }
         | _ => None
         };
       switch (projection) {
       | Some((is_typ, label)) when Id.equal(id, Language.Any.rep_id(any)) =>
         switch (
           TermData.root_tile(id, term_data),
           Measured.shards(id, measured),
           TermData.extreme_measures(id, term_data, measured),
         ) {
         | (Some(dot_tile), Some([(0, dot_m)]), Some((term_l, term_r))) =>
           Some({
             dot_id: id,
             dot_tile,
             dot_m,
             term_l,
             term_r,
             label_ids: label_error_ids(label),
             is_typ,
           })
         | _ => None
         }
       | _ => None
       };
     });
};

let editor_of_src = (src: string): Editor.Model.t =>
  switch (
    FastParse.of_text(~materialize=Triggers.invoked_projector, ~root=Exp, src)
  ) {
  | Some(seg) =>
    seg
    |> Zipper.unzip(~direction=Left)
    |> Zipper.remold_regrout(Left, ~root=Exp)
    |> Editor.Model.mk(~root=Exp)
  | None => Test_ProblemCollection.editor_of_src(src)
  };

let mem_id = (ids, id) => List.mem(ids, id, ~equal=Id.equal);

let fail_prop = (prop, msg) => QCheck.Test.fail_reportf("%s: %s", prop, msg);

/* An error on a projection or its label is drawn once on the projection
   itself, never on the label alone; an error on the left operand does not
   mark the projection. */
let projection_error_drawn_on_projection =
    (
      ~error_ids: list(Id.t),
      ~drawn: list(Id.t),
      ~measured: Measured.t,
      proj: projection,
    )
    : bool => {
  let label_errored =
    List.exists(proj.label_ids, ~f=lid =>
      mem_id(error_ids, lid)
      && Option.is_some(Measured.find_opt_by_id(lid, measured))
    );
  let dot_errored = mem_id(error_ids, proj.dot_id);
  let dot_drawn = mem_id(drawn, proj.dot_id);
  let label_drawn = List.exists(proj.label_ids, ~f=mem_id(drawn));
  if (dot_errored || label_errored) {
    if (!dot_drawn) {
      fail_prop(
        "projection_error_drawn_on_projection",
        "errored projection was not drawn at its dot",
      );
    };
    if (label_drawn) {
      fail_prop(
        "projection_error_drawn_on_projection",
        "projection label was drawn separately from its dot",
      );
    };
  } else if (dot_drawn) {
    fail_prop(
      "projection_error_drawn_on_projection",
      "unmarked projection was drawn as an error",
    );
  };
  true;
};

/* A projection whose dot and label lie on one row is drawn as one postfix
   shard (concave left, convex right) spanning from the dot through the label,
   with at most one connecting arm on the left and no inner line or right arm. */
let single_row_projection_draws_as_postfix_shard =
    (editor: Editor.Model.t, proj: projection): bool => {
  let syntax = editor.syntax;
  if (proj.dot_m.origin.row != proj.term_r.row) {
    true;
  } else {
    let tiles =
      Web.Arms.tiles_data(
        ~term_data=syntax.term_data,
        ~terms=syntax.terms,
        ~measured=syntax.measured,
        proj.dot_tile,
      );
    switch (tiles) {
    | [(tid, mold, [(0, m)])] =>
      let (l_shape, r_shape) = Mold.nib_shapes(~index=0, mold);
      let is_postfix =
        switch (l_shape, r_shape) {
        | (Concave(_), Convex) => true
        | (Convex, _)
        | (Concave(_), Concave(_)) => false
        };
      if (!Id.equal(tid, proj.dot_id)) {
        fail_prop(
          "single_row_projection_draws_as_postfix_shard",
          "shard id is not the projection's dot id",
        );
      };
      if (!is_postfix) {
        fail_prop(
          "single_row_projection_draws_as_postfix_shard",
          "shard tips are not (Concave, Convex)",
        );
      };
      if (!Measured.Point.equal(m.origin, proj.dot_m.origin)
          || !Measured.Point.equal(m.last, proj.term_r)) {
        fail_prop(
          "single_row_projection_draws_as_postfix_shard",
          "shard does not span from dot origin to projection end",
        );
      };
    | _ =>
      fail_prop(
        "single_row_projection_draws_as_postfix_shard",
        Printf.sprintf(
          "expected 1 merged shard, got %d tiles",
          List.length(tiles),
        ),
      )
    };
    let nodes =
      Web.Arms.Errors.nodes_of_id(
        ~simple_indication=false,
        ~font_metrics=Web.FontMetrics.init,
        ~syntax,
        ~completion=Web.Arms.lazy_completion(editor.state.zipper),
        proj.dot_id,
      );
    let wrapper = Virtual_dom.Vdom.Node.div(nodes) |> H.unsafe_convert_exn;
    let shard_nodes = H.select(wrapper, ~selector="svg.shard");
    let line_nodes = H.select(wrapper, ~selector="path.child-line");
    if (List.length(shard_nodes) != 1) {
      fail_prop(
        "single_row_projection_draws_as_postfix_shard",
        Printf.sprintf(
          "expected 1 svg.shard, got %d",
          List.length(shard_nodes),
        ),
      );
    };
    let expected_lines =
      Measured.Point.compare(proj.dot_m.origin, proj.term_l) > 0 ? 1 : 0;
    if (List.length(line_nodes) != expected_lines) {
      fail_prop(
        "single_row_projection_draws_as_postfix_shard",
        Printf.sprintf(
          "expected %d child-line(s), got %d",
          expected_lines,
          List.length(line_nodes),
        ),
      );
    };
    true;
  };
};

/* A projection split across rows keeps positive-width, single-row shards
   without collapsing across line breaks. */
let multiline_projection_draws_positive_shards =
    (editor: Editor.Model.t, proj: projection): bool => {
  let syntax = editor.syntax;
  if (proj.dot_m.origin.row == proj.term_r.row) {
    true;
  } else {
    let tiles =
      Web.Arms.tiles_data(
        ~term_data=syntax.term_data,
        ~terms=syntax.terms,
        ~measured=syntax.measured,
        proj.dot_tile,
      );
    let shards = List.concat_map(tiles, ~f=((_, _, sh)) => sh);
    if (List.is_empty(shards)) {
      fail_prop(
        "multiline_projection_draws_positive_shards",
        "multiline projection drew no shards",
      );
    };
    if (!
          List.exists(shards, ~f=((_, m: Measured.measurement)) =>
            m.last.row == proj.term_r.row
          )) {
      fail_prop(
        "multiline_projection_draws_positive_shards",
        "no shard reaches the label's row",
      );
    };
    List.iter(shards, ~f=((_, m: Measured.measurement)) =>
      if (m.origin.row != m.last.row || m.last.col <= m.origin.col) {
        fail_prop(
          "multiline_projection_draws_positive_shards",
          "multiline shard has non-positive width or spans rows",
        );
      }
    );
    true;
  };
};

/* An error on a non-projection label (such as a tuple entry's label) is still
   drawn on that label alone as an operand (Convex, Convex). */
let entry_label_error_stays_on_label =
    (
      ~editor: Editor.Model.t,
      ~info_map: Language.Statics.Map.t,
      ~error_ids: list(Id.t),
      ~drawn: list(Id.t),
      ~projection_labels: list(Id.t),
    )
    : bool => {
  let { measured, term_data, terms, _ }: CachedSyntax.t = editor.syntax;
  List.for_all(error_ids, ~f=id =>
    switch (Language.Statics.Map.lookup(id, info_map)) {
    | Some(InfoLabel(_))
        when
          !mem_id(projection_labels, id)
          && Option.is_some(Measured.find_opt_by_id(id, measured)) =>
      if (!mem_id(drawn, id)) {
        fail_prop(
          "entry_label_error_stays_on_label",
          "entry label error was not drawn on its label",
        );
      };
      switch (TermData.root_tile(id, term_data)) {
      | Some(tile) =>
        switch (Web.Arms.tiles_data(~term_data, ~terms, ~measured, tile)) {
        | [(_, mold, [_])] =>
          switch (Mold.nib_shapes(~index=0, mold)) {
          | (Convex, Convex) => true
          | (Concave(_), _)
          | (_, Concave(_)) =>
            fail_prop(
              "entry_label_error_stays_on_label",
              "entry label was not drawn as an operand (Convex, Convex)",
            )
          }
        | _ =>
          fail_prop(
            "entry_label_error_stays_on_label",
            "entry label did not draw as one shard",
          )
        }
      | None => true
      };
    | Some(
        InfoExp(_) | InfoPat(_) | InfoTyp(_) | InfoDrv(_) | InfoTPat(_) |
        InfoMod(_) |
        InfoSig(_) |
        InfoHyp(_) |
        InfoMPat(_) |
        InfoLabel(_) |
        Secondary(_),
      )
    | None => true
    }
  );
};

/* Small projection shapes that Menhir-backed Programs.gen does not emit:
   invalid tokens, `_`, MultiHole labels, whitespace/newlines after `.`,
   implicit/explicit label holes, and folded projections. */
let gen_projection_edge: QCheck.Gen.t(string) = {
  open QCheck.Gen;
  let sep = oneof_list(["", " ", "\n", "\n  "]);
  let bad_label = oneof_list(["c", "1", "_", "(1)", "(a)", "?", ""]);
  let exp_proj =
    map3(
      (target, s, l) =>
        Printf.sprintf(
          "let t = (a=(b=1)) in let n = 1 in %s.%s%s",
          target,
          s,
          l,
        ),
      oneof_list(["t", "t.a", "n", "unbound"]),
      sep,
      bad_label,
    );
  let typ_proj =
    map2(
      (s, l) =>
        Printf.sprintf(
          "type A = (a=Int, b=Int) in let x : A..%s%s = ? in x",
          s,
          l,
        ),
      sep,
      oneof_list(["c", "1", "_", "(Int)"]),
    );
  let extra =
    oneof_list([
      "type A = (a=A..b, b=A..a) in 0",
      "module M = { let x = 1 } in M.y",
      "let t = (a=1) in ^^fold(t.c)",
      "let p : (Int, Int) = (a=1, 2) in p",
    ]);
  oneof_weighted([(4, exp_proj), (3, typ_proj), (2, extra)]);
};

let projection_drawing_law = {
  let exp_label_err =
    QuickAndSlow.aim(~minimum=15, "exp projection label errors");
  let typ_proj_err = QuickAndSlow.aim(~minimum=15, "type projection errors");
  let dot_err = QuickAndSlow.aim(~minimum=15, "projection dot errors");
  let multiline = QuickAndSlow.aim(~minimum=10, "multiline projections");
  let entry_label = QuickAndSlow.aim(~minimum=10, "entry label errors");
  let gen = size =>
    QCheck.Gen.oneof_weighted([
      (
        3,
        Programs.gen({
          ...Programs.running,
          shadows: true,
          stuck: true,
          size,
        }),
      ),
      (2, gen_projection_edge),
    ]);
  let check_program = src => {
    let editor = editor_of_src(src);
    let statics = Test_ProblemCollection.statics_of_editor(editor);
    let info_map = statics.info_map;
    let error_ids = statics.error_ids;
    let measured = editor.syntax.measured;
    let drawn = ErrorSites.drawn(~info_map, ~measured, error_ids);
    let projs = measured_projections(editor);
    let proj_labels = List.concat_map(projs, ~f=p => p.label_ids);
    List.iter(
      projs,
      ~f=p => {
        let label_errored = List.exists(p.label_ids, ~f=mem_id(error_ids));
        let dot_errored = mem_id(error_ids, p.dot_id);
        if (label_errored && !p.is_typ) {
          QuickAndSlow.reach(exp_label_err);
        };
        if ((label_errored || dot_errored) && p.is_typ) {
          QuickAndSlow.reach(typ_proj_err);
        };
        if (dot_errored) {
          QuickAndSlow.reach(dot_err);
        };
        if (p.dot_m.origin.row != p.term_r.row) {
          QuickAndSlow.reach(multiline);
        };
      },
    );
    if (List.exists(error_ids, ~f=id =>
          switch (Language.Statics.Map.lookup(id, info_map)) {
          | Some(InfoLabel(_)) => !mem_id(proj_labels, id)
          | Some(
              InfoExp(_) | InfoPat(_) | InfoTyp(_) | InfoDrv(_) | InfoTPat(_) |
              InfoMod(_) |
              InfoSig(_) |
              InfoHyp(_) |
              InfoMPat(_) |
              Secondary(_),
            )
          | None => false
          }
        )) {
      QuickAndSlow.reach(entry_label);
    };
    List.for_all(projs, ~f=p =>
      projection_error_drawn_on_projection(~error_ids, ~drawn, ~measured, p)
      && single_row_projection_draws_as_postfix_shard(editor, p)
      && multiline_projection_draws_positive_shards(editor, p)
    )
    && entry_label_error_stays_on_label(
         ~editor,
         ~info_map,
         ~error_ids,
         ~drawn,
         ~projection_labels=proj_labels,
       );
  };
  QuickAndSlow.law(
    ~quick=4,
    ~count=200,
    ~aims=[exp_label_err, typ_proj_err, dot_err, multiline, entry_label],
    ~slow_cases=QCheck.make(~print=Fn.id, gen(2)),
    "a projection error draws as one postfix operator",
    QCheck.make(~print=Fn.id, gen(1)),
    check_program,
  );
};

/* Hold the dot and label fixed and change the receiver. Both the backing
   and the arm must stay put. Moving the dot or growing the label must
   change each of them. Compare the rendered shapes without relying on
   a particular font or on the SVG path notation. */
let simple_projection_error = () => {
  let drawing = src => {
    let editor = editor_of_src(src);
    let syntax = editor.syntax;
    let statics = Test_ProblemCollection.statics_of_editor(editor);
    let info_map = statics.info_map;
    let error_ids = statics.error_ids;
    let drawn =
      ErrorSites.drawn(~info_map, ~measured=syntax.measured, error_ids);
    let proj =
      List.find_exn(measured_projections(editor), ~f=p =>
        mem_id(drawn, p.dot_id)
      );
    let nodes =
      Web.Arms.Errors.nodes_of_id(
        ~simple_indication=true,
        ~font_metrics=Web.FontMetrics.init,
        ~syntax,
        ~completion=Web.Arms.lazy_completion(editor.state.zipper),
        proj.dot_id,
      );
    check(int, src, 2, List.length(nodes));
    List.map(nodes, ~f=n => H.to_string_html(H.unsafe_convert_exn(n)));
  };
  let compare = (before, long, short, after) => {
    let draw = body => drawing(before ++ body ++ after);
    check(
      list(string),
      "same dot and label on separate rows",
      draw(long ++ ".\n  c"),
      draw("  " ++ short ++ ".\n  c"),
    );
    let expected = draw(long ++ ".c");
    check(list(string), "same .c", expected, draw("  " ++ short ++ ".c"));
    List.iter([" " ++ short ++ ". c", long ++ ".cc"], ~f=body =>
      List.iter2_exn(expected, draw(body), ~f=(a, b) =>
        check(bool, "different postfix: " ++ body, false, String.equal(a, b))
      )
    );
  };
  compare("let t = (a=(b=1)) in ", "t.a", "t", "");
  compare("type A = (a=Int, b=Int) in let x : ", "(A)", "A", " = ? in x");
};

let test_issue_3709_examples = () =>
  List.iter(
    [
      "let t = (a=1, b=2) in t.c",
      "module M = { let x = 1 } in M.y",
      "type A = (a=Int, b=Int) in let x : A..c = ? in x",
      "module M = { type T = (a=Int) } in let x : M.T..z = ? in x",
      "module M = { type T = Int } in let x : M.U = ? in x",
      "type A = (a=A..b, b=A..a) in 0",
      "let t = (a=(b=1)) in t.a.c",
      "let n = 1 in n.b",
      "let n = 1 in n.1",
      "let t = (a=1) in t.(1)",
      "let t = (a=1) in t.(a)",
      "let n = 1 in n.",
      "let n = 1 in n.?",
      "let t = (a=1) in t. c",
      "let t = (a=1) in t.\nc",
      "let t = (a=1) in ^^fold(t.c)",
      "let t = (a=1) in unbound.a",
    ],
    ~f=src => {
      let editor = editor_of_src(src);
      let statics = Test_ProblemCollection.statics_of_editor(editor);
      let info_map = statics.info_map;
      let error_ids = statics.error_ids;
      let measured = editor.syntax.measured;
      let drawn = ErrorSites.drawn(~info_map, ~measured, error_ids);
      let projs = measured_projections(editor);
      let proj_labels = List.concat_map(projs, ~f=p => p.label_ids);
      let ok =
        List.for_all(projs, ~f=p =>
          projection_error_drawn_on_projection(
            ~error_ids,
            ~drawn,
            ~measured,
            p,
          )
          && single_row_projection_draws_as_postfix_shard(editor, p)
          && multiline_projection_draws_positive_shards(editor, p)
        )
        && entry_label_error_stays_on_label(
             ~editor,
             ~info_map,
             ~error_ids,
             ~drawn,
             ~projection_labels=proj_labels,
           );
      check(bool, src, true, ok);
    },
  );

let tests = (
  "Arms",
  [
    test_case(
      "A simple projection error covers just the postfix",
      `Quick,
      simple_projection_error,
    ),
    test_case(
      "a multiline error follows the selected literal",
      `Quick,
      () => {
        let editor = editor_of_src("let a = 1 + \"red\nblue\" in a");
        let syntax = editor.syntax;
        let font_metrics = Web.FontMetrics.init;
        let tile =
          EditingPrelude.find_tiles(
            t => String.contains(Tile.token(t, 0), '\n'),
            syntax.segment,
          )
          |> List.hd_exn;
        let outline = nodes =>
          Virtual_dom.Vdom.Node.div(nodes)
          |> H.unsafe_convert_exn
          |> H.select(~selector="svg.shard path")
          |> List.hd_exn
          |> H.to_string_html;
        check(
          string,
          "same outline in both indication styles",
          outline(
            Web.Highlight.of_segment(
              ~measured=syntax.measured,
              ~shape_map=syntax.shape_map,
              ~font_metrics,
              ~shape_init=Some(Convex),
              ~clss=[],
              [Tile(tile)],
            ),
          ),
          outline(
            Web.Arms.Errors.nodes_of_id(
              ~font_metrics,
              ~syntax,
              ~completion=Web.Arms.lazy_completion(editor.state.zipper),
              tile.id,
            ),
          ),
        );
      },
    ),
    test_case("connectors at every small position", `Quick, test_connectors),
    test_case(
      "issue 3709 projection examples",
      `Quick,
      test_issue_3709_examples,
    ),
  ]
  @ projection_drawing_law,
);
