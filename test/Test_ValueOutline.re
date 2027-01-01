open Alcotest;
open Haz3lcore;
open ValueOutline;

let u = ProjectorInfo.utility_hidden;

let matches = (re: string, s: string): bool =>
  Str.string_match(Str.regexp(re), s, 0);

/* The value that the first probe in [code] saw first, and what its drawer
   prints that with: the types and constructors of the program are in scope. */
let sampled = (code: string): (Language.Exp.t, ProjectorBase.utility) => {
  open Language;
  let (probes, statics) = Test_DynamicTypInfer.evaluate_probes(code);
  switch (Id.Map.to_alist(probes)) {
  | [(id, [s, ..._]), ..._] =>
    let info =
      ProjectorInfo.mk_info(
        {
          id,
          kind: Probe,
          syntax: Piece.mk_grout(Convex),
          model: "",
        },
        ~show_implicit_quantifiers=false,
        ~sample_focus=Sample.Focus.init,
        ~statics,
        ~dynamics=Dynamics.Map.empty,
        ~elaborated=None,
      );
    (s.value, info.utility);
  | [(_, []), ..._]
  | [] => failf("no samples in: %s", code)
  };
};
/* For a value that says nothing of the program's own types. */
let value = code => fst(sampled(code));

let body_text = (body: body): string =>
  switch (body) {
  | Text(t)
  | Summary(_, t) => Lazy.force(t)
  | Pretty(_, seg, _) => u.seg_to_string(seg)
  | Cut(_, lines) => String.concat(~sep="\n", lines)
  | More(_, hidden, _) => count_note(hidden)
  };

let rec lines = (~indent="", o: out): list(string) =>
  switch (o) {
  | Row(label, body, suffix) =>
    String.split(prefix(label) ++ body_text(body) ++ suffix, ~on='\n')
    |> List.map(~f=l => indent ++ l)
  | Block(b) =>
    [indent ++ prefix(b.label) ++ b.opener]
    @ List.concat_map(b.kids, ~f=lines(~indent=indent ++ "  "))
    @ (
      switch (b.closer) {
      | Some(closer) => [indent ++ closer ++ b.suffix]
      | None => []
      }
    )
  | Packed(rows) =>
    List.map(rows, ~f=toks =>
      indent
      ++ String.concat(
           ~sep=" ",
           List.map(
             toks,
             ~f=
               fun
               | Item(s) => s
               | PackedMore(_, h, _) => count_note(h),
           ),
         )
    )
  };

let show = (~u=u, ~width=80, ~rows=15, ~folds=no_folds, exp) =>
  layout(u, exp, ~width, ~rows, ~folds) |> lines;

/* The same for what [code]'s first probe saw first. */
let show_sample = (~width=?, ~rows=?, code) => {
  let (v, u) = sampled(code);
  show(~u, ~width?, ~rows?, v);
};

/* The path of a leaf, or of a group, by its steps from the top. */
let path = (~part=?, steps): path => {
  up: List.rev(steps),
  part,
};
let step = (~name=?, ~nth=0, through): step => {
  through,
  name,
  nth,
};
let root_list = path([], ~part=List);

let path_t = testable(pp_path, equal_path);

let set = (key, b): folds => {
  opened: [(key, b)],
  shown: [],
};

let beds = {|
let beds = [
  (name="tomato", water=3, sun=true, tags=["vine", "summer", "red"], yield=(kg=4, grade="A")),
  (name="basil", water=2, sun=true, tags=["herb"], yield=(kg=1, grade="B")),
  (name="fern", water=5, sun=false, tags=["shade", "perennial"], yield=(kg=0, grade="C")),
  (name="squash", water=4, sun=true, tags=["vine", "autumn"], yield=(kg=9, grade="A")),
  (name="mint", water=3, sun=false, tags=["herb", "spreads", "perennial"], yield=(kg=2, grade="B")),
  (name="carrot", water=2, sun=true, tags=["root"], yield=(kg=3, grade="A")),
  (name="lettuce", water=4, sun=false, tags=["leafy", "spring"], yield=(kg=2, grade="B")),
  (name="pepper", water=3, sun=true, tags=["summer", "hot"], yield=(kg=2, grade="A"))
] in ^^probe(beds)
|};

let squares = n =>
  Printf.sprintf(
    {|let squares: Int -> [Int] = fun n -> if n == 0 then [] else squares(n - 1) @ [n * n] in ^^probe(squares(%d))|},
    n,
  );

let tree = {|
type Tree = + Leaf + Node(Tree, Int, Tree) in
let insert: (Tree, Int) -> Tree = fun (t, x) ->
  case t
  | Leaf => Node(Leaf, x, Leaf)
  | Node(l, y, r) => if x < y then Node(insert(l, x), y, r) else Node(l, y, insert(r, x))
  end in
let build: (Tree, [Int]) -> Tree = fun (t, xs) ->
  case xs | [] => t | x :: rest => build(insert(t, x), rest) end in
^^probe(build(Leaf, [50, 30, 70, 20, 40, 60, 80, 10, 25, 35, 45, 55, 65, 75, 90, 5, 15, 33, 48, 62, 85, 95, 1, 12, 38]))
|};

let check_lines = (name, expected, actual) =>
  check(list(string), name, expected, actual);

let test_fit_folds_records = () =>
  check_lines(
    "eight records fit as eight summaries",
    [
      "[",
      {|  (name = "tomato", water = 3, sun = true, tags = ["vine", "summer", …+1], …+1),|},
      {|  (name = "basil", water = 2, sun = true, tags = ["herb"], yield = (…)),|},
      {|  (name = "fern", water = 5, sun = false, tags = ["shade", "perennial"], …+1),|},
      {|  (name = "squash", water = 4, sun = true, tags = ["vine", "autumn"], …+1),|},
      {|  (name = "mint", water = 3, sun = false, tags = ["herb", "spreads", …+1], …+1),|},
      {|  (name = "carrot", water = 2, sun = true, tags = ["root"], yield = (…)),|},
      {|  (name = "lettuce", water = 4, sun = false, tags = ["leafy", "spring"], …+1),|},
      {|  (name = "pepper", water = 3, sun = true, tags = ["summer", "hot"], yield = …)|},
      "]",
    ],
    show(value(beds)),
  );

let test_taller_drawer_opens_more = () => {
  let ls = show(~rows=24, value(beds));
  check(int, "rows", 22, List.length(ls));
  check(string, "first record opens", "  (", List.nth_exn(ls, 1));
};

let test_user_folds_layer_on_fit = () => {
  let v = value(beds);
  let opened =
    show(
      ~folds={
        opened: [(path([step(List)], ~part=Tuple), true)],
        shown: [],
      },
      v,
    );
  check(int, "opening a record adds its rows", 16, List.length(opened));
  check(
    string,
    "the opened record's field",
    {|    tags = ["vine", "summer", "red"],|},
    List.nth_exn(opened, 5),
  );
  let root_folded =
    show(
      ~folds={
        opened: [(root_list, false)],
        shown: [],
      },
      v,
    );
  check(int, "folding the root leaves one row", 1, List.length(root_folded));
};

/* A list the user opens shows a chunk; when the whole list fits in the
   chunk, there is nothing to count. */
let test_reopened_list_shows_whole = () => {
  let in_pair = {|let squares: Int -> [Int] = fun n -> if n == 0 then [] else squares(n - 1) @ [n * n] in ^^probe((squares(20), 1))|};
  let ls =
    show(
      ~folds={
        opened: [(path([step(Tuple)], ~part=List), true)],
        shown: [],
      },
      value(in_pair),
    );
  check(
    bool,
    "no count when every item fits",
    false,
    List.exists(ls, ~f=String.is_substring(~substring="…")),
  );
  check(
    bool,
    "the last square shows",
    true,
    List.exists(ls, ~f=String.is_substring(~substring="400")),
  );
  let reopened =
    show(
      ~folds={
        opened: [(root_list, true)],
        shown: [],
      },
      value(squares(60)),
    );
  check(
    bool,
    "a 60-item list reopened ends in its last item",
    true,
    List.exists(reopened, ~f=String.is_substring(~substring="3600")),
  );
};

/* A list the drawer opened whole by itself has no chunk. */
let test_refolded_list_shows_whole = () => {
  let v =
    value(
      sprintf(
        "^^probe([%s])",
        String.concat(
          ~sep=", ",
          List.init(16, ~f=i =>
            sprintf({|"a string too long to share a row, %d"|}, i)
          ),
        ),
      ),
    );
  let at = folds => show(~width=50, ~rows=30, ~folds, v);
  check(int, "all sixteen show", 18, List.length(at(no_folds)));
  check_lines(
    "and again once folded and opened",
    at(no_folds),
    at({
      opened: [(root_list, true)],
      shown: [],
    }),
  );
};

/* chunk: about six packed rows of a long list, everything of a short one */
let test_chunk = () => {
  let node = code => ValueOutline.tree(u, value(code));
  check(
    int,
    "a list of 14 or fewer shows whole",
    Int.max_value,
    chunk(u, node(squares(14)), ~line_w=78),
  );
  check(
    int,
    "a list that fits in six rows shows whole",
    Int.max_value,
    chunk(u, node(squares(20)), ~line_w=78),
  );
  let c = chunk(u, node(squares(600)), ~line_w=78);
  check(
    bool,
    "a long list shows part, leaving room for the count",
    true,
    c > 14 && c < 600,
  );
};

/* One item too wide for a row, wherever it is, leaves every item a row of its
   own. So a chunk that is packed has no such item. */
let test_chunk_of_mixed_list = () => {
  module G = Language.IdTagged.FreshGrammar.Exp;
  let zeros = n => List.init(n, ~f=_ => G.int(0));
  /* The value itself: to read and check a text this long takes seconds. */
  let rows_of = (~width, items) =>
    show(
      ~width,
      ~rows=5,
      ~folds={
        opened: [(path([step(Tuple, ~name="xs")], ~part=List), true)],
        shown: [],
      },
      G.tuple_entries([
        G.labeled(
          "xs",
          G.list_lit(
            ~ty=Language.IdTagged.FreshGrammar.Typ.unknown(Internal),
            items,
          ),
        ),
        G.labeled("y", G.int(1)),
      ]),
    )
    |> List.length;
  let mixed = zeros(405) @ [G.tuple([G.int(1), G.int(2)])] @ zeros(44);
  check(int, "within the chunk: ten items", 6, rows_of(~width=230, mixed));
  check(
    int,
    "after it: about six packed rows",
    12,
    rows_of(~width=80, mixed),
  );
};

let test_fill_packs_short_items = () => {
  let ls = show(value(squares(60)));
  check(int, "60 squares pack into 7 rows", 7, List.length(ls));
  check(
    bool,
    "nothing is hidden",
    false,
    List.exists(ls, ~f=String.is_substring(~substring="…")),
  );
};

let test_long_list_stops_at_count = () => {
  let v = value(squares(600));
  let ls = show(v);
  check(int, "fills the drawer", 15, List.length(ls));
  let last_items = List.nth_exn(ls, 13);
  check(
    bool,
    "the last packed row ends in a count",
    true,
    matches(".*…\\+[0-9]+$", last_items),
  );
  let more =
    show(
      ~folds={
        opened: [],
        shown: [(root_list, 400)],
      },
      v,
    );
  check(bool, "showing more adds rows", true, List.length(more) > 15);
};

let test_constructor_slots = () => {
  let ls = show_sample(tree);
  check(string, "root opens", "Node(", List.hd_exn(ls));
  /* the key between two folded subtrees still shows */
  check(
    bool,
    "a folded constructor keeps its slots",
    true,
    List.exists(ls, ~f=matches(".*…), 20, Node(")),
  );
  check(
    bool,
    "a constructor name is never cut",
    false,
    List.exists(ls, ~f=String.is_substring(~substring="Le…")),
  );
};

let rec pretty_rows = (o: out): list((path, option(string))) =>
  switch (o) {
  | Row(label, Pretty(key, _, _), _) => [(key, label)]
  | Row(_)
  | Packed(_) => []
  | Block(b) => List.concat_map(b.kids, ~f=pretty_rows)
  };

let long_string = {|"the quick brown fox jumps over the lazy dog and keeps on running"|};

/* The view draws a fold head on an opened leaf when can_fold_leaf(key);
   the head itself (ValueOutlineView) is not covered here. */
let test_opened_item_leaf_folds_back = () => {
  let first = path([step(List)]);
  let v = value(Printf.sprintf({|^^probe([%s, "b"])|}, long_string));
  let at = folds => layout(u, v, ~width=40, ~rows=15, ~folds);
  check(
    list(pair(path_t, option(string))),
    "the wide item starts as a summary",
    [],
    pretty_rows(at(no_folds)),
  );
  check(
    list(pair(path_t, option(string))),
    "opened, it is an unlabeled row with its own key",
    [(first, None)],
    pretty_rows(
      at({
        opened: [(first, true)],
        shown: [],
      }),
    ),
  );
  check(bool, "which folds back", true, can_fold_leaf(first));
  check(
    list(pair(path_t, option(string))),
    "a wide root leaf is open",
    [(path([]), None)],
    pretty_rows(
      layout(
        u,
        value("^^probe(" ++ long_string ++ ")"),
        ~width=40,
        ~rows=15,
        ~folds=no_folds,
      ),
    ),
  );
  check(bool, "with nothing to fold", false, can_fold_leaf(path([])));
};

let pairs = n =>
  Printf.sprintf(
    {|let pairs: Int -> [(Int, Int)] = fun n -> if n == 0 then [] else pairs(n - 1) @ [(n, n * n)] in ^^probe(pairs(%d))|},
    n,
  );

/* The root sequence's `…+N`: (items hidden, items a click shows). */
let root_more = (o: out): option((int, int)) =>
  switch (o) {
  | Block(b) =>
    List.find_map(
      b.kids,
      ~f=
        fun
        | Row(_, More(_, hidden, next), _) => Some((hidden, next))
        | Packed(rows) =>
          List.find_map(
            List.concat(rows),
            ~f=
              fun
              | PackedMore(_, hidden, next) => Some((hidden, next))
              | Item(_) => None,
          )
        | _ => None,
    )
  | _ => None
  };

let click_root_count = (o: out): folds =>
  switch (root_more(o)) {
  | Some((_, next)) => {
      opened: [],
      shown: [(root_list, next)],
    }
  | None => fail("no count to click")
  };

let test_count_click_spares_shorter_sample = () => {
  let long =
    layout(u, value(pairs(600)), ~width=80, ~rows=8, ~folds=no_folds);
  let folds = click_root_count(long);
  let short = value(squares(30));
  check(
    bool,
    "the clicked count is below the short list's length",
    true,
    List.exists(folds.shown, ~f=((_, n)) => n < 30),
  );
  check_lines(
    "the short list still shows whole",
    show(~rows=8, short),
    show(~rows=8, ~folds, short),
  );
};

let test_count_click_keeps_taller_fit = () => {
  let v = value(squares(600));
  let at = (rows, folds) => layout(u, v, ~width=80, ~rows, ~folds);
  let hidden = o =>
    switch (root_more(o)) {
    | Some((hidden, _)) => hidden
    | None => 0
    };
  let folds = click_root_count(at(5, no_folds));
  check(
    bool,
    "the click shows more in the short drawer",
    true,
    hidden(at(5, folds)) < hidden(at(5, no_folds)),
  );
  check(
    bool,
    "a taller drawer shows at least what its fit would",
    true,
    hidden(at(40, folds)) <= hidden(at(40, no_folds)),
  );
};

let test_reset_restores_drawer = () => {
  let str = sexp => Sexplib.Sexp.to_string(sexp);
  let changed: ProbeProj.probe_model = {
    ...ProbeProj.init_probe_model,
    drawer_mode: true,
    folds: [(path([step(List)], ~part=Tuple), true)],
    shown: [(root_list, 24)],
    drawer_rows: Some(5),
    drawer_width: Some(40),
    sample_widths: [(7, 30)],
  };
  let saved = ProbeProj.Settings.s^;
  let reset =
    Fun.protect(
      ~finally=() => ProbeProj.Settings.s := saved,
      () => str(ProbeProj.sexp_of_probe_model(ProbeProj.reset(changed))),
    );
  check(
    string,
    "folds, counts, height and width are back to their defaults",
    str(
      ProbeProj.sexp_of_probe_model({
        ...ProbeProj.init_probe_model,
        drawer_mode: true,
      }),
    ),
    reset,
  );
};

/* A shift-drag and Shift+Left/Right share one narrowest width, so a step
   from a dragged width never jumps. */
let root_leaf = "^^probe(42)";

let test_drawer_width_floor = () => {
  let (module P) = ProjectorInit.to_module(Probe);
  let str = sexp => Sexplib.Sexp.to_string(sexp);
  let width_after = (w: int): option(int) =>
    P.update(
      str(ProbeProj.sexp_of_probe_model(ProbeProj.init_probe_model)),
      {
        id: Id.invalid,
        syntax: [],
        statics: None,
        dynamics: None,
        elaborated: None,
        program_value: false,
        utility: u,
      },
      str(ProbeProj.sexp_of_action(ProbeProj.DrawerWidth.resize(Probe, w))),
    )
    |> Sexplib.Sexp.of_string
    |> ProbeProj.probe_model_of_sexp
    |> (m => m.drawer_width);
  check(
    option(int),
    "a narrow drag stops at the floor",
    Some(min_width),
    width_after(12),
  );
  check(option(int), "a wider one is kept", Some(36), width_after(36));
};

/* Whose width a resize changes, and which width each sample then has. */
let test_drawer_widths = () =>
  switch (Test_DynamicTypInfer.first_probe_samples_and_ctx(root_leaf)) {
  | ([a, ..._], _) =>
    let b = {
      ...a,
      id: a.id + 1,
    };
    let model = {
      ...ProbeProj.init_probe_model,
      drawer_width: Some(60),
    };
    let act = (model, action): ProbeProj.probe_model => {
      let (module P) = ProjectorInit.to_module(Probe);
      P.update(
        Sexplib.Sexp.to_string(ProbeProj.sexp_of_probe_model(model)),
        {
          id: Id.invalid,
          syntax: [],
          statics: None,
          dynamics: None,
          elaborated: None,
          program_value: false,
          utility: u,
        },
        Sexplib.Sexp.to_string(ProbeProj.sexp_of_action(action)),
      )
      |> Sexplib.Sexp.of_string
      |> ProbeProj.probe_model_of_sexp;
    };
    let check_widths = (msg, expected, model) =>
      check(
        pair(int, int),
        msg,
        expected,
        ProbeProj.DrawerWidth.(of_sample(model, a), of_sample(model, b)),
      );
    let drag = (model, ~first: Language.Sample.t, sample, columns) =>
      act(
        model,
        ProbeProj.DrawerWidth.(
          drag(
            model,
            dragged(model, ~first=Some(first.id), sample),
            columns,
          )
        ),
      );
    let step = (model, indicated, columns) =>
      act(model, ProbeProj.DrawerWidth.step(model, indicated, columns));
    let saved = ProbeProj.Settings.s^;
    Fun.protect(
      ~finally=
        () => {
          ignore(ProbeProj.reset(model): ProbeProj.probe_model);
          ProbeProj.Settings.s := saved;
        },
      () => {
        ProbeProj.SampleLength.set(b.id, 5);
        check_widths("a chip's width is not the drawer's", (60, 60), model);
        let m = drag(model, ~first=a, a, 50);
        check_widths("a drag of the first resizes all", (50, 50), m);
        let m = step(m, b, 4);
        check_widths("so do the keys, on any without its own", (54, 54), m);
        let m = drag(m, ~first=a, b, 30);
        check_widths("a drag of a later one resizes it alone", (54, 30), m);
        let m = step(m, b, 4);
        check_widths("and then the keys on it", (54, 34), m);
        /* `b` alone, as in One mode, or first */
        let m = drag(m, ~first=b, b, 40);
        check_widths("also once it is shown first", (54, 40), m);
        let m = step(step(m, b, 14), b, 4);
        check_widths("past the probe's, the keys on it", (54, 58), m);
        let m = drag(m, ~first=a, b, 54);
        let m = drag(step(m, a, 4), ~first=a, b, 40);
        check_widths("a drag to the probe's shares it", (58, 40), m);
        let m = drag(m, ~first=a, b, 58);
        let m = drag(step(m, a, -4), ~first=a, b, 40);
        let m = step(m, a, -4);
        check_widths("the others keep the probe's", (50, 40), m);
        let m = step(m, b, -40);
        check_widths("no width is below the floor", (50, min_width), m);
        let m = ProbeProj.reset(m);
        check(
          bool,
          "a reset leaves it none of its own",
          true,
          ProbeProj.DrawerWidth.(of_sample(m, a) == of_sample(m, b)),
        );
      },
    );
  | ([], _) => fail("no sample")
  };

/* A drag of the drawer's edge, with rows 20px high. */
let test_edge_drag = () => {
  open ProbeProj.DrawerHeight;
  let to_ = (drag, ~top, y) => drag_to(drag, ~y, ~top, ~row_height=20.);
  let rows = drag => drag.rows;
  /* a drawer of ten rows at 100px, pressed at its bottom */
  let pressed = {
    pressed: 300.,
    moved: false,
    rows: 10,
  };
  check(
    int,
    "a press that trembles",
    10,
    rows(to_(pressed, ~top=165., 302.)),
  );
  check(int, "two rows down", 12, rows(to_(pressed, ~top=100., 340.)));
  check(
    int,
    "the page scrolled the drawer down by 65px",
    7,
    rows(to_(pressed, ~top=165., 310.)),
  );
  let away = to_(pressed, ~top=100., 340.);
  check(
    int,
    "and back to where it was",
    10,
    rows(to_(away, ~top=100., 301.)),
  );
  check(int, "never under two rows", 2, rows(to_(pressed, ~top=100., 0.)));
};

/* The comma after an opened leaf ends its last line. */
let test_opened_leaf_comma = () => {
  let f = "fun x -> let a = x + 100000 in let b = a + 200000 in a + b";
  check_lines(
    "two functions, the first opened",
    [
      "[",
      "  fun x -> (",
      "    let a = x + 100000 in",
      "    let b = a + 200000 in",
      "    a + b",
      "  ),",
      "  <function>",
      "]",
    ],
    show(
      ~width=24,
      ~folds=set(path([step(List)]), true),
      value(sprintf("^^probe([(%s), (%s)])", f, f)),
    ),
  );
};

/* A long list inside a record; a root tuple too wide to open; a root
   leaf that isn't a group. */
let nested_long = {|let squares: Int -> [Int] = fun n -> if n == 0 then [] else squares(n - 1) @ [n * n] in ^^probe((xs = squares(300), y = 1))|};
let wide_tuple =
  "^^probe(("
  ++ String.concat(
       ~sep=", ",
       List.init(18, ~f=i => Printf.sprintf({|"string number %d"|}, i)),
     )
  ++ "))";

let test_other_shapes = () => {
  check_lines("a root number is one row", ["42"], show(value(root_leaf)));
  let nested = show(value(nested_long));
  check_lines(
    "a long list in a record opens on the free rows",
    ["(", "  xs = ["],
    List.take(nested, 2),
  );
  check(int, "and fills the drawer", 15, List.length(nested));
  check(
    bool,
    "up to a count",
    true,
    matches(".*…\\+[0-9]+$", List.nth_exn(nested, 11)),
  );
  check_lines(
    "before the record's other field",
    ["  ],", "  y = 1", ")"],
    List.drop(nested, 12),
  );
  check(
    string,
    "with two free rows it stays folded",
    "  xs = [1, 4, ",
    String.prefix(List.nth_exn(show(~rows=6, value(nested_long)), 1), 14),
  );
  let wide = show(value(wide_tuple));
  check_lines(
    "a wide root tuple opens, up to a count",
    ["("]
    @ List.init(12, ~f=i => Printf.sprintf({|  "string number %d",|}, i))
    @ ["  …+6", ")"],
    wide,
  );
};

/* Code values shorten in a summary rather than becoming a bare …, and a
   summary never overruns its budget. */
let code_leaves = [
  ("a function", {|^^probe(fun x -> x + 1 + 2 + 3 + 4 + 5 + 6 + 7 + 8 + 9)|}),
  (
    "a recursive function",
    {|let f: Int -> Int = fun n -> if n == 0 then 0 else f(n - 1) + 100000 in ^^probe(f)|},
  ),
  (
    "a partial application",
    {|let g = fun (a, b) -> a + b + 100000 + 200000 + 300000 in ^^probe(g(1, _))|},
  ),
];
let type_function = {|^^probe(typfun A -> fun (x: A) -> (x, x, x, x, x, x))|};

let test_code_leaf_summaries = () => {
  List.iter(code_leaves, ~f=((name, code)) =>
    check(
      bool,
      name ++ " shortens",
      true,
      !String.equal(summary(u, build(u, value(code)), 12), ellipsis),
    )
  );
  List.iter(
    [type_function, ...List.map(code_leaves, ~f=snd)],
    ~f=code => {
      let n = build(u, value(code));
      List.iter([1, 4, 8, 12, 16, 20, 30], ~f=b =>
        if (Util.Unicode.length(summary(u, n, b)) > b) {
          failf("summary over budget %d: %s", b, summary(u, n, b));
        }
      );
    },
  );
};

/* A folded number shows its size, as the same number does in the offside row. */
let test_number_summaries = () => {
  let at = (code, b) => summary(u, build(u, value(code)), b);
  let sum = "^^probe((a = 0.1 +. 0.2, b = 1))";
  List.iter(
    [
      ("a float", "^^probe(0.1 +. 0.2)", 8, "0.30000…"),
      ("an integer", "^^probe(123456789)", 8, "1.234…e8"),
      ("no room for its size", "^^probe(123456789)", 3, "…"),
      ("in a record", sum, 19, "(a = 0.30000…, …+1)"),
      ("in a list", "^^probe([0.1 +. 0.2, 1.])", 14, "[0.3000…, …+1]"),
    ],
    ~f=((name, code, b, expected)) =>
    check(string, name, expected, at(code, b))
  );
};

/* A labeled field cut to a few columns shows a plain … */
let test_labeled_scraps = () => {
  let record = value({|^^probe((tags = ["vine", "summer", "red"], n = 1))|});
  let at = b => summary(u, ValueOutline.tree(u, record), b);
  List.iter(
    [
      (18, {|(tags = …, …+1)|}),
      (23, {|(tags = …, …+1)|}),
      (28, {|(tags = ["vine", …+2], …+1)|}),
    ],
    ~f=((b, expected)) =>
    check(string, Printf.sprintf("at %d columns", b), expected, at(b))
  );
  let name = value({|^^probe((name = "tomato", n = 1))|});
  check(
    string,
    "a string",
    {|(name = …, …+1)|},
    summary(u, ValueOutline.tree(u, name), 19),
  );
  check(
    string,
    "a string with enough to read",
    {|(name = "toma…", …+1)|},
    summary(u, ValueOutline.tree(u, name), 21),
  );
};

/* Each part as the printer writes it, by examples of what the laws over any
   value (below) are for. */
let test_printed_parts = () => {
  let ten = "[1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15]";
  let foo = "type T = + Foo(()) + Bar((Int, Int)) in ";
  List.iter(
    [
      ("no argument", foo ++ "^^probe(Foo())", ["Foo()"]),
      (
        "the empty tuple as argument",
        foo ++ "^^probe(Foo(()))",
        ["Foo(())"],
      ),
      (
        /* of several items, a value has none with the mark */
        "a tuple's only item, marked as unlabeled, opens",
        sprintf("^^probe((_ = %s))", ten),
        [
          "(",
          "  _ = [",
          "    1, 2, 3, 4, 5,",
          "    6, 7, 8, 9, 10,",
          "    11, 12, 13, 14,",
          "    15",
          "  ]",
          ")",
        ],
      ),
      (
        "a label that is no name",
        "^^probe((`two words` = 1, b = 2))",
        ["(", "  `two words` = 1,", "  b = 2", ")"],
      ),
    ],
    ~f=((name, code, expected)) =>
    check_lines(name, expected, show_sample(~width=20, code))
  );
};

/* A string with line breaks opens over its lines where they fit, and is cut at
   the first where it is folded. */
let test_strings_over_lines = () => {
  let v = code => value(sprintf("^^probe(%s)", code));
  let check_v = (name, expected, ~rows=15, ~folds=no_folds, code) =>
    check_lines(name, expected, show(~rows, ~folds, v(code)));
  let ab = {|string_unescaped("a\n  b")|};
  check_v("alone", ["\"a", "  b\""], ab);
  check_v("only a break", ["\"", "\""], {|string_unescaped("\n")|});
  check_v("bracketed", ["\"(", ")\""], {|string_unescaped("(\n)")|});
  let pair = sprintf("[%s, 1]", ab);
  let opened = ["[", "  \"a", "    b\",", "  1", "]"];
  check_v("in a list", opened, pair);
  let folded = ["[", "  \"a…\",", "  1", "]"];
  check_v("folded", folded, ~folds=set(path([step(List)]), false), pair);
  check_v("where its lines don't fit", folded, ~rows=4, pair);
  check_v(
    "the list folded",
    ["[\"a…\", …+1]"],
    ~folds=set(root_list, false),
    pair,
  );
  check_v(
    "in a function",
    ["[fun x -> \"a(\t)  b\"]"],
    "[fun x -> \"a(\t)  b\"]",
  );
};

/* A chain of lets is one segment. Laying it out took over 6 s when the time
   grew with the square of its length, and takes 0.05 s. */
let test_long_chain = () => {
  module E = Language.IdTagged.FreshGrammar.Exp;
  let x = () => Language.IdTagged.FreshGrammar.Pat.var("x");
  let chain =
    List.fold(List.range(0, 1600), ~init=E.int(0), ~f=(body, i) =>
      E.let_(x(), E.int(i), body)
    );
  let v = E.fn(x(), chain, None, None);
  let start = Stdlib.Sys.time();
  let text = summary(u, build(u, v), 100_000);
  check(
    bool,
    "all of it",
    true,
    String.is_substring(text, ~substring="let x = 1599 in let x = 1598"),
  );
  check(bool, "in time", true, Float.(Stdlib.Sys.time() -. start < 2.));
};

/* Code as someone wrote it can have blank lines and comments. */
let test_one_line_of_source = () =>
  List.iter(
    [
      (
        "let x = 1 in\n\nlet y = 2 in\nx + y",
        "let x = 1 in let y = 2 in x + y",
      ),
      ("[1,\n\n  # two #\n  2]", "[1, # two # 2]"),
      ("if true then -4 else 1 - 4", "if true then -4 else 1 - 4"),
    ],
    ~f=((source, expected)) =>
    check(
      string,
      expected,
      expected,
      Parser.to_segment(source, ~root=Exp)
      |> Option.value_exn
      |> PrettySegment.on_one_line
      |> u.seg_to_string,
    )
  );

/* A constructor at a type, or cast to one, folds and opens like any other. */
let test_type_arguments = () => {
  let ten = "[1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15]";
  let t = "type T(a) = + C(a) in ";
  let plain =
    show_sample(
      ~width=30,
      sprintf("type T = + C([Int]) in ^^probe(C(%s))", ten),
    );
  check(bool, "it opens", true, List.length(plain) > 1);
  List.iter(
    [
      sprintf("^^probe(C@<[Int]>(%s))", ten),
      sprintf("let x : T([Int]) = ^^probe(C(%s)) in x", ten),
      sprintf(
        "let c : poly a -> [a] -> T([a]) = typfun a -> C@<[a]> in ^^probe(c@<Int>(%s))",
        ten,
      ),
      sprintf("let p = C@<[Int]>(_) in ^^probe(p(%s))", ten),
    ],
    ~f=code =>
    check_lines(code, plain, show_sample(~width=30, t ++ code))
  );
  check_lines(
    "a type function is a leaf",
    ["(1, typfun a -> fun (x) -> x)"],
    show(value("^^probe((1, typfun a -> fun (x : a) -> x))")),
  );
};

/* A layout is kept for the same value made afresh by another run, and for as
   many values as a page of Many-mode drawers shows. */
let test_memo = () => {
  let same_layout = (a, b) =>
    phys_equal(
      layout(u, a, ~width=80, ~rows=15, ~folds=no_folds),
      layout(u, b, ~width=80, ~rows=15, ~folds=no_folds),
    );
  let (v1, v2) = (value(beds), value(beds));
  check(bool, "two runs, two values", false, phys_equal(v1, v2));
  check(bool, "one layout", true, same_layout(v1, v2));
  List.iter(
    [
      ("a closure", "let k = 1 in ^^probe((1, fun x -> x + k))"),
      (
        "a recursive function",
        "let k = 1 in let f: Int -> Int = fun n -> if n == 0 then k else f(n - 1) in ^^probe((1, f))",
      ),
    ],
    ~f=((name, code)) =>
    check(bool, name, true, same_layout(value(code), value(code)))
  );
  /* they differ only in what the printer shows */
  let shown = code =>
    show(value(sprintf("type T = + Foo(()) in ^^probe(%s)", code)));
  check_lines("no argument", ["Foo()"], shown("Foo()"));
  check_lines("an empty one", ["Foo(())"], shown("Foo(())"));
  /* or only where they are printed */
  let (v, here) = sampled("type T = + L in ^^probe((1, L))");
  let (_, elsewhere) = sampled("type T = + L + K in ^^probe(0)");
  check_lines("its type in scope", ["(1, L)"], show(~u=here, v));
  check_lines(
    "another type in scope",
    ["(1, (type t = + L in L))"],
    show(~u=elsewhere, v),
  );
  check(
    bool,
    "another value, another layout",
    false,
    same_layout(v1, value(squares(3))),
  );
  let many = List.init(90, ~f=i => Language.IdTagged.FreshGrammar.Exp.int(i));
  let render = () =>
    List.map(many, ~f=v =>
      layout(u, v, ~width=80, ~rows=15, ~folds=no_folds)
    );
  check(
    bool,
    "ninety samples are laid out once",
    true,
    List.equal(phys_equal, render(), render()),
  );
};

/* Values that a drawer's samples could be, no two of them equal: were many of
   them to share a fingerprint, each new one would be compared in full with
   all the others. */
let test_fingerprints = () => {
  module E = Language.IdTagged.FreshGrammar.Exp;
  module P = Language.IdTagged.FreshGrammar.Pat;
  let fn = n =>
    E.fn(
      P.var("x"),
      E.bin_op(Int(Plus), E.var("x"), E.int(n)),
      None,
      None,
    );
  let many = f => List.init(300, ~f);
  let families = () => [
    (
      "lists of units",
      many(n =>
        E.list_lit(
          ~ty=Language.IdTagged.FreshGrammar.Typ.unknown(Internal),
          List.init(n, ~f=_ => E.tuple([])),
        )
      ),
    ),
    (
      "lists of holes",
      many(n =>
        E.list_lit(
          ~ty=Language.IdTagged.FreshGrammar.Typ.unknown(Internal),
          List.init(n, ~f=_ => E.empty_hole()),
        )
      ),
    ),
    (
      "lists of functions",
      many(n =>
        E.list_lit(
          ~ty=Language.IdTagged.FreshGrammar.Typ.unknown(Internal),
          List.init(9, ~f=i => fn(i == 8 ? n : i)),
        )
      ),
    ),
    (
      "records",
      many(n =>
        E.tuple_entries([
          E.labeled("a", E.int(1)),
          E.labeled(sprintf("b%d", n), E.string("same")),
        ])
      ),
    ),
    (
      "nested lists",
      many(n =>
        E.list_lit(
          ~ty=Language.IdTagged.FreshGrammar.Typ.unknown(Internal),
          [
            E.list_lit(
              ~ty=Language.IdTagged.FreshGrammar.Typ.unknown(Internal),
              List.init(n, ~f=E.int),
            ),
            E.list_lit(
              ~ty=Language.IdTagged.FreshGrammar.Typ.unknown(Internal),
              List.init(300 - n, ~f=E.int),
            ),
          ],
        )
      ),
    ),
  ];
  let prints = () =>
    List.map(families(), ~f=((name, values)) =>
      (name, List.map(values, ~f=fingerprint))
    );
  List.iter(prints(), ~f=((name, prints)) =>
    check(
      int,
      name,
      300,
      List.length(List.dedup_and_sort(prints, ~compare=Int.compare)),
    )
  );
  check(
    list(pair(string, list(int))),
    "values made afresh share theirs",
    prints(),
    prints(),
  );
};

/* Every row fits the width, at any width, for every value. */
let test_rows_fit_width = () =>
  List.iter(
    [
      beds,
      squares(60),
      squares(600),
      tree,
      nested_long,
      wide_tuple,
      root_leaf,
    ],
    ~f=code => {
      let (v, u) = sampled(code);
      List.iter([min_width, 24, 32, 40, 50, 64, 80, 110], ~f=width =>
        List.iter(show(~u, ~width, v), ~f=l =>
          if (Util.Unicode.length(l) > width) {
            failf(
              "%d-column row is %d wide: %s",
              width,
              Util.Unicode.length(l),
              l,
            );
          }
        )
      );
    },
  );

/* The fit never needs more rows than the cap (from 3 rows up). */
let test_fit_within_cap = () =>
  List.iter(
    [
      beds,
      squares(60),
      squares(600),
      tree,
      nested_long,
      wide_tuple,
      root_leaf,
    ],
    ~f=code => {
      let (v, u) = sampled(code);
      List.iter(
        [3, 5, 8, 12, 15, 20, 30],
        ~f=rows => {
          let n = List.length(show(~u, ~rows, v));
          if (n > rows) {
            failf("cap %d, %d rows", rows, n);
          };
        },
      );
    },
  );

/* What a value's shape in the evaluator says about whether it folds. */
let test_folding_forms = () => {
  let opener = code => List.hd_exn(show_sample(~width=30, code));
  let word = {|"the quick brown fox jumps"|};
  List.iter(
    [
      (
        "a module",
        "{",
        {|module M = {let xs = [1, 2, 3, 4, 5, 6, 7, 8]; let y = 1} in ^^probe(M)|},
      ),
      (
        "a constructor missing an argument",
        "Node(",
        sprintf(
          {|type T = + Node(Int, String, String) in ^^probe(Node(_, %s, %s))|},
          word,
          word,
        ),
      ),
      (
        "a builtin function missing an argument",
        "string_sub(",
        sprintf("^^probe(string_sub(%s, _, 1))", word),
      ),
    ],
    ~f=((name, expected, code)) =>
    check(string, name, expected, opener(code))
  );
  let bindings =
    value(
      {|module M = {let xs = [1, 2, 3]; let s = "the quick brown fox jumps"; module N = {let z = (1111111111, 2222222222)}} in ^^probe(M)|},
    );
  check_lines(
    "the bindings of a module",
    [
      "{",
      "  let xs = [1, 2, 3];",
      "  let s = \"the quick bro…\";",
      "  module N = {let z = (…)}",
      "}",
    ],
    show(~width=27, ~rows=5, bindings),
  );
  check_lines(
    "one of them opened",
    [
      "{",
      "  let xs = [1, 2, 3];",
      "  let s = \"the quick brown fox jumps\";",
      "  module N = {let z = (…)}",
      "}",
    ],
    show(
      ~width=27,
      ~rows=5,
      ~folds=set(path([step(Module, ~name="s")]), true),
      bindings,
    ),
  );
  check_lines(
    "the module folded",
    ["{let xs = [1, 2, 3]; …+2}"],
    show(~width=27, ~folds=set(path([], ~part=Module), false), bindings),
  );
  check(
    string,
    "the missing argument keeps its place",
    "  _,",
    List.nth_exn(
      show_sample(
        ~width=30,
        sprintf(
          {|type T = + Node(Int, String, String) in ^^probe(Node(_, %s, %s))|},
          word,
          word,
        ),
      ),
      1,
    ),
  );
  check(
    int,
    "an indeterminate list has no brackets to fold at",
    0,
    List.length(
      List.filter(
        show(value("^^probe([1, 2] @ ? @ [3])")),
        ~f=String.is_suffix(~suffix="["),
      ),
    ),
  );
};

/* ===== Properties, over values nested up to three deep ===== */

/* An item's name is its label, or "_" if it is marked as having none. */
type value =
  | Leaf(Language.Exp.t)
  | Group(
      [
        | `List
        | `Tuple
        | `Ctor(string)
        | `Module
      ],
      list((option(string), value)),
    );

let rec to_exp = (v: value): Language.Exp.t => {
  open Language.IdTagged.FreshGrammar.Exp;
  let item = ((name, v)): Language.TupleEntry.t(Language.Exp.t) =>
    switch (name) {
    | Some("_") =>
      labeled'(
        Language.IdTagged.FreshGrammar.Label.explicit_non_label(),
        to_exp(v),
      )
    | Some(l) => labeled(l, to_exp(v))
    | None => Unlabeled(to_exp(v))
    };
  switch (v) {
  | Leaf(e) => e
  | Group(`List, items) =>
    list_lit(
      ~ty=Language.IdTagged.FreshGrammar.Typ.unknown(Internal),
      List.map(items, ~f=((_, v)) => to_exp(v)),
    )
  | Group(`Tuple, items) => tuple_entries(List.map(items, ~f=item))
  | Group(`Ctor(name), items) =>
    ap(
      Forward,
      constructor(name, None),
      tuple_entries(List.map(items, ~f=item)),
    )
  | Group(`Module, items) =>
    module_(
      List.map(items, ~f=((name, v)) =>
        Language.Mod.fresh(ModVal(Option.value_exn(name), to_exp(v)))
      ),
    )
  };
};

let part_of =
  fun
  | Leaf(_) => None
  | Group(`List, _) => Some(List)
  | Group(`Tuple, _) => Some(Tuple)
  | Group(`Ctor(name), _) => Some(Ctor(name))
  | Group(`Module, _) => Some(Module);

let label_of = ((name, _)) =>
  Option.filter(name, ~f=name => !String.equal(name, "_"));

let same_label = (a, b) =>
  Option.equal(String.equal, label_of(a), label_of(b));

/* Each part's path, with its number of items. */
let rec parts = (~steps=[], v: value): list((path, int)) => {
  let part = part_of(v);
  let key = path(steps, ~part?);
  switch (v, part) {
  | (Leaf(_), _)
  | (_, None) => [(key, 0)]
  | (Group(_, items), Some(through)) => [
      (key, List.length(items)),
      ...List.concat_mapi(
           items,
           ~f=(i, item) => {
             let nth = List.count(List.take(items, i), ~f=same_label(item));
             let name = label_of(item);
             parts(
               ~steps=steps @ [step(through, ~name?, ~nth)],
               snd(item),
             );
           },
         ),
    ]
  };
};

let gen_leaf: QCheck.Gen.t(value) = {
  open QCheck.Gen;
  module E = Language.IdTagged.FreshGrammar.Exp;
  oneof([
    map(n => Leaf(E.int(n)), 0 -- 99999),
    map(
      s => Leaf(E.string(s)),
      string_size(
        ~gen=oneof([char_range('a', 'z'), return(' ')]),
        0 -- 40,
      ),
    ),
  ]);
};

/* Few, so that a tuple often has one twice, which is an error. */
let gen_label = QCheck.Gen.oneof_list(["f0", "f1", "f2", "f3", "two words"]);
let gen_name =
  QCheck.Gen.(
    oneof_weighted([
      (6, map(Option.some, gen_label)),
      (1, return(None)),
      (1, return(Some("_"))),
    ])
  );

let gen_value: QCheck.Gen.t(value) = {
  open QCheck.Gen;
  let leaf = gen_leaf;
  let rec group = depth => {
    let part = depth == 1 ? leaf : oneof([leaf, group(depth - 1)]);
    let unnamed = map(v => (None, v));
    oneof([
      map(vs => Group(`List, vs), list_size(1 -- 20, unnamed(leaf))),
      map(vs => Group(`List, vs), list_size(1 -- 5, unnamed(part))),
      map(vs => Group(`Tuple, vs), list_size(2 -- 5, unnamed(part))),
      /* the first has a label, as a tuple of one item needs it */
      map2(
        ((name, v), vs) => Group(`Tuple, [(Some(name), v), ...vs]),
        pair(gen_label, part),
        list_size(0 -- 5, pair(gen_name, part)),
      ),
      map2(
        (name, vs) => Group(`Ctor(name), vs),
        oneof_list(["Node", "Fork"]),
        list_size(2 -- 4, unnamed(part)),
      ),
      map(
        vs => Group(`Module, vs),
        list_size(
          1 -- 4,
          pair(map(Option.some, oneof_list(["f0", "f1", "M"])), part),
        ),
      ),
    ]);
  };
  int_range(1, 3) >>= group;
};

let print_value = v =>
  u.exp_to_seg(~inline=true, to_exp(v)) |> u.seg_to_string;

/* A value in a drawer of some width and height. */
let property = (name, ~quick, ~narrowest, holds) =>
  QuickAndSlow.law(
    ~quick,
    ~count=300,
    name,
    QCheck.make(
      ~print=
        ((v, width, rows)) =>
          sprintf("%s\nin %d columns, %d rows", print_value(v), width, rows),
      QCheck.Gen.(triple(gen_value, narrowest -- 100, 3 -- 30)),
    ),
    ((v, width, rows)) =>
    holds(
      v,
      folds => layout(u, to_exp(v), ~width, ~rows, ~folds),
      width,
      rows,
    )
  );

/* The groups and leaves that fold or open, with whether each is open, from
   top to bottom. */
let rec heads = (o: out): list((path, bool)) =>
  switch (o) {
  | Row(_, Summary(key, _), _) => [(key, false)]
  | Row(_, Pretty(key, _, _) | Cut(key, _), _) =>
    can_fold_leaf(key) ? [(key, true)] : []
  | Row(_, Text(_) | More(_), _)
  | Packed(_) => []
  | Block(b) => [(b.key, true), ...List.concat_map(b.kids, ~f=heads)]
  };

let rec counts = (o: out): int =>
  switch (o) {
  | Row(_, More(_), _) => 1
  | Row(_, Text(_) | Summary(_) | Pretty(_) | Cut(_), _) => 0
  | Packed(rows) =>
    List.count(
      List.concat(rows),
      ~f=
        fun
        | PackedMore(_) => true
        | Item(_) => false,
    )
  | Block(b) => List.sum((module Int), b.kids, ~f=counts)
  };

let rec blocks = (o: out): list(block) =>
  switch (o) {
  | Row(_)
  | Packed(_) => []
  | Block(b) => [b, ...List.concat_map(b.kids, ~f=blocks)]
  };

/* The bodies of the rows, without the indentation around them. */
let rec bodies = (o: out): list(body) =>
  switch (o) {
  | Row(_, body, _) => [body]
  | Block(b) => List.concat_map(b.kids, ~f=bodies)
  | Packed(rows) =>
    List.concat_map(
      List.concat(rows),
      ~f=
        fun
        | Item(s) => [Text(lazy(s))]
        | PackedMore(key, hidden, next) => [More(key, hidden, next)],
    )
  };

let rec replace = (key, row: out, o: out): out =>
  switch (o) {
  | Block(b) when equal_path(b.key, key) => row
  | Block(b) =>
    Block({
      ...b,
      kids: List.map(b.kids, ~f=replace(key, row)),
    })
  | Row(_)
  | Packed(_) => o
  };

let rec summary_at = (key, o: out): option(string) =>
  switch (o) {
  | Row(_, Summary(k, t), _) =>
    equal_path(k, key) ? Some(Lazy.force(t)) : None
  | Row(_, Text(_) | Pretty(_) | Cut(_) | More(_), _)
  | Packed(_) => None
  | Block(b) => List.find_map(b.kids, ~f=summary_at(key))
  };

let same_lines = (a, b) => List.equal(String.equal, lines(a), lines(b));

/* Comparing two paths stops where they share steps, so a deep value costs
   little only if its parts share theirs, from one layout to the next. */
let test_parts_share_steps = () => {
  let (v, u) = sampled(tree);
  let at = rows => blocks(layout(u, v, ~width=80, ~rows, ~folds=no_folds));
  let (low, tall) = (at(20), at(100));
  check(bool, "some blocks in both", true, List.length(low) > 2);
  List.iter(low, ~f=b =>
    check(
      bool,
      "one path in both layouts",
      true,
      List.exists(tall, ~f=other => phys_equal(b.key.up, other.key.up)),
    )
  );
  List.iter(tall, ~f=b =>
    List.iter(List.concat_map(b.kids, ~f=blocks), ~f=kid =>
      check(
        bool,
        "a part's steps end in its group's",
        true,
        List.length(kid.key.up) > List.length(b.key.up)
        && phys_equal(
             List.drop(
               kid.key.up,
               List.length(kid.key.up) - List.length(b.key.up),
             ),
             b.key.up,
           ),
      )
    )
  );
};

/* The least width of each row, one for each of `lines`: a label is never cut,
   nor the name of a constructor that opens, so that much stays, however narrow
   the drawer. All else can shorten, to an ellipsis. */
let rec least_widths = (~indent=0, o: out): list(int) => {
  let width = Util.Unicode.length;
  switch (o) {
  | Row(label, Summary(_), suffix) => [
      indent + width(prefix(label) ++ ellipsis ++ suffix),
    ]
  | Row(_, (Text(_) | Pretty(_) | Cut(_) | More(_)) as body, _) =>
    List.map(String.split_lines(body_text(body)), ~f=_ => 0)
  | Packed(rows) => List.map(rows, ~f=_ => 0)
  | Block(b) =>
    [indent + width(prefix(b.label) ++ b.opener)]
    @ List.concat_map(b.kids, ~f=least_widths(~indent=indent + 2))
    @ List.map(Option.to_list(b.closer), ~f=_ => 0)
  };
};

/* No row is wider than the drawer, unless what stays of it is: then it is no
   wider than that. */
let within_width = (~width, o: out): bool =>
  switch (
    List.for_all2(lines(o), least_widths(o), ~f=(l, least) =>
      Util.Unicode.length(l) <= max(width, least)
    )
  ) {
  | Ok(within) =>
    within
    || QCheck.Test.fail_reportf(
         "a row is too wide:\n%s",
         String.concat(~sep="\n", lines(o)),
       )
  | Unequal_lengths => false
  };

let fits_drawer =
  property(
    "a layout stays within its rows, and its width but for names",
    ~quick=10,
    ~narrowest=min_width,
    (_, at, width, cap) => {
      let o = at(no_folds);
      rows(o) <= cap
      && List.length(lines(o)) == rows(o)
      && within_width(~width, o);
    },
  );

/* Found by the law above, when it had no exception. */
let test_name_wider_than_drawer = () => {
  let (v, u) =
    sampled(
      {|type T = + Node(Int, Int) in ^^probe((`two words` = Node(38654, 88110), `six words` = 79332, f1 = 76082))|},
    );
  let o = layout(u, v, ~width=20, ~rows=26, ~folds=no_folds);
  check_lines(
    "the label and the constructor are whole, one column past the drawer",
    [
      "(",
      "  `two words` = Node(",
      "    38654,",
      "    88110",
      "  ),",
      "  `six words` = …,",
      "  f1 = 76082",
      ")",
    ],
    lines(o),
  );
  check(bool, "and no other row", true, within_width(~width=20, o));
};

/* Found by the law above in a long run: two columns are left for the group. */
let test_group_with_no_room = () => {
  let v =
    value({|^^probe(((`two words` = (38654, 88110), f1 = 76082), 79332))|});
  let o = layout(u, v, ~width=21, ~rows=7, ~folds=no_folds);
  check_lines(
    "brackets go when only the ellipsis has room",
    [
      "(",
      "  (",
      "    `two words` = …,",
      "    f1 = 76082",
      "  ),",
      "  79332",
      ")",
    ],
    lines(o),
  );
};

let test_one_col_leaf_past_width_is_not_summary = () => {
  let v =
    value({|^^probe((very_long_field_name_exceeding_twenty = 1, b = 2))|});
  let o = layout(u, v, ~width=20, ~rows=15, ~folds=no_folds);
  check_lines(
    "one-column leaf prints whole",
    ["(", "  very_long_field_name_exceeding_twenty = 1,", "  b = 2", ")"],
    lines(o),
  );
  let summaries =
    switch (o) {
    | Block(b) =>
      List.filter_map(
        b.kids,
        ~f=
          fun
          | Row(label, Summary(_, _), _) => Some(label)
          | _ => None,
      )
    | _ => fail("expected open tuple block")
    };
  check(
    list(option(string)),
    "a leaf shown in full is Text, not a clickable Summary",
    [],
    summaries,
  );
};

let unfolded_is_whole =
  property(
    "unfolding everything shows the whole value",
    ~quick=10,
    ~narrowest=min_width,
    (v, at, _, _) => {
      let squash = String.filter(~f=c => !Char.is_whitespace(c));
      let o =
        at({
          opened: List.map(parts(v), ~f=((key, _)) => (key, true)),
          shown: parts(v),
        });
      String.equal(
        squash(String.concat(lines(o))),
        squash(print_value(v)),
      );
    },
  );

/* From 40 columns, a line three groups in has room for any head. */
let fold_keeps_head =
  property(
    "folding a group changes its rows alone, to one with its label and head",
    ~quick=10,
    ~narrowest=40,
    (_, at, width, _) => {
      let o = at(no_folds);
      List.for_all(
        blocks(o),
        ~f=({ key, label, opener, closer, suffix, _ }) => {
          let folded = at(set(key, false));
          switch (summary_at(key, folded)) {
          | None => false
          | Some(s) =>
            String.is_prefix(s, ~prefix=opener)
            && Option.exists(closer, ~f=c => String.is_suffix(s, ~suffix=c))
            && List.for_all(lines(folded), ~f=l =>
                 Util.Unicode.length(l) <= width
               )
            && same_lines(
                 folded,
                 replace(key, Row(label, Summary(key, lazy(s)), suffix), o),
               )
          };
        },
      );
    },
  );

let fold_and_back =
  property(
    "a fold opened or folded and then put back leaves the layout as it was",
    ~quick=10,
    ~narrowest=min_width,
    (_, at, _, _) => {
      let o = at(no_folds);
      List.for_all(
        heads(o),
        ~f=((key, is_open)) => {
          let state = o => List.Assoc.find(heads(o), key, ~equal=equal_path);
          Option.equal(
            Bool.equal,
            state(at(set(key, !is_open))),
            Some(!is_open),
          )
          && same_lines(at(set(key, is_open)), o);
        },
      );
    },
  );

/* ===== What the samples of a probe share ===== */

module E = Language.IdTagged.FreshGrammar.Exp;

/* The way to each part, as it is read in the outline with everything open: the
   label of each item and its number among those with the same, and the bracket that each opens with. */
let trails = (v: value): list((list((string, string)), path)) => {
  let rec go = (trail, name, o: out) =>
    switch (o) {
    | Row(_, Summary(key, _) | Pretty(key, _, _) | Cut(key, _), _) => [
        (trail @ [(name, "")], key),
      ]
    | Row(_, Text(_) | More(_), _)
    | Packed(_) => []
    | Block(b) =>
      let trail = trail @ [(name, b.opener)];
      let label = (
        fun
        | Row(label, _, _) => label
        | Block(b) => b.label
        | Packed(_) => None
      );
      let labels =
        List.map(b.kids, ~f=kid =>
          switch (label(kid)) {
          | Some("_")
          | None => ""
          | Some(l) => l
          }
        );
      let kids =
        List.concat_mapi(
          b.kids,
          ~f=(i, kid) => {
            let l = List.nth_exn(labels, i);
            let nth = List.count(List.take(labels, i), ~f=String.equal(l));
            go(trail, sprintf("%s %d", l, nth), kid);
          },
        );
      [(trail, b.key), ...kids];
    };
  /* Open every group and expand every `…+N` using the paths the outline itself
     emits, rather than `parts(v)`, so a broken path still opens its block and
     fails the trail check instead of leaving the root folded. */
  let rec more_of = (o: out): list((path, int)) =>
    switch (o) {
    | Row(_, More(key, _, next), _) => [(key, next)]
    | Row(_, Text(_) | Summary(_) | Pretty(_) | Cut(_), _) => []
    | Packed(rows) =>
      List.filter_map(
        List.concat(rows),
        ~f=
          fun
          | PackedMore(key, _, next) => Some((key, next))
          | Item(_) => None,
      )
    | Block(b) => List.concat_map(b.kids, ~f=more_of)
    };
  let exp = to_exp(v);
  let rec expand = (folds: folds): out => {
    let o = layout(u, exp, ~width=0, ~rows=1, ~folds);
    let shut =
      List.filter_map(heads(o), ~f=((key, is_open)) =>
        is_open ? None : Some((key, true))
      );
    let more = more_of(o);
    switch (shut, more) {
    | ([], []) => o
    | _ =>
      expand({
        opened: folds.opened @ shut,
        shown: folds.shown @ more,
      })
    };
  };
  /* no column: so nothing is on the line of what it is in, without a path */
  expand(no_folds) |> go([], "");
};

/* A value of the same shape: labeled entries in another order, and longer
   lists. */
let rec reshaped = (v: value): QCheck.Gen.t(value) => {
  open QCheck.Gen;
  let items = vs =>
    flatten_list(
      List.map(vs, ~f=((name, v)) => map(v => (name, v), reshaped(v))),
    );
  switch (v) {
  | Leaf(_) => return(v)
  | Group(`List, vs) =>
    let more =
      list_size(0 -- 20, map(n => (None, Leaf(E.int(n))), 0 -- 99999));
    map2((vs, more) => Group(`List, vs @ more), items(vs), more);
  | Group(`Tuple, vs) =>
    items(vs)
    >>= (
      vs => {
        /* those with the same label, or without one, stay in order */
        let next = (left, item) => {
          let (before, rest) =
            List.split_while(left, ~f=other => !same_label(item, other));
          (before @ List.drop(rest, 1), List.hd_exn(rest));
        };
        map(
          shuffled =>
            Group(`Tuple, snd(List.fold_map(shuffled, ~init=vs, ~f=next))),
          shuffle_list(vs),
        );
      }
    )
  | Group((`Ctor(_) | `Module) as kind, vs) =>
    map(vs => Group(kind, vs), items(vs))
  };
};

/* Another value like it: shorter lists, fields added and removed, and leaves
   where it has something else. */
let rec altered = (v: value): QCheck.Gen.t(value) => {
  open QCheck.Gen;
  let some_dropped = vs =>
    map(
      drops =>
        List.zip_exn(vs, drops)
        |> List.filter_map(~f=((item, drop)) => Option.some_if(!drop, item)),
      flatten_list(List.map(vs, ~f=_ => map(n => n == 0, 0 -- 3))),
    );
  /* one stays, and two in a tuple whose first may have no label */
  let fewer = (least, vs) => {
    let (kept, rest) = List.split_n(vs, least);
    map(rest => kept @ rest, some_dropped(rest));
  };
  let items = vs =>
    flatten_list(
      List.map(vs, ~f=((name, v)) => map(v => (name, v), altered(v))),
    );
  let same =
    switch (v) {
    | Leaf(_) => return(v)
    | Group(`List, vs) =>
      items(vs) >>= fewer(1) |> map(vs => Group(`List, vs))
    | Group(`Tuple, vs) =>
      map2(
        (vs, more) => Group(`Tuple, vs @ more),
        items(vs) >>= fewer(2),
        list_size(0 -- 2, pair(gen_name, gen_leaf)),
      )
    | Group((`Ctor(_) | `Module) as kind, vs) =>
      map(vs => Group(kind, vs), items(vs))
    };
  oneof_weighted([(8, same), (1, gen_leaf)]);
};

let two_samples = (name, ~quick, gen, holds) =>
  QuickAndSlow.law(
    ~quick,
    ~count=300,
    name,
    QCheck.make(
      ~print=
        ((a, b)) => sprintf("%s\n%s", print_value(a), print_value(b)),
      gen,
    ),
    holds,
  );

let gen_reshaped =
  QCheck.Gen.(gen_value >>= (v => map(w => (v, w), reshaped(v))));

/* Values that have nothing to do with each other, or much. */
let gen_pair =
  QCheck.Gen.(
    oneof([
      pair(gen_value, gen_value),
      gen_reshaped,
      gen_reshaped >>= (((v, w)) => map(w => (v, w), altered(w))),
    ])
  );

let same_path_is_same_trail =
  two_samples(
    "two samples have a path in common just where they agree from the top",
    ~quick=10,
    gen_pair,
    ((a, b)) => {
      let (in_a, in_b) = (trails(a), trails(b));
      List.for_all(in_a, ~f=((trail, key)) =>
        List.for_all(in_b, ~f=((trail', key')) =>
          Bool.equal(Poly.equal(trail, trail'), equal_path(key, key'))
        )
      );
    },
  );

let same_shape_has_all_paths =
  two_samples(
    "a sample of the same shape has every path, in whatever order and length",
    ~quick=10,
    gen_reshaped,
    ((a, b)) => {
      let in_b = trails(b);
      List.for_all(trails(a), ~f=((_, key)) =>
        List.exists(in_b, ~f=((_, key')) => equal_path(key, key'))
      );
    },
  );

/* The outline without what is at the path. */
let rec without = (key, o: out): out =>
  switch (o) {
  | Row(_, Summary(k, _) | Pretty(k, _, _) | Cut(k, _), _)
      when equal_path(k, key) =>
    Packed([])
  | Block(b) when equal_path(b.key, key) => Packed([])
  | Block(b) =>
    Block({
      ...b,
      kids: List.map(b.kids, ~f=without(key)),
    })
  | Row(_)
  | Packed(_) => o
  };

/* What each click on the outline sets. */
let rec clicks = (o: out): list((path, folds)) => {
  let shows = (key, n) => (
    key,
    {
      opened: [],
      shown: [(key, n)],
    },
  );
  switch (o) {
  | Row(_, More(key, _, next), _) => [shows(key, next)]
  | Row(_, Summary(key, _), _) => [(key, set(key, true))]
  | Row(_, Pretty(key, _, _) | Cut(key, _), _) => [
      (key, set(key, false)),
    ]
  | Row(_, Text(_), _) => []
  | Packed(rows) =>
    List.filter_map(
      List.concat(rows),
      ~f=
        fun
        | PackedMore(key, _, next) => Some(shows(key, next))
        | Item(_) => None,
    )
  | Block(b) => [
      (b.key, set(b.key, false)),
      ...List.concat_map(b.kids, ~f=clicks),
    ]
  };
};

let click_changes_its_place =
  two_samples(
    "a click in one sample changes another only at the same place",
    ~quick=10,
    gen_pair,
    ((a, b)) => {
      let at = (v, folds) =>
        layout(u, to_exp(v), ~width=40, ~rows=8, ~folds);
      let before = at(b, no_folds);
      let (in_a, in_b) = (trails(a), trails(b));
      /* the place in b that one gets to as to the click's place in a: found
         by the trail, so that a wrong path shows */
      let place = key => {
        List.find(in_a, ~f=((_, key')) => equal_path(key, key'))
        |> Option.bind(~f=((trail, _)) =>
             List.Assoc.find(in_b, trail, ~equal=Poly.equal)
           );
      };
      List.for_all(
        clicks(at(a, no_folds)),
        ~f=((key, folds)) => {
          let after = at(b, folds);
          let rest = o =>
            Option.fold(place(key), ~init=o, ~f=(o, key) =>
              without(key, o)
            );
          same_lines(rest(before), rest(after));
        },
      );
    },
  );

/* The samples behind a `?`, from the question that this answers. */
let test_samples_of_other_shapes = () => {
  let long = {|["a string that needs a row", "and another that needs one"]|};
  let list = sprintf("[1, 2, %s]", long);
  let record = sprintf("(first = 1, second = %s)", long);
  let swapped = sprintf("(second = %s, first = 1)", long);
  let at = (code, folds) =>
    show(~width=40, ~folds, value(sprintf("^^probe(%s)", code)));
  let second = path([step(Tuple, ~name="second")], ~part=List);
  let check_change = (msg, changes, code, key) =>
    check(
      bool,
      msg,
      changes,
      !
        List.equal(
          String.equal,
          at(code, no_folds),
          at(code, set(key, false)),
        ),
    );
  let item = path([step(List, ~nth=2)], ~part=List);
  check_change("item 2 folds", true, list, item);
  check_change("and no field of a record", false, record, item);
  check_change("the field folds", true, record, second);
  check_change("also where it is first", true, swapped, second);
  check_change("and no item", false, list, second);
  check_change("a whole list", true, list, root_list);
  check_change("is no whole record", false, record, root_list);
  check_lines(
    "folded, the field is a summary in its own place",
    ["(", {|  second = ["a string that need…", …+1],|}, "  first = 1", ")"],
    at(swapped, set(second, false)),
  );
};

/* Entries that no label tells apart have paths of their own. */
let test_paths_of_like_entries = () => {
  let keys = entries =>
    E.tuple_entries(entries)
    |> layout(
         u,
         _,
         ~width=0,
         ~rows=15,
         ~folds=set(path([], ~part=Tuple), true),
       )
    |> heads
    |> List.map(~f=fst);
  let v = E.int(10);
  let named = l => E.labeled(l, v);
  let bare =
    E.labeled'(Language.IdTagged.FreshGrammar.Label.explicit_non_label(), v);
  let entry = (~name=?, nth) => path([step(Tuple, ~name?, ~nth)]);
  let tuple = path([], ~part=Tuple);
  check(
    list(path_t),
    "without a label, by number among those, marked as such or not",
    [tuple, entry(0), entry(0, ~name="a"), entry(1), entry(2)],
    keys([bare, named("a"), Unlabeled(v), bare]),
  );
  check(
    list(path_t),
    "with the same one, which is an error, by number too",
    [tuple, entry(0, ~name="a"), entry(1, ~name="a")],
    keys([named("a"), named("a")]),
  );
};

module H = Virtual_dom_test_helpers.Node_helpers;

let attr = (node: H.t, name): option(string) =>
  switch (node) {
  | Element({ attributes, _ }) =>
    List.Assoc.find(attributes, name, ~equal=String.equal)
  | Text(_)
  | Widget => None
  };

/* The heads of [code]'s drawer that Tab can stop at, each with its path and
   aria-expanded, and what Enter, Space and other keys on each one do. */
let test_heads_by_keyboard = () => {
  let calls = ref([]);
  let call = s => Ui_effect.of_sync_fun(() => calls := [s, ...calls^], ());
  let drawer = (~tabbable, code, ~rows) =>
    ValueOutlineView.mk(
      ~read_only=false,
      ~tabbable,
      ~on_key=() => call("select"),
      ~on_fold=(key, b) => call(sprintf("fold %s %b", show_path(key), b)),
      ~on_show=(key, n) => call(sprintf("show %s %d", show_path(key), n)),
      ~view_seg=_ => Virtual_dom.Vdom.Node.none,
      ValueOutline.whole(
        layout(u, value(code), ~width=40, ~rows, ~folds=no_folds),
      ),
    )
    |> H.unsafe_convert_exn;
  let fire = (~event="onkeydown", ~held="", node, key): list(string) => {
    calls := [];
    let js = Js_of_ocaml.Js.Unsafe.inject;
    let is_held = name => (
      name,
      js(Js_of_ocaml.Js.bool(String.equal(name, held))),
    );
    let ignore = js(Js_of_ocaml.Js.wrap_callback(() => ()));
    /* an element with nothing around it to take the focus */
    let detached =
      Js_of_ocaml.Js.Unsafe.obj([|
        (
          "closest",
          js(Js_of_ocaml.Js.wrap_callback(_ => Js_of_ocaml.Js.null)),
        ),
      |]);
    /* User_actions.keydown leaves `key` empty, which Key.mk reads */
    H.trigger(
      node,
      ~event_name=event,
      ~extra_fields=[
        ("key", js(Js_of_ocaml.Js.string(key))),
        ("code", js(Js_of_ocaml.Js.string(""))),
        ("currentTarget", detached),
        is_held("shiftKey"),
        is_held("ctrlKey"),
        is_held("altKey"),
        is_held("metaKey"),
        ("preventDefault", ignore),
        ("stopPropagation", ignore),
      ],
    );
    List.rev(calls^);
  };
  let press = (node, key) => fire(node, key);
  let stops = H.select(_, ~selector="[tabindex=\"0\"]");
  let describe = node => (
    attr(node, "aria-expanded"),
    press(node, "Enter"),
    press(node, " "),
    press(node, "ArrowRight"),
  );
  let row = list(string);
  let stop = pair(option(string), triple(row, row, row));
  let check_stops = (msg, expected, node) =>
    check(
      list(stop),
      msg,
      expected,
      List.map(
        stops(node),
        ~f=n => {
          let (expanded, enter, space, arrow) = describe(n);
          (expanded, (enter, space, arrow));
        },
      ),
    );
  let acts = (s): (list(string), list(string), list(string)) => (
    ["select", s],
    ["select", s],
    [],
  );
  let folded = {|^^probe([(a=1, b="long enough to need its own row"), (a=2, b="long enough to need its own row")])|};
  let fold = (key, b) => sprintf("fold %s %b", show_path(key), b);
  let record = nth => path([step(List, ~nth)], ~part=Tuple);
  check_stops(
    "the open list, then its two folded records",
    [
      (Some("true"), acts(fold(root_list, false))),
      (Some("false"), acts(fold(record(0), true))),
      (Some("false"), acts(fold(record(1), true))),
    ],
    drawer(~tabbable=true, folded, ~rows=5),
  );
  let click = held =>
    fire(
      ~event="onclick",
      ~held,
      List.nth_exn(stops(drawer(~tabbable=true, folded, ~rows=5)), 1),
      "",
    );
  check(
    row,
    "a click opens a record",
    [fold(record(0), true)],
    click(""),
  );
  List.iter(["shiftKey", "ctrlKey", "altKey", "metaKey"], ~f=held =>
    check(row, "not with " ++ held, [], click(held))
  );
  check(
    int,
    "no stops in the drawer of a probe that isn't indicated",
    0,
    List.length(stops(drawer(~tabbable=false, folded, ~rows=5))),
  );
  let counts =
    H.select(
      drawer(~tabbable=true, squares(600), ~rows=8),
      ~selector=".more",
    );
  check(
    bool,
    "a count shows more by Enter",
    true,
    List.exists(counts, ~f=n =>
      List.exists(press(n, "Enter"), ~f=String.is_prefix(~prefix="show"))
    ),
  );
};

/* A head that is only a caret, which readers don't say, has a name. */
let test_caret_names = () => {
  let v = value(sprintf("^^probe([1, %s])", long_string));
  let node =
    ValueOutlineView.mk(
      ~read_only=false,
      ~tabbable=true,
      ~on_key=() => Ui_effect.Ignore,
      ~on_fold=(_, _) => Ui_effect.Ignore,
      ~on_show=(_, _) => Ui_effect.Ignore,
      ~view_seg=_ => Virtual_dom.Vdom.Node.none,
      ValueOutline.whole(
        layout(
          u,
          v,
          ~width=40,
          ~rows=15,
          ~folds=set(path([step(List, ~nth=1)]), true),
        ),
      ),
    )
    |> H.unsafe_convert_exn;
  let of_all = (selector, name) =>
    List.map(H.select(node, ~selector), ~f=attr(_, name));
  check(
    list(option(string)),
    "the list, by its bracket, and the string",
    [None, Some("Fold item 2")],
    of_all("[role=\"button\"]", "aria-label"),
  );
  check(
    list(option(string)),
    "carets",
    [Some("true"), Some("true")],
    of_all(".fold-caret", "aria-hidden"),
  );
};

let tab_stops =
  property(
    "Tab stops once at each fold and count, from top to bottom",
    ~quick=10,
    ~narrowest=min_width,
    (_, at, _, _) => {
      let o = at(no_folds);
      let stops =
        ValueOutlineView.mk(
          ~read_only=false,
          ~tabbable=true,
          ~on_key=() => Ui_effect.Ignore,
          ~on_fold=(_, _) => Ui_effect.Ignore,
          ~on_show=(_, _) => Ui_effect.Ignore,
          ~view_seg=_ => Virtual_dom.Vdom.Node.none,
          ValueOutline.whole(o),
        )
        |> H.unsafe_convert_exn
        |> H.select(_, ~selector="[tabindex=\"0\"]");
      let folds =
        List.filter_map(stops, ~f=n =>
          Option.both(
            attr(n, "data-fold-head"),
            Option.map(attr(n, "aria-expanded"), ~f=Bool.of_string),
          )
        );
      List.equal(
        Poly.equal,
        folds,
        List.map(heads(o), ~f=((key, is_open)) =>
          (ValueOutlineView.path_attr(key), is_open)
        ),
      )
      && List.length(stops) == List.length(folds)
      + counts(o);
    },
  );

/* The caret follows the focus to a probe only when a key moved it there. */
let test_focus_indicates_probe = () => {
  let caret_moves = (~indicated, ~by_keyboard) => {
    let moved = ref(false);
    let js = Js_of_ocaml.Js.Unsafe.inject;
    Virtual_dom.Vdom.Node.div(
      ~attrs=[
        Virtual_dom.Vdom.Attr.on_focus_js_of_ocaml(
          ProbeProj.indicate_on_focus(
            ~indicated,
            ~indicate=Ui_effect.of_sync_fun(() => moved := true, ()),
          ),
        ),
      ],
      [],
    )
    |> H.unsafe_convert_exn
    |> H.trigger(
         ~event_name="onfocus",
         ~extra_fields=[
           (
             "currentTarget",
             Js_of_ocaml.Js.Unsafe.obj([|
               (
                 "matches",
                 js(
                   Js_of_ocaml.Js.wrap_callback(_ =>
                     Js_of_ocaml.Js.bool(by_keyboard)
                   ),
                 ),
               ),
             |]),
           ),
         ],
       );
    moved^;
  };
  check(
    bool,
    "Tab to another probe",
    true,
    caret_moves(~indicated=false, ~by_keyboard=true),
  );
  check(
    bool,
    "a press, which moves the caret itself",
    false,
    caret_moves(~indicated=false, ~by_keyboard=false),
  );
  check(
    bool,
    "back to the probe with the caret",
    false,
    caret_moves(~indicated=true, ~by_keyboard=true),
  );
};

/* A long list that the user opens, and then its `…+N` until none is left. */
let opened_list_counts = {
  let key = path([step(Tuple)], ~part=List);
  let gen =
    QCheck.Gen.(
      pair(
        oneof_weighted([
          /* they share rows */
          (3, map(n => List.init(45, ~f=_ => Leaf(E.int(n))), 0 -- 9999)),
          (1, list_size(return(45), gen_leaf)),
        ]),
        min_width -- 45,
      )
    );
  QuickAndSlow.law(
    ~quick=6,
    ~count=100,
    "an opened list shows or counts each item, and counts no single one",
    QCheck.make(
      ~print=((_, width)) => sprintf("in %d columns", width),
      gen,
    ),
    ((items, width))
    /* each length, so that some are just past what is shown at first */
    =>
      List.for_all(
        List.range(15, 46),
        ~f=length => {
          let items = List.take(items, length);
          let unnamed = v => (None, v);
          let v =
            to_exp(
              Group(
                `Tuple,
                [
                  unnamed(Group(`List, List.map(items, ~f=unnamed))),
                  unnamed(Leaf(E.int(1))),
                ],
              ),
            );
          /* in too few rows for the drawer to open it by itself */
          let at = shown =>
            layout(
              u,
              v,
              ~width,
              ~rows=4,
              ~folds={
                opened: [(key, true)],
                shown,
              },
            );
          let rec counted = shown =>
            switch (
              List.find(blocks(at(shown)), ~f=b => equal_path(b.key, key))
            ) {
            /* it is short enough for one line */
            | None => true
            | Some(b) =>
              let (counts, items_shown) =
                List.partition_map(bodies(Block(b)), ~f=body =>
                  switch (body) {
                  | More(_, hidden, next) => First((hidden, next))
                  | Text(_)
                  | Summary(_)
                  | Pretty(_)
                  | Cut(_) => Second()
                  }
                );
              let n = List.length(items_shown);
              switch (counts) {
              | [] => n == List.length(items)
              | [(hidden, next)] =>
                n
                + hidden == List.length(items)
                && hidden > 1
                && next > n
                && counted([(key, next)])
                || QCheck.Test.fail_reportf("%d shown, …+%d", n, hidden)
              | [_, _, ..._] => false
              };
            };
          counted([]);
        },
      )
    );
};

/* ===== Laws over any value, by the full generator ===== */

/* Any expression, in the forms whose parts fold: the generator alone would
   seldom put one inside another. */
let gen_any: QCheck.Gen.t(Language.Exp.t) = {
  open QCheck.Gen;
  /* what an evaluated string can have in it, in code as well */
  let text =
    string_size(
      ~gen=
        oneof([oneof_list(String.to_list("\n\t ()[]{}\"#,;…")), printable]),
      0 -- 12,
    )
    |> map(E.string);
  let any =
    oneof_weighted([
      (4, QCheck.gen(QCheck_Util.arb_exp_full(~size=6, ()))),
      (1, text),
      (
        1,
        map2(
          (a, b) =>
            E.fn(
              Language.IdTagged.FreshGrammar.Pat.var("x"),
              E.let_(Language.IdTagged.FreshGrammar.Pat.var("y"), a, b),
              None,
              None,
            ),
          text,
          text,
        ),
      ),
    ]);
  let name = oneof_list(["a", "crop", "two words", "let", "Upper", "2nd"]);
  let entry = (part): t(Language.TupleEntry.t(Language.Exp.t)) =>
    oneof([
      map(v => Language.Grammar.Unlabeled(v), part),
      map2((l, v) => E.labeled(l, v), name, part),
      map2(
        (l, v) => E.labeled'(l(), v),
        oneof_list([
          () => Language.IdTagged.FreshGrammar.Label.explicit_non_label(),
          () => Language.IdTagged.FreshGrammar.Label.empty_hole(),
          () => Language.IdTagged.FreshGrammar.Label.invalid("1x"),
        ]),
        part,
      ),
    ]);
  let callee =
    oneof_list([E.constructor("Node", None), E.builtin_fun("string_sub")]);
  let no_argument =
    Language.IdTagged.mk_internal(
      [Util.Id.nullary_ap_flag],
      Language.Exp.term_of(E.tuple([])),
    );
  let rec form = depth => {
    let part = depth == 1 ? any : oneof([any, form(depth - 1)]);
    let parts = (least, part) => list_size(least -- 5, part);
    let apply = (f, arg) => E.ap(Forward, f, arg);
    oneof([
      map(
        E.list_lit(~ty=Language.IdTagged.FreshGrammar.Typ.unknown(Internal)),
        parts(0, part),
      ),
      map(E.tuple_entries, parts(0, entry(part))),
      map2(apply, callee, part),
      map2(apply, callee, map(E.tuple_entries, parts(0, entry(part)))),
      map(f => apply(f, no_argument), callee),
      map2(
        (f, es) => Language.Exp.fresh(DeferredAp(f, es)),
        callee,
        parts(0, entry(part)),
      ),
      map(E.parens, part),
    ]);
  };
  oneof([any, 1 -- 3 >>= form]);
};

let drawn = (v: Language.Exp.t) =>
  v |> Language.DHExp.strip_ascriptions |> Language.Exp.strip_projectors;

let pretty_text = (~width, v): string =>
  u.exp_to_seg(~inline=false, drawn(v))
  |> PrettySegment.prettify(~width)
  |> u.seg_to_string;

let any_value = (name, ~quick, ~count, gen, print, holds) =>
  QuickAndSlow.law(
    ~quick,
    ~count,
    name,
    QCheck.make(
      ~print=
        ((v, rest)) =>
          sprintf("%s\n%s", pretty_text(~width=100, v), print(rest)),
      QCheck.Gen.pair(gen_any, gen),
    ),
    holds,
  );

let squash = String.filter(~f=c => !Char.is_whitespace(c));

/* The strings in a value, as printed. squash is blind to a change in them. */
let strings = (v: Language.Exp.t): list(string) => {
  let found = ref([]);
  let _: Language.Exp.t =
    Language.Exp.map_term(
      ~f_exp=
        (continue, e) => {
          switch (Language.Exp.term_of(e)) {
          | Atom(String(s)) => found := ["\"" ++ s ++ "\"", ...found^]
          | _ => ()
          };
          continue(e);
        },
      drawn(v),
    );
  found^;
};

/* The outline has the strings that the printer shows, unchanged. */
let has_strings = (v, ~printed: string, outline: string): bool =>
  List.for_all(strings(v), ~f=s =>
    !String.is_substring(printed, ~substring=s)
    || String.is_substring(outline, ~substring=s)
    || QCheck.Test.fail_reportf("lost: %s\nin: %s", s, outline)
  );

let bodies_text = o =>
  bodies(o) |> List.map(~f=body_text) |> String.concat(~sep="\n");

/* Where prettify's spaces depend on more than the pieces beside them: before
   a semicolon, in the pattern of a rule, and in what a dot follows, which it
   leaves as it was. That ends in a bracket, in the `end` of a form, or in the
   `>` of a type application: no other form closes on its right. */
let odd_spaces = (text): bool =>
  List.exists([";", ").", "].", "}.", "end.", ">.", "=>"], ~f=substring =>
    String.is_substring(text, ~substring)
  );

let whole_line_is_printed =
  any_value(
    "in a wide enough drawer, a value without line breaks is one line, the printer's",
    ~quick=3,
    ~count=1000,
    QCheck.Gen.return(),
    () => "",
    ((v, ())) => {
      let expected = pretty_text(~width=1_000_000, v);
      let actual =
        layout(u, v, ~width=1_000_000, ~rows=15, ~folds=no_folds)
        |> lines
        |> String.concat(~sep="\n");
      /* Some code, such as a `let`, breaks its lines at any width. */
      List.exists(strings(v), ~f=String.mem(_, '\n'))
      || (
        String.mem(expected, '\n') || odd_spaces(expected)
          ? !String.mem(actual, '\n')
            && has_strings(v, ~printed=expected, actual)
            && String.equal(squash(expected), squash(actual))
            || QCheck.Test.fail_reportf(
                 "printer: %s\noutline: %s",
                 expected,
                 actual,
               )
          : String.equal(expected, actual)
            || QCheck.Test.fail_reportf(
                 "printer: %s\noutline: %s",
                 expected,
                 actual,
               )
      );
    },
  );

let one_line_is_prettify =
  any_value(
    "on_one_line is prettify where nothing has to break",
    ~quick=3,
    ~count=1000,
    QCheck.Gen.return(),
    () => "",
    ((v, ())) => {
      let seg = u.exp_to_seg(~inline=false, drawn(v));
      let line = PrettySegment.on_one_line(seg) |> u.seg_to_string;
      let pretty = pretty_text(~width=1_000_000, v);
      let string_breaks = List.exists(strings(v), ~f=String.mem(_, '\n'));
      (string_breaks || !String.mem(line, '\n'))
      && (
        String.mem(pretty, '\n') || odd_spaces(pretty)
          ? String.equal(squash(line), squash(pretty))
          : String.equal(line, pretty)
      )
      || QCheck.Test.fail_reportf("prettify: %s\none line: %s", pretty, line);
    },
  );

/* ===== What two values that print the same have in common ===== */

/* Types whose text says more than their form, among other expressions. */
let gen_noted: QCheck.Gen.t(Language.Exp.t) = {
  open QCheck.Gen;
  module T = Language.IdTagged.FreshGrammar.Typ;
  module TP = Language.IdTagged.FreshGrammar.TPat;
  let hole = map(() => E.empty_hole(), return());
  let part =
    oneof([
      QCheck.gen(QCheck_Util.arb_exp_full(~size=4, ())),
      hole,
      map(E.int, 0 -- 9),
    ]);
  let no_argument = map(f => E.ap(Forward, f, E.tuple([])), part);
  /* as a sample is, which was seen while the program ran */
  let env = Language.Environment.of_list([("k", E.int(0))]);
  let in_environment =
    oneof([
      map(E.closure(env), part),
      map(
        e =>
          E.fix_f(
            Language.IdTagged.FreshGrammar.Pat.var("f"),
            e,
            Some(env),
          ),
        part,
      ),
    ]);
  let multi =
    map(
      es => E.multi_hole(List.map(es, ~f=(e): Language.Any.t => Exp(e))),
      list_size(1 -- 3, part),
    );
  let sum =
    map(
      names =>
        T.sum(
          List.map(names, ~f=c =>
            Language.ConstructorMap.Variant(
              c,
              Language.ConstructorMap.empty_variant_ann,
              None,
            )
          ),
        ),
      list_size(1 -- 3, oneof_list(["A", "B", "C"])),
    );
  let with_sum =
    oneof([
      map2(E.typ_ap, part, sum),
      map2(t => E.ty_alias(TP.var("T"), t), sum, part),
    ]);
  let one = oneof([part, no_argument, in_environment, multi, with_sum]);
  oneof([
    one,
    map(
      E.list_lit(~ty=Language.IdTagged.FreshGrammar.Typ.unknown(Internal)),
      list_size(1 -- 3, one),
    ),
  ]);
};

/* [e] afresh, with ids and notes on its n-th node that notes(n) picks. */
let annotate = (~notes: int => int, e: Language.Exp.t): Language.Exp.t => {
  let count = ref(0);
  let mark = (~flag, continue, t: Language.IdTagged.t(_)) => {
    let note = notes(count^);
    incr(count);
    let t: Language.IdTagged.t(_) = continue(t);
    let ids =
      flag && note mod 2 == 1
        ? [Util.Id.nullary_ap_flag]
        : List.init(1 + note mod 4, ~f=_ => Util.Id.mk());
    let lexeme =
      switch (note mod 7) {
      | 1 => Some("?")
      | 2 => Some("??")
      | 3 => Some("@@")
      | _ => None
      };
    let incomplete =
      switch (note mod 11) {
      | (1 | 2 | 3 | 4) as n => [
          (
            List.nth_exn(ids, min(List.length(ids), 1 + n / 3) - 1),
            Language.IdTagged.IdTag.{
              present: n == 4 ? [1] : [0],
              prefixes: [
                {
                  shard: 1,
                  len: 1,
                  token_id: Util.Id.mk(),
                  debris: n mod 2 == 0 ? Some(Util.Id.mk()) : None,
                },
              ],
            },
          ),
        ]
      | _ => []
      };
    {
      ...t,
      annotation: {
        ...t.annotation,
        ids,
        lexeme,
        incomplete,
      },
    };
  };
  let f = (continue, t) => mark(~flag=false, continue, t);
  Language.Exp.map_term(
    ~f_exp=
      (continue, t) => {
        let flag =
          switch (Language.Exp.term_of(t)) {
          | Tuple([]) => true
          | _ => false
          };
        mark(~flag, continue, t);
      },
    ~f_pat=f,
    ~f_typ=f,
    ~f_tpat=f,
    ~f_rul=f,
    ~f_mod=f,
    ~f_sig=f,
    ~f_mpat=f,
    e,
  );
};

let printed = (e): string =>
  u.exp_to_seg(~inline=true, drawn(e)) |> u.seg_to_string;

/* [e] as another run could make it: with an environment of its own, whose
   other names do not print, nor does the name of a type function. What `k` is
   does print, and [same_k] says whether it is as before. */
let from_another_run = (~same_k, e: Language.Exp.t): Language.Exp.t => {
  let env =
    Language.Environment.of_list([
      ("k", E.int(same_k ? 0 : 1)),
      ("other", E.int(2)),
    ]);
  Language.Exp.map_term(
    ~f_exp=
      (continue, e) => {
        let e = continue(e);
        let term: Language.Exp.term =
          switch (Language.Exp.term_of(e)) {
          | Closure(_, body) => Closure(env, body)
          | FixF(p, body, Some(_)) => FixF(p, body, Some(env))
          | TypFun(tp, body, _) => TypFun(tp, body, Some("other"))
          | term => term
          };
        {
          ...e,
          term,
        };
      },
    e,
  );
};

/* What holds of two values that print the same, though made by two runs. */
let same_in_print = (name, holds) =>
  QuickAndSlow.law(
    ~quick=20,
    ~count=3000,
    name,
    QCheck.make(
      ~print=((e, _)) => printed(e),
      QCheck.Gen.(pair(gen_noted, triple(0 -- 9999, 0 -- 12, 0 -- 9999))),
    ),
    ((e, (seed, at, other))) => {
      /* they can differ in the notes of one node */
      let notes = n => Hashtbl.hash((seed, n)) mod 10000;
      let a = annotate(~notes, e);
      let b =
        annotate(~notes=n => n == at ? other : notes(n), e)
        |> from_another_run(~same_k=other mod 4 > 0);
      !prints_same(closed(a), closed(b)) || holds(a, b);
    },
  );

let same_is_printed_alike =
  same_in_print(
    "values that print the same have one text, whatever their notes", (a, b) => {
    let (text_a, text_b) = (printed(a), printed(b));
    String.equal(text_a, text_b)
    || QCheck.Test.fail_reportf("%s\n%s", text_a, text_b);
  });

let same_has_one_fingerprint =
  same_in_print("values that print the same have one fingerprint", (a, b) =>
    fingerprint(closed(a)) == fingerprint(closed(b))
  );

/* Two calls make the same function, but for what it holds of its call. */
let test_closures_apart = () => {
  let (samples, _) =
    Test_DynamicTypInfer.first_probe_samples_and_ctx(
      "let f = fun k -> ^^probe((1, fun x -> x + k)) in (f(1), f(2))",
    );
  let texts =
    List.map(samples, ~f=({ value, _ }: Language.Sample.t) =>
      layout(u, value, ~width=80, ~rows=15, ~folds=no_folds)
      |> lines
      |> String.concat(~sep="\n")
    );
  check(
    slist(string, String.compare),
    "each shows its own",
    ["(1, fun x -> x + 1)", "(1, fun x -> x + 2)"],
    texts,
  );
};

/* Opens every part there is, and those that this shows. */
let rec open_all = (at: folds => out, folds: folds): out => {
  let o = at(folds);
  switch (List.filter(heads(o), ~f=((_, is_open)) => !is_open)) {
  | [] => o
  | shut =>
    open_all(
      at,
      {
        ...folds,
        opened: List.map(shut, ~f=((key, _)) => (key, true)) @ folds.opened,
      },
    )
  };
};

let opened_is_printed =
  any_value(
    "with everything open, a value's text is the printer's",
    ~quick=3,
    ~count=500,
    QCheck.Gen.(min_width -- 100),
    sprintf("in %d columns"),
    ((v, width)) => {
      let o =
        open_all(
          folds => layout(u, v, ~width, ~rows=1000, ~folds),
          no_folds,
        );
      let printed = pretty_text(~width, v);
      let expected = squash(printed);
      let actual = squash(String.concat(lines(o)));
      has_strings(v, ~printed, bodies_text(o))
      && (
        String.equal(expected, actual)
        || QCheck.Test.fail_reportf(
             "printer: %s\noutline: %s",
             expected,
             actual,
           )
      );
    },
  );

/* Folds of any value's parts, by where they are in it. */
let gen_picks = {
  open QCheck.Gen;
  let picks = value => list_size(0 -- 6, pair(0 -- 20, value));
  pair(picks(bool), picks(0 -- 700));
};
let folds_of = (v, (opened, shown)): folds => {
  let keys =
    open_all(
      folds => layout(u, v, ~width=min_width, ~rows=1000, ~folds),
      no_folds,
    )
    |> heads
    |> Array.of_list_map(~f=fst);
  let at = picks =>
    Array.is_empty(keys)
      ? []
      : List.map(picks, ~f=((i, x)) => (keys[i % Array.length(keys)], x));
  {
    opened: at(opened),
    shown: at(shown),
  };
};

/* The rows of a preview, whatever is folded: the first of the outline, and how
   many more there are. */
let preview_is_first_rows =
  any_value(
    "a preview is the first rows of the outline",
    ~quick=5,
    ~count=1000,
    QCheck.Gen.(triple(20 -- 60, 2 -- 20, gen_picks)),
    ((width, max_rows, _)) =>
      sprintf("%d columns, %d rows", width, max_rows),
    ((v, (width, max_rows, picks))) => {
      let folds = folds_of(v, picks);
      let whole = layout(u, v, ~width, ~rows=max_rows, ~folds);
      let short = preview(u, whole, ~max_rows);
      let drawn =
        lines(short.outline)
        @ (short.left_out == 0 ? [] : [sprintf("+%d rows", short.left_out)]);
      let rows = ValueOutline.rows(whole);
      let expected =
        rows <= max_rows
          ? lines(whole)
          : List.take(lines(whole), max_rows - 1)
            @ [sprintf("+%d rows", rows - max_rows + 1)];
      List.equal(String.equal, drawn, expected)
      && ValueOutline.drawn_rows(short) == List.length(expected)
      || QCheck.Test.fail_reportf(
           "%s\n--\n%s",
           String.concat(~sep="\n", expected),
           String.concat(~sep="\n", drawn),
         );
    },
  );

let layout_is_total =
  any_value(
    "any value has a layout, of as many rows as it says, at any width, rows and folds",
    ~quick=10,
    ~count=1000,
    QCheck.Gen.(triple(0 -- 120, 0 -- 30, gen_picks)),
    ((width, rows, (opened, shown))) =>
      sprintf(
        "%d columns, %d rows, %s",
        width,
        rows,
        String.concat(
          ~sep=" ",
          List.map(opened, ~f=((i, b)) => sprintf("%d:%b", i, b))
          @ List.map(shown, ~f=((i, n)) => sprintf("%d:%d", i, n)),
        ),
      ),
    ((v, (width, rows, picks))) => {
      let folds = folds_of(v, picks);
      let o = layout(u, v, ~width, ~rows, ~folds);
      let one_row =
        fun
        | Text(_) as body
        | Summary(_) as body
        | More(_) as body => !String.mem(body_text(body), '\n')
        | Pretty(_)
        | Cut(_) => true;
      ValueOutline.rows(o) >= 1
      && List.for_all(bodies(o), ~f=one_row)
      && (
        List.length(lines(o)) == ValueOutline.rows(o)
        || QCheck.Test.fail_reportf(
             "%d rows: %s",
             ValueOutline.rows(o),
             String.concat(~sep="\n", lines(o)),
           )
      );
    },
  );

let tests = (
  "ValueOutline",
  [
    test_case("fit folds records", `Quick, test_fit_folds_records),
    test_case(
      "taller drawer opens more",
      `Quick,
      test_taller_drawer_opens_more,
    ),
    test_case(
      "user folds layer on fit",
      `Quick,
      test_user_folds_layer_on_fit,
    ),
    test_case(
      "a reopened list shows whole",
      `Quick,
      test_reopened_list_shows_whole,
    ),
    test_case(
      "a refolded list shows whole",
      `Quick,
      test_refolded_list_shows_whole,
    ),
    test_case("chunk", `Quick, test_chunk),
    test_case("chunk of a mixed list", `Quick, test_chunk_of_mixed_list),
    test_case("code leaf summaries", `Quick, test_code_leaf_summaries),
    test_case("number summaries", `Quick, test_number_summaries),
    test_case("labeled scraps", `Quick, test_labeled_scraps),
    test_case("printed parts", `Quick, test_printed_parts),
    test_case("strings over several lines", `Quick, test_strings_over_lines),
    test_case("parts share steps", `Quick, test_parts_share_steps),
    test_case("a long chain of lets", `Slow, test_long_chain),
    test_case(
      "source with blank lines on one line",
      `Quick,
      test_one_line_of_source,
    ),
    test_case("type arguments", `Quick, test_type_arguments),
    test_case("memo", `Slow, test_memo),
    test_case("fingerprints", `Slow, test_fingerprints),
    test_case("closures of two calls", `Quick, test_closures_apart),
    test_case(
      "samples of other shapes",
      `Quick,
      test_samples_of_other_shapes,
    ),
    test_case("paths of like entries", `Quick, test_paths_of_like_entries),
    test_case("names of bare carets", `Quick, test_caret_names),
    test_case("heads by keyboard", `Quick, test_heads_by_keyboard),
    test_case("fill packs short items", `Quick, test_fill_packs_short_items),
    test_case(
      "long list stops at a count",
      `Quick,
      test_long_list_stops_at_count,
    ),
    test_case("constructor slots", `Quick, test_constructor_slots),
    test_case(
      "an opened item leaf folds back",
      `Quick,
      test_opened_item_leaf_folds_back,
    ),
    test_case(
      "a count click spares a shorter sample",
      `Quick,
      test_count_click_spares_shorter_sample,
    ),
    test_case(
      "a count click keeps a taller drawer's fit",
      `Quick,
      test_count_click_keeps_taller_fit,
    ),
    test_case(
      "reset restores the drawer",
      `Quick,
      test_reset_restores_drawer,
    ),
    test_case("drawer width floor", `Quick, test_drawer_width_floor),
    test_case("drawer widths", `Quick, test_drawer_widths),
    test_case("drag of the drawer's edge", `Quick, test_edge_drag),
    test_case("comma after an opened leaf", `Quick, test_opened_leaf_comma),
    test_case("other shapes", `Quick, test_other_shapes),
    test_case(
      "a name wider than the drawer",
      `Quick,
      test_name_wider_than_drawer,
    ),
    test_case("a group with no room", `Quick, test_group_with_no_room),
    test_case(
      "one-column leaf past width is not a summary",
      `Quick,
      test_one_col_leaf_past_width_is_not_summary,
    ),
    test_case("rows fit the width", `Slow, test_rows_fit_width),
    test_case("fit stays within the cap", `Slow, test_fit_within_cap),
    test_case("folding forms", `Quick, test_folding_forms),
    test_case(
      "keyboard focus indicates the probe",
      `Quick,
      test_focus_indicates_probe,
    ),
  ]
  @ List.concat([
      fits_drawer,
      unfolded_is_whole,
      fold_keeps_head,
      fold_and_back,
      same_path_is_same_trail,
      same_shape_has_all_paths,
      click_changes_its_place,
      tab_stops,
      whole_line_is_printed,
      opened_is_printed,
      layout_is_total,
      preview_is_first_rows,
      one_line_is_prettify,
      same_is_printed_alike,
      same_has_one_fingerprint,
      opened_list_counts,
    ]),
);
