open Alcotest;
open Haz3lcore;
open ValueOutline;

let u = ProjectorInfo.utility;

let matches = (re: string, s: string): bool =>
  Str.string_match(Str.regexp(re), s, 0);
let contains = (sub: string, s: string): bool =>
  switch (Str.search_forward(Str.regexp_string(sub), s, 0)) {
  | _ => true
  | exception Stdlib.Not_found => false
  };

/* The value the first probe in [code] saw first. */
let value = (code: string): Language.Exp.t =>
  switch (Test_DynamicTypInfer.first_probe_samples_and_ctx(code)) {
  | ([s, ..._], _) => s.value
  | ([], _) => failf("no samples in: %s", code)
  };

let rec lines = (~indent="", o: out): list(string) =>
  switch (o) {
  | Row(label, body, suffix) =>
    let text =
      switch (body) {
      | Text(t)
      | Summary(_, t) => Lazy.force(t)
      | Pretty(_) => "<pretty>"
      | More(_, hidden, _) => count_note(hidden)
      };
    [indent ++ prefix(label) ++ text ++ suffix];
  | Block(b) =>
    let has_opener = block_has_opener(b);
    let has_closer = block_has_closer(b);
    let kid_indent = has_opener ? indent ++ "  " : indent;
    (has_opener ? [indent ++ prefix(b.label) ++ b.opener] : [])
    @ List.concat_map(b.kids, ~f=lines(~indent=kid_indent))
    @ (has_closer ? [indent ++ b.closer ++ b.suffix] : []);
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

let show = (~width=80, ~rows=15, ~folds=no_folds, exp) =>
  layout(u, exp, ~width, ~rows, ~folds) |> lines;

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
        opened: [("0", true)],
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
        opened: [("", false)],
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
        opened: [("0", true)],
        shown: [],
      },
      value(in_pair),
    );
  check(
    bool,
    "no count when every item fits",
    false,
    List.exists(ls, ~f=contains("…")),
  );
  check(
    bool,
    "the last square shows",
    true,
    List.exists(ls, ~f=contains("400")),
  );
  let reopened =
    show(
      ~folds={
        opened: [("", true)],
        shown: [],
      },
      value(squares(60)),
    );
  check(
    bool,
    "a 60-item list reopened ends in its last item",
    true,
    List.exists(reopened, ~f=contains("3600")),
  );
};

/* chunk: about six packed rows of a long list, everything of a short one */
let test_chunk = () => {
  let node = code => ValueOutline.tree(value(code));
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

let test_fill_packs_short_items = () => {
  let ls = show(value(squares(60)));
  check(int, "60 squares pack into 7 rows", 7, List.length(ls));
  check(
    bool,
    "nothing is hidden",
    false,
    List.exists(ls, ~f=contains("…")),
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
        shown: [("", 400)],
      },
      v,
    );
  check(bool, "showing more adds rows", true, List.length(more) > 15);
};

let test_constructor_slots = () => {
  let ls = show(value(tree));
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
    List.exists(ls, ~f=contains("Le…")),
  );
};

let rec pretty_rows = (o: out): list((string, option(string))) =>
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
  let v = value(Printf.sprintf({|^^probe([%s, "b"])|}, long_string));
  let at = folds => layout(u, v, ~width=40, ~rows=15, ~folds);
  check(
    list(pair(string, option(string))),
    "the wide item starts as a summary",
    [],
    pretty_rows(at(no_folds)),
  );
  check(
    list(pair(string, option(string))),
    "opened, it is an unlabeled row with its own key",
    [("0", None)],
    pretty_rows(
      at({
        opened: [("0", true)],
        shown: [],
      }),
    ),
  );
  check(bool, "which folds back", true, can_fold_leaf("0"));
  check(
    list(pair(string, option(string))),
    "a wide root leaf is open",
    [("", None)],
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
  check(bool, "with nothing to fold", false, can_fold_leaf(""));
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
      shown: [("", next)],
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

/* Through the cooked projector, as the editor calls it. */
let test_reset_restores_drawer = () => {
  let (module P) = ProjectorInit.to_module(Probe);
  let str = sexp => Sexplib.Sexp.to_string(sexp);
  let changed: ProbeProj.probe_model = {
    ...ProbeProj.init_probe_model,
    drawer_mode: true,
    folds: [("0", true)],
    shown: [("", 24)],
    drawer_rows: Some(5),
    drawer_width: Some(40),
    widths: [(99, 30)],
  };
  let saved = ProbeProj.Settings.s^;
  let reset =
    Fun.protect(
      ~finally=() => ProbeProj.Settings.s := saved,
      () =>
        P.update(
          str(ProbeProj.sexp_of_probe_model(changed)),
          {
            id: Id.invalid,
            syntax: [],
            statics: None,
            dynamics: None,
            elaborated: None,
            utility: u,
          },
          str(ProbeProj.sexp_of_action(ResetSettings)),
        ),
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
        utility: u,
      },
      str(ProbeProj.sexp_of_action(SetDrawerWidth(w))),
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
  /* a later sample narrowed inline still draws at the floor in the drawer */
  switch (Test_DynamicTypInfer.first_probe_samples_and_ctx(root_leaf)) {
  | ([sample, ..._], _) =>
    let model = {
      ...ProbeProj.init_probe_model,
      widths: [(sample.id, 5)],
    };
    let w = ProbeProj.DrawerHeight.sample_width(model, ~first=None, sample);
    check(int, "a narrow later sample stops at the floor", min_width, w);
  | ([], _) => fail("no sample")
  };
};

let test_sample_width_in_model = () => {
  let (module P) = ProjectorInit.to_module(Probe);
  let str = sexp => Sexplib.Sexp.to_string(sexp);
  let info: ProjectorBase.info = {
    id: Id.invalid,
    syntax: [],
    statics: None,
    dynamics: None,
    elaborated: None,
    utility: u,
  };
  let saved = ProbeProj.Settings.s^;
  Fun.protect(
    ~finally=() => ProbeProj.Settings.s := saved,
    () =>
      switch (Test_DynamicTypInfer.first_probe_samples_and_ctx(root_leaf)) {
      | ([sample, ..._], _) =>
        let updated_str =
          P.update(
            str(ProbeProj.sexp_of_probe_model(ProbeProj.init_probe_model)),
            info,
            str(ProbeProj.sexp_of_action(ChangeLength(sample.id, 34))),
          );
        let roundtripped =
          updated_str
          |> Sexplib.Sexp.of_string
          |> ProbeProj.probe_model_of_sexp;
        check(
          int,
          "later sample width round-trips through sexp",
          34,
          ProbeProj.DrawerHeight.sample_width(
            roundtripped,
            ~first=Some(sample.id + 1),
            sample,
          ),
        );
        let reset =
          P.update(
            updated_str,
            info,
            str(ProbeProj.sexp_of_action(ResetSettings)),
          )
          |> Sexplib.Sexp.of_string
          |> ProbeProj.probe_model_of_sexp;
        check(
          list(pair(int, int)),
          "ResetSettings clears per-sample widths",
          [],
          reset.widths,
        );
      | ([], _) => fail("no sample")
      },
  );
};

let test_repaint_and_resize_history = () => {
  let (module P) = ProjectorInit.to_module(Probe);
  let str = sexp => Sexplib.Sexp.to_string(sexp);
  let info: ProjectorBase.info = {
    id: Id.invalid,
    syntax: [],
    statics: None,
    dynamics: None,
    elaborated: None,
    utility: u,
  };
  let old = str(ProbeProj.sexp_of_probe_model(ProbeProj.init_probe_model));
  let repainted =
    P.update(old, info, str(ProbeProj.sexp_of_action(Repaint)));
  check(
    bool,
    "Repaint changes model string to force redraw",
    false,
    String.equal(old, repainted),
  );
  check(
    bool,
    "Repaint is ignored by history",
    true,
    ProbeProj.same_for_history(old, repainted),
  );
  let resized =
    P.update(old, info, str(ProbeProj.sexp_of_action(SetDrawerRows(22))));
  check(
    bool,
    "SetDrawerRows is historic",
    false,
    ProbeProj.same_for_history(old, resized),
  );
  let probe_id = Id.mk();
  Fun.protect(
    ~finally=() => ProbeProj.DrawerHeight.preview_rows := None,
    () => {
      ProbeProj.DrawerHeight.preview_rows := Some((probe_id, 24));
      check(
        int,
        "preview_rows overrides cap for matching probe",
        24,
        ProbeProj.DrawerHeight.cap(~id=probe_id, ProbeProj.init_probe_model),
      );
      check(
        int,
        "preview_rows does not affect other probes",
        ProbeProj.DrawerHeight.max_rows,
        ProbeProj.DrawerHeight.cap(~id=Id.mk(), ProbeProj.init_probe_model),
      );
    },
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
  check(
    bool,
    "a nested long list stays within the drawer",
    true,
    List.length(nested) <= 15,
  );
  check(
    bool,
    "and still shows its first items",
    true,
    List.exists(nested, ~f=contains("xs = [1, 4, ")),
  );
  let wide = show(value(wide_tuple));
  check(
    bool,
    "a wide root tuple stays within the drawer",
    true,
    List.length(wide) <= 15,
  );
  check(
    bool,
    "and shows its first item",
    true,
    List.exists(wide, ~f=contains("string number 0")),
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
      !String.equal(summary(u, build(value(code)), 12), ellipsis),
    )
  );
  List.iter(
    [type_function, ...List.map(code_leaves, ~f=snd)],
    ~f=code => {
      let n = build(value(code));
      List.iter([1, 4, 8, 12, 16, 20, 30], ~f=b =>
        if (Util.Unicode.length(summary(u, n, b)) > b) {
          failf("summary over budget %d: %s", b, summary(u, n, b));
        }
      );
    },
  );
};

let cons_indet = {|^^probe("alpha beta gamma" :: "delta epsilon zeta" :: ?)|};
let concat_indet = {|let squares: Int -> [Int] = fun n -> if n == 0 then [] else squares(n - 1) @ [n * n] in ^^probe(squares(60) @ ?)|};
let concat_long = {|let squares: Int -> [Int] = fun n -> if n == 0 then [] else squares(n - 1) @ [n * n] in ^^probe(squares(600) @ ?)|};
let deferred_ap = {|let f = fun (a, b, c) -> a in ^^probe(f("first long argument here", "second long argument here", _))|};
let tuple_ext = {|^^probe((a = "first long field", b = "second long field") ... ?)|};

let test_aggregate_groups = () => {
  /* 1 :: 2 :: ? folds and toggles */
  let cv = value(cons_indet);
  let open_cons = show(~width=30, cv);
  check(
    bool,
    "cons chain opens with :: suffixes",
    true,
    List.length(open_cons) == 3
    && List.exists(open_cons, ~f=contains({|"alpha beta gamma" ::|})),
  );
  let folded_cons =
    show(
      ~width=30,
      ~folds={
        opened: [("", false)],
        shown: [],
      },
      cv,
    );
  check(int, "folded cons is one row", 1, List.length(folded_cons));
  check(
    bool,
    "folded cons uses :: summary",
    true,
    contains(" :: ", List.hd_exn(folded_cons)),
  );
  /* squares(60) @ ? opens the inner list; folding "0" folds just the list */
  let lv = value(concat_indet);
  let open_concat = show(lv);
  check(
    bool,
    "concat opens inner list",
    true,
    List.length(open_concat) > 2
    && List.exists(open_concat, ~f=contains("] @"))
    && String.equal(List.last_exn(open_concat), "?"),
  );
  let folded_inner =
    show(
      ~folds={
        opened: [("0", false)],
        shown: [],
      },
      lv,
    );
  check(
    int,
    "folding inner list leaves two chain rows",
    2,
    List.length(folded_inner),
  );
  /* squares(600) @ ? opening the inner list cuts it with …+N */
  let long_concat =
    show(
      ~folds={
        opened: [("0", true)],
        shown: [],
      },
      value(concat_long),
    );
  check(
    bool,
    "opening huge inner list in concat cuts it with a count",
    true,
    List.exists(long_concat, ~f=contains("…+"))
    && List.exists(long_concat, ~f=contains("] @")),
  );
  /* DeferredAp folds as an application group */
  let dv = value(deferred_ap);
  let open_dap = show(~width=40, dv);
  check(
    bool,
    "deferred ap opens as block",
    true,
    List.length(open_dap) == 5,
  );
  check(
    bool,
    "deferred ap ends with closing paren",
    true,
    String.equal(List.last_exn(open_dap), ")"),
  );
  let folded_dap =
    show(
      ~width=40,
      ~folds={
        opened: [("", false)],
        shown: [],
      },
      dv,
    );
  check(int, "folded deferred ap is one row", 1, List.length(folded_dap));
  /* TupleExtension opens as a ... chain */
  let tv = value(tuple_ext);
  let open_te = show(~width=30, tv);
  check(
    bool,
    "tuple extension opens with ... suffix",
    true,
    List.exists(open_te, ~f=contains(" ...")),
  );
};

let test_structural_lru_memo = () => {
  /* Two separately evaluated, structurally equal large values hit the memo */
  let v1 = value(beds);
  let v2 = value(beds);
  check(
    bool,
    "separate evaluations are not phys_equal",
    false,
    phys_equal(v1, v2),
  );
  let o1 = layout(u, v1, ~width=80, ~rows=15, ~folds=no_folds);
  let o2 = layout(u, v2, ~width=80, ~rows=15, ~folds=no_folds);
  check(
    bool,
    "structurally equal values reuse the cached layout",
    true,
    phys_equal(o1, o2),
  );
  /* Laying out 100 distinct values does not evict the first one */
  let mk_int = i => Language.Exp.fresh(Atom(Int(Bigint.of_int(i))));
  let first = mk_int(10000);
  let first_out = layout(u, first, ~width=80, ~rows=15, ~folds=no_folds);
  for (i in 1 to 100) {
    ignore(
      layout(u, mk_int(10000 + i), ~width=80, ~rows=15, ~folds=no_folds),
    );
  };
  let first_again = layout(u, first, ~width=80, ~rows=15, ~folds=no_folds);
  check(
    bool,
    "entry survives 100 distinct layouts in the 256-entry LRU cache",
    true,
    phys_equal(first_out, first_again),
  );
};

let test_heads_and_fold_cursor = () => {
  /* ValueOutline.heads lists every head in visual order */
  let beds_val = value(beds);
  let beds_out = layout(u, beds_val, ~width=80, ~rows=15, ~folds=no_folds);
  let beds_heads = heads(beds_out);
  check(
    list(string),
    "beds heads start with root opener then eight record summaries",
    ["", "0", "1", "2", "3", "4", "5", "6", "7"],
    List.map(beds_heads, ~f=fst),
  );
  let sq_out =
    layout(u, value(squares(600)), ~width=80, ~rows=15, ~folds=no_folds);
  let sq_heads = heads(sq_out);
  check(
    int,
    "squares(600) has opener and PackedMore head",
    2,
    List.length(sq_heads),
  );
  /* Driving Down, Down, Enter from the root opener (or Down x3 from None)
     opens the second summary ("1") in model.folds */
  let (module P) = ProjectorInit.to_module(Probe);
  let str = sexp => Sexplib.Sexp.to_string(sexp);
  let info: ProjectorBase.info = {
    id: Id.invalid,
    syntax: [],
    statics: None,
    dynamics: None,
    elaborated: None,
    utility: u,
  };
  let apply_key = (m: ProbeProj.probe_model, k: ProbeProj.DrawerNav.nav_key) => {
    let out =
      layout(
        u,
        beds_val,
        ~width=80,
        ~rows=15,
        ~folds=ProbeProj.DrawerHeight.folds(m),
      );
    switch (ProbeProj.DrawerNav.step(heads(out), ~cursor=m.fold_cursor, k)) {
    | Some(act) =>
      P.update(
        str(ProbeProj.sexp_of_probe_model(m)),
        info,
        str(ProbeProj.sexp_of_action(act)),
      )
      |> Sexplib.Sexp.of_string
      |> ProbeProj.probe_model_of_sexp
    | None => m
    };
  };
  let m0 = {
    ...ProbeProj.init_probe_model,
    drawer_mode: true,
  };
  let m1 = apply_key(m0, `Down);
  check(
    option(string),
    "first Down focuses root opener",
    Some(""),
    m1.fold_cursor,
  );
  let m2 = apply_key(m1, `Down);
  check(
    option(string),
    "second Down focuses first summary",
    Some("0"),
    m2.fold_cursor,
  );
  let m3 = apply_key(m2, `Down);
  check(
    option(string),
    "third Down focuses second summary",
    Some("1"),
    m3.fold_cursor,
  );
  let m4 = apply_key(m3, `Enter);
  check(
    option(bool),
    "Enter opens the focused second summary in folds",
    Some(true),
    List.Assoc.find(m4.folds, ~equal=String.equal, "1"),
  );
  let m5 = apply_key(m4, `Left);
  check(
    option(bool),
    "Left folds the focused open block",
    Some(false),
    List.Assoc.find(m5.folds, ~equal=String.equal, "1"),
  );
  /* Clamping falls back to enclosing head when a child disappears */
  check(
    option(string),
    "missing child path clamps to enclosing head",
    Some("1"),
    ProbeProj.DrawerNav.clamp(beds_heads, Some("1.3")),
  );
  /* Moving fold cursor is not historic */
  check(
    bool,
    "SetFoldCursor is ignored by history",
    true,
    ProbeProj.same_for_history(
      str(ProbeProj.sexp_of_probe_model(m0)),
      str(ProbeProj.sexp_of_probe_model(m1)),
    ),
  );
};

let test_drawer_resize_action = () => {
  check(
    string,
    "first sample resizes drawer_width",
    ProbeProj.show_action(SetDrawerWidth(44)),
    ProbeProj.show_action(
      ProbeProj.DrawerHeight.resize_action(~first=Some(10), 10, 44),
    ),
  );
  check(
    string,
    "later sample resizes its own width",
    ProbeProj.show_action(ChangeLength(20, 44)),
    ProbeProj.show_action(
      ProbeProj.DrawerHeight.resize_action(~first=Some(10), 20, 44),
    ),
  );
  check(
    string,
    "resize_action enforces min_width floor",
    ProbeProj.show_action(ChangeLength(20, min_width)),
    ProbeProj.show_action(
      ProbeProj.DrawerHeight.resize_action(~first=Some(10), 20, 5),
    ),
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
      cons_indet,
      concat_indet,
      deferred_ap,
      tuple_ext,
    ],
    ~f=code => {
      let v = value(code);
      List.iter([min_width, 24, 32, 40, 50, 64, 80, 110], ~f=width =>
        List.iter(show(~width, v), ~f=l =>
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
      let v = value(code);
      List.iter(
        [3, 5, 8, 12, 15, 20, 30],
        ~f=rows => {
          let n = List.length(show(~rows, v));
          if (n > rows) {
            failf("cap %d, %d rows", rows, n);
          };
        },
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
    test_case("chunk", `Quick, test_chunk),
    test_case("code leaf summaries", `Quick, test_code_leaf_summaries),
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
    test_case("sample width in model", `Quick, test_sample_width_in_model),
    test_case(
      "repaint and resize history",
      `Quick,
      test_repaint_and_resize_history,
    ),
    test_case("other shapes", `Quick, test_other_shapes),
    test_case("aggregate groups", `Quick, test_aggregate_groups),
    test_case("structural LRU memo", `Quick, test_structural_lru_memo),
    test_case("heads and fold cursor", `Quick, test_heads_and_fold_cursor),
    test_case("drawer resize action", `Quick, test_drawer_resize_action),
    test_case("rows fit the width", `Quick, test_rows_fit_width),
    test_case("fit stays within the cap", `Quick, test_fit_within_cap),
  ],
);
