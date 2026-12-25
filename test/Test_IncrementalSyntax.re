open Alcotest;
open Haz3lcore;
open IncrementalCheck;
open Poly;

let single_edit = (~root: Sort.t, source, needle, repl, ()) => {
  let seg = CorpusUtil.seg_of(~root, source);
  let (edited, found) =
    CorpusUtil.edit_token(~keep_id=true, ~needle, ~repl, seg);
  check(bool, "edited " ++ needle, true, found);
  let fallback = MakeTerm.Incr.fell_back^;
  let before = check_program(~root, "before", seg);
  let analyzed = MakeTerm.Incr.full_analyzed^;
  let measured = M.Incr.built^;
  let previous = (seg, Id.Map.empty, Id.Map.empty);
  let after = check_program(~root, ~previous, "after", edited);
  check(int, "no fallback", fallback, MakeTerm.Incr.fell_back^);
  check(
    int,
    "one item and its enclosing module, if any",
    Sort.equal(root, Exp) ? 2 : 1,
    MakeTerm.Incr.full_analyzed^ - analyzed,
  );
  check(int, "one chunk measured", 1, M.Incr.built^ - measured);
  check(bool, "other chunks", true, List.length(after) > 2);
  check(
    int,
    "one chunk redrawn",
    1,
    List.fold2_exn(before, after, ~init=0, ~f=(n, a, b) =>
      phys_equal(a, b) ? n : n + 1
    ),
  );
  check(
    bool,
    "the parse is shared",
    true,
    phys_equal(
      MakeTerm.program(~root, edited),
      MakeTerm.program(~root, ~previous=seg, edited),
    ),
  );
};

let buffer_shrinks_and_grows = () => {
  let root = Sort.Exp;
  let seg = CorpusUtil.seg_of(~root, "let a = 1 in\nlet b = 2 in\na + b");
  let term_data = whole(~root, seg).term_data;
  let (shapes, rows) = (Id.Map.empty, Id.Map.empty);
  let measured =
    M.Incr.of_segment(~root, ~cache=M.Incr.mk_cache(), seg, shapes, rows);
  let items = Segment.top_items(seg);
  List.iter(
    ~f=
      n => {
        let buffer_ids = Segment.ids(List.concat(List.take(items, n)));
        check_html(
          "first " ++ string_of_int(n) ++ " items",
          measured,
          whole_view(~buffer_ids, ~shapes, ~rows, ~term_data, seg),
          chunked_view(~buffer_ids, ~shapes, ~rows, ~term_data, measured),
        );
      },
    [3, 2, 1, 2, 3, 0, 3],
  );
};

let small_programs = () => {
  List.iter(CorpusUtil.edge_programs, ~f=((name, src)) =>
    ignore(check_program(~root=Exp, name, CorpusUtil.seg_of(src)))
  );
  List.iter(CorpusUtil.incomplete_programs, ~f=((name, src)) =>
    Option.iter(CorpusUtil.typed_seg(src), ~f=seg =>
      ignore(check_program(~root=Exp, name, seg))
    )
  );
};

let tests = (
  "IncrementalSyntax",
  [
    test_case(
      "edit a definition in a module",
      `Quick,
      single_edit(
        ~root=Exp,
        "module A = {\n  let a = 11;\n  let b = 22;\n  let c = 33\n} in\nA.b",
        "22",
        "220",
      ),
    ),
    test_case(
      "edit the middle member of a file",
      `Quick,
      single_edit(
        ~root=Mod,
        "let a = 11;\nlet b = 22;\nlet c = 33",
        "22",
        "220",
      ),
    ),
    test_case(
      "a suggestion shrinks and grows back",
      `Quick,
      buffer_shrinks_and_grows,
    ),
    test_case("complete and unfinished programs", `Quick, small_programs),
  ],
);
