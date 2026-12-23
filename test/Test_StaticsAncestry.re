open Util;
open Alcotest;
open Haz3lcore;
open Language;
open Poly;

/* the readers of a term's ancestors and parent give the same answers on
   the editor's compositional statics as on a whole-program analysis of
   the same term: Cmd+D, the assistant's node map, autoprobe and the
   evaluation worklist. DefStaticsCheck compares the
   ancestors themselves, armed for every test here */

let settings = CoreSettings.on;

let chain_src = "let a = 1 in\nlet b = a + 1 in\ntype T = Int in\nlet c : T = b in\nc";
let e_src = "module M = {\n  let a = 1;\n  let b = a + 1;\n  type T = Int;\n  let c : T = b\n} in\nlet a = 5 in\nlet d : M.T = M.a + a in\nd";
let m_src = "module M = {\n  let a = 1;\n  let b = a + 1;\n  type T = Int;\n  let c : T = b\n};\nlet a = 5;\nlet d : M.T = M.a + a;\nd";
/* a member that is a let chain, at a Mod root */
let mx_src = "let x = 1;\nlet y = x + 1;\nlet a = y in let b = a + 2 in b + x";
let st_src = "let a = 1 in\na + 1;\nlet b = a in\ntest b == 1 end;\nb";
let mt_src = "let a = 1;\ntest a == 1 end;\nlet b = a;\nb";
let nested_src = "module Outer = {\n  module Inner = {\n    type T = Bool;\n    let x = true\n  };\n  let w = 1\n};\nlet y : Outer.Inner.T = Outer.Inner.x;\ny";
let let_mod_src = "let m = {\n  let a = 1;\n  let b = a + 10\n} in\nlet k = 2 in\nm.b + k";
/* a member sealed with a signature: the module's own signature holds it */
let sealed_src = "module M = {\n  let a = 1;\n  module S : { let e : Int } = { let e = 5 };\n  let h = S.e + a\n} in\nM.h";

let programs = [
  ("a let chain", Sort.Exp, chain_src),
  ("a module, then a chain", Sort.Exp, e_src),
  ("a module at a Mod root", Sort.Mod, m_src),
  ("a let-chain member", Sort.Mod, mx_src),
  ("statements", Sort.Exp, st_src),
  ("a test member", Sort.Mod, mt_src),
  ("nested modules", Sort.Mod, nested_src),
  ("a let-bound module", Sort.Exp, let_mod_src),
  ("a sealed sub-module", Sort.Exp, sealed_src),
];

/* the editor's statics, and a whole-program analysis of its term */
let statics = (~root, z: Zipper.t): (CachedStatics.t, CachedStatics.t) => {
  let st =
    CachedStatics.init_compositional(
      ~settings,
      ~doc=0,
      ~stitch=Fun.id,
      ~root,
      ~probe_ids=Id.Map.empty,
      z,
    );
  let (mono, _) = Statics.mk_unmemoized(settings, DefStatics.ctx0, st.term);
  (
    st,
    {
      ...st,
      info_map: mono,
    },
  );
};

/* [src]'s first [needle], [off] columns in */
let point = (~off=0, src: string, needle: string): Point.t => {
  let rec find = (row, lines) =>
    switch (lines) {
    | [] => fail("no " ++ needle)
    | [l, ...rest] =>
      switch (String.substr_index(l, ~pattern=needle)) {
      | Some(c) => (
          {
            row,
            col: c + off,
          }: Point.t
        )
      | None => find(row + 1, rest)
      }
    };
  find(0, String.split(src, ~on='\n'));
};

let perform = (~root, ~statics, z: Zipper.t, a: Action.t): option(Zipper.t) =>
  switch (
    Perform.go(
      ~settings,
      ~statics,
      ~syntax=CachedSyntax.init(~root, z),
      ~root,
      a,
      {
        zipper: z,
        col_target: None,
      },
    )
  ) {
  | Ok(z) => Some(z)
  | Error(_) => None
  };

let at = (~root, ~statics, src, needle, z) =>
  perform(~root, ~statics, z, Move(Point(point(src, needle), None)));

/* the selection after Cmd+D [n] times from [needle], lines joined */
let grow = (~root, ~statics, ~n, src, needle, z) => {
  let rec go = (n, z) =>
    n == 0
      ? Some(z)
      : Option.bind(
          perform(~root, ~statics, z, Select(Term(Current))),
          ~f=go(n - 1),
        );
  switch (Option.bind(at(~root, ~statics, src, needle, z), ~f=go(n))) {
  | None => "Cant_select"
  | Some(z) =>
    Printer.of_segment(~holes="?", ~refractors=[], z.selection.content)
    |> String.split(~on='\n')
    |> List.map(~f=String.strip)
    |> String.concat(~sep=" ⏎ ")
  };
};

let cmd_d = (~root, src, needle, expect: list(string), ()) => {
  let z = Zipper.unzip(CorpusUtil.seg_of(~root, src));
  let (editor, whole) = statics(~root, z);
  List.iteri(
    ~f=
      (i, want) =>
        List.iter(
          ~f=
            ((what, statics)) =>
              check(
                string,
                sprintf("Cmd+D x%d (%s)", i + 1, what),
                want,
                grow(~root, ~statics, ~n=i + 1, src, needle, z),
              ),
          [("compositional", editor), ("monolithic", whole)],
        ),
    expect,
  );
};

let cmd_d_tests = [
  test_case(
    "Cmd+D in a let chain, Exp root",
    `Quick,
    cmd_d(
      ~root=Exp,
      chain_src,
      "a + 1",
      [
        "a",
        "a + 1",
        "let b = a + 1 in",
        "let b = a + 1 in ⏎ type T = Int in ⏎ let c : T = b in ⏎ c",
        "let a = 1 in ⏎ let b = a + 1 in ⏎ type T = Int in ⏎ let c : T = b in ⏎ c",
        "Cant_select",
      ],
    ),
  ),
  test_case(
    "Cmd+D in a let chain after a module, Exp root",
    `Quick,
    cmd_d(
      ~root=Exp,
      e_src,
      "M.a",
      [
        "M",
        "M.a",
        "M.a + a",
        "let d : M.T = M.a + a in",
        "let d : M.T = M.a + a in ⏎ d",
        "let a = 5 in ⏎ let d : M.T = M.a + a in ⏎ d",
        "module M = { ⏎ let a = 1; ⏎ let b = a + 1; ⏎ type T = Int; ⏎ let c : T = b ⏎ } in ⏎ let a = 5 in ⏎ let d : M.T = M.a + a in ⏎ d",
        "Cant_select",
      ],
    ),
  ),
  test_case(
    "Cmd+D in a let chain, Mod root",
    `Quick,
    cmd_d(
      ~root=Mod,
      mx_src,
      "a + 2",
      [
        "a",
        "a + 2",
        "let b = a + 2 in",
        "let b = a + 2 in b + x",
        "let a = y in let b = a + 2 in b + x",
        "Cant_select",
      ],
    ),
  ),
  /* a member grows to its module, not to the members after it */
  test_case(
    "Cmd+D from a member, Mod root",
    `Quick,
    cmd_d(
      ~root=Mod,
      m_src,
      "a + 1",
      [
        "a",
        "a + 1",
        "let b = a + 1",
        "{ ⏎ let a = 1; ⏎ let b = a + 1; ⏎ type T = Int; ⏎ let c : T = b ⏎ }",
        "module M = { ⏎ let a = 1; ⏎ let b = a + 1; ⏎ type T = Int; ⏎ let c : T = b ⏎ }",
        "Cant_select",
      ],
    ),
  ),
];

/* every id of the term's own, as the parse gave them; a Mod root's
   wrapper has no tile (nor info under DefStatics) */
let own_ids = (term: Exp.t): list(Id.t) => {
  let acc = ref([]);
  let grab = (cont, x) => {
    acc := IdTagged.ids(x) @ acc^;
    cont(x);
  };
  ignore(
    Exp.map_term(
      ~f_exp=grab,
      ~f_pat=grab,
      ~f_typ=grab,
      ~f_tpat=grab,
      ~f_rul=grab,
      ~f_mod=grab,
      ~f_sig=grab,
      ~f_mpat=grab,
      term,
    ),
  );
  let root =
    switch (term.term) {
    | Module(_) => [Exp.rep_id(term)]
    | _ => []
    };
  List.dedup_and_sort(
    ~compare=Poly.compare,
    List.filter(~f=id => !List.mem(root, id, ~equal=Poly.equal), acc^),
  );
};

/* an answer per own id, on either statics: the id shown with its class */
let per_id = ((editor: CachedStatics.t, whole: CachedStatics.t), f) => {
  let own = own_ids(editor.term);
  let show = (map, id) =>
    switch (Id.Map.find(map, id)) {
    | Some(i) => Cls.show(Info.cls_of(i)) ++ " " ++ Id.str8(id)
    | None => "no info " ++ Id.str8(id)
    };
  let answers = (st: CachedStatics.t) =>
    List.map(
      ~f=
        id =>
          show(whole.info_map, id)
          ++ ": "
          ++ (
            switch (f(st, id)) {
            | Some(a) =>
              List.mem(own, a, ~equal=Poly.equal)
                ? show(whole.info_map, a) : "-"
            | None => "-"
            | exception e => "raised " ++ Exn.to_string(e)
            }
          ),
      own,
    );
  (answers(editor), answers(whole));
};

let same = (name, (editor, whole)) =>
  check(list(string), name, whole, editor);

let consumers = ((name, root, src), ()) => {
  let seg = CorpusUtil.seg_of(~root, src);
  let z = Zipper.unzip(seg);
  let both = statics(~root, z);
  let (editor, whole) = both;
  same(
    name ++ ": parents",
    per_id(both, (st, id) =>
      Option.bind(Statics.Map.lookup(id, st.info_map), ~f=Info.parent_id_of)
    ),
  );
  same(
    name ++ ": autoprobe targets",
    per_id(both, (st, id) =>
      AutoProbePerform.toplevel_def_body_id(~statics=st.info_map, ~id)
    ),
  );
  let pending = (st: CachedStatics.t) =>
    EvalWorklist.pending_ids(st.info_map)
    |> List.filter(~f=id =>
         List.mem(own_ids(st.term), id, ~equal=Poly.equal)
       )
    |> List.map(~f=Id.str8)
    |> List.sort(~compare=Poly.compare);
  check(
    list(string),
    name ++ ": pending evaluation",
    pending(whole),
    pending(editor),
  );
};

/* a member's autoprobe target is its definition, as a top-level one is */
let member_autoprobe = () =>
  List.iter(
    ~f=
      ((root, src)) => {
        let seg = CorpusUtil.seg_of(~root, src);
        let (editor, whole) = statics(~root, Zipper.unzip(seg));
        let id = CorpusUtil.tile("+", seg);
        List.iter(
          ~f=
            ((what, st: CachedStatics.t)) =>
              check(
                option(string),
                "the member's definition (" ++ what ++ ")",
                Some(Id.str8(id)),
                Option.map(
                  AutoProbePerform.toplevel_def_body_id(
                    ~statics=st.info_map,
                    ~id,
                  ),
                  ~f=Id.str8,
                ),
              ),
          [("compositional", editor), ("monolithic", whole)],
        );
      },
    [(Sort.Exp, e_src), (Sort.Mod, m_src)],
  );

let tests = (
  "StaticsAncestry",
  List.map(
    ~f=((name, speed, f)) => (name, speed, DefStaticsCheck.armed(f)),
    cmd_d_tests
    @ [test_case("a member's autoprobe target", `Quick, member_autoprobe)]
    @ List.map(
        ~f=
          ((name, _, _) as p) =>
            test_case("readers: " ++ name, `Quick, consumers(p)),
        programs,
      ),
  ),
);
