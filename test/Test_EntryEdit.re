open Alcotest;
open Haz3lcore;
open OutlineHarness;
module E = EntryEdit;
open E;
open Outline;
let read = CorpusUtil.seg_of;
let text = CorpusUtil.text_of;
let rows = seg => Outline.build(Outline.create(), seg);
let id = (seg, n) => List.nth_exn(flatten(rows(seg)), n).id;
let edit = (seg, ids, op) =>
  switch (E.apply(seg, ids, op)) {
  | Ok(change) => change
  | Error(why) => failf("%s in %s", E.describe(why), text(seg))
  };
let expect = (src, ns, op, want) => {
  let seg = read(src);
  let { program, _ } = edit(seg, List.map(ns, ~f=id(seg)), op(id(seg)));
  check(string, src, want, text(program));
};
let examples = () => {
  expect(
    "let a = 1 in # a #\n\n# b #\nlet b = 2 in\nlet c = 3 in\na",
    [1],
    at => E.Move(After(at(2))),
    "let a = 1 in # a #\nlet c = 3 in\n\n# b #\nlet b = 2 in\na",
  );
  expect(
    "module M = {\n  let x = 1;\n  let y = 2\n} in\nM.y",
    [1],
    at => E.Move(After(at(0))),
    "module M = {\n  let y = 2\n} in\nlet x = 1 in\nM.y",
  );
  expect(
    "let a = 1 in\n# b #\nlet b =\n  a in\nmodule M = {} in\n0",
    [1, 0],
    at => E.Move(Into(at(2))),
    "module M = {\n  let a = 1;\n  # b #\n  let b =\n    a\n} in\n0",
  );
  expect(
    "module M = { module N = { type T = Int; let x = 1 } } in 0",
    [2],
    at => E.Move(After(at(0))),
    "module M = { module N = { let x = 1 } } in type T = Int in 0",
  );
  expect(
    "let f = fun x -> let a = x in let b = a in b in f(1)",
    [1],
    at => E.Move(After(at(2))),
    "let f = fun x -> let b = a in let a = x in b in f(1)",
  );
  expect(
    "let x = 1 in\ntheorem t = true in\ntest x end;\nx;\n0",
    [3, 1, 2],
    at => E.Move(Before(at(0))),
    "theorem t = true in\ntest x end;\nx;\nlet x = 1 in\n0",
  );
  expect(
    "module M = { let a = 1; test true end } in 0",
    [2],
    at => E.Move(After(at(0))),
    "module M = { let a = 1 } in test true end; 0",
  );
  expect(
    "module M = {let a = 1} in 0",
    [1],
    _ => E.Delete,
    "module M = {} in 0",
  );
  expect(
    "let x = 1 in\nlet y =  in\nx",
    [1],
    at => E.Move(Before(at(0))),
    {js|let y =¿  in
let x = 1 in
x|js},
  );
};
let open_end = () => {
  let seg = read("let x = 1 in\nlet y =");
  let y = id(seg, 1);
  let out = edit(seg, [y], Move(Before(id(seg, 0)))).program;
  check(bool, text(out), true, Id.equal(y, id(out, 0)));
  check(
    bool,
    "the next binding survives",
    true,
    Id.equal(id(seg, 0), id(out, 1)),
  );
};
let refusals = () => {
  let seg = read("module M = {let x = 1} in theorem t = true in 0");
  let at = id(seg);
  let no = (ns, op, reason) =>
    switch (E.apply(seg, List.map(ns, ~f=at), op)) {
    | Ok(_) => fail("unexpected edit")
    | Error(r) =>
      check(string, "refusal", E.describe(reason), E.describe(r))
    };
  no([0], Move(After(at(1))), InsideSelection);
  no([0, 1], Delete, NotSiblings);
  no([3], Duplicate, Result);
  no([2], Move(Into(at(0))), NoMemberForm);
};

let require = (why, seg, ok) =>
  if (!ok) {
    QCheck.Test.fail_reportf("%s\n%s", why, text(seg));
  };
let same = (want, got) =>
  require(
    "expected " ++ text(want),
    got,
    String.equal(text(want), text(got))
    && Test_RoundtripFuzz.roundtrips(got),
  );
let reload = seg => {
  let loaded = read(text(seg));
  require(
    "reload",
    seg,
    String.equal(show(rows(seg)), show(rows(loaded)))
    && Language.Equality.(
         equality({
           ...syntactic_settings,
           ignore_parens: false,
         }).
           exp
       )(
         MakeTerm.go(seg).term,
         MakeTerm.go(loaded).term,
       )
    && Test_RoundtripFuzz.roundtrips(seg),
  );
  same(seg, loaded);
};

let members =
  QuickAndSlow.law(
    ~quick=6,
    ~count=120,
    "reorder members, keep siblings and reload, then move back",
    QCheck.int_bound(0xffffff),
    seed => {
      module B = Test_CompletionLaw.Broken;
      let (_, tokens, _) =
        Test_CompletionLaw.unfinished_members(~root=Exp, seed);
      let src = B.text(tokens);
      let seg = read(src);
      let m = List.hd_exn(rows(seg));
      let rest = List.tl_exn(rows(seg));
      switch (m.children) {
      | [a, b, ...others] =>
        let out = edit(seg, [a.id], Move(After(b.id))).program;
        let expected = [
          {
            ...m,
            children: [b, a, ...others],
          },
          ...rest,
        ];
        require(
          "order " ++ show(expected),
          out,
          List.equal(
            Id.equal,
            List.map(flatten(expected), ~f=r => r.id),
            List.map(flatten(rows(out)), ~f=r => r.id),
          ),
        );
        let piece = (s, id) => {
          let (_, _, p) = Option.value_exn(Segment.find_ctx(s, id));
          p;
        };
        List.iter([a, b, ...others @ rest], ~f=r =>
          require(
            "sharing",
            out,
            phys_equal(piece(seg, r.id), piece(out, r.id)),
          )
        );
        reload(out);
        same(seg, edit(out, [a.id], Move(Before(b.id))).program);
        true;
      | _ => QCheck.Test.fail_report(src)
      };
    },
  );

let copies =
  QuickAndSlow.law(
    ~quick=8,
    ~count=150,
    "fresh copy of a drawn body, deleting it restores the source",
    QCheck_Util.arb_program(),
    e => {
      open Language;
      let seg =
        of_exp(
          Exp.fresh(Let(Pat.fresh(Var("a")), e, Exp.fresh(Var("a")))),
        );
      let a = id(seg, 0);
      let { program, focus } = edit(seg, [a], Duplicate);
      let copy = Option.value_exn(focus);
      let (_, _, p) = Option.value_exn(Segment.find_ctx(program, copy));
      let old = Id.Set.of_list(Segment.IDs.all(seg));
      require(
        "fresh ids",
        program,
        !List.exists(Segment.IDs.all_piece(p), ~f=Id.Set.mem(old)),
      );
      let (x, y) = (
        List.hd_exn(rows(seg)),
        List.nth_exn(rows(program), 1),
      );
      require("copy", program, String.equal(show([x]), show([y])));
      let back = edit(program, [copy], Delete).program;
      require("delete copy", back, Segment.ptr_eq(seg, back));
      true;
    },
  );

let history =
  QuickAndSlow.law(
    ~quick=2,
    ~count=20,
    "one undo for a selection",
    QCheck.int_bound(9999),
    n => {
      module H = Test_Undo;
      let act = (a: Action.t): Web.Page.Update.t =>
        Globals(ActiveEditor(a));
      let before =
        H.mk_model()
        |> (m => H.apply(m, act(Select(All))))
        |> (
          m =>
            H.apply(
              m,
              act(
                Paste(
                  "let x = "
                  ++ Int.to_string(n)
                  ++ " in let y = x in let z = y in z",
                ),
              ),
            )
        );
      let source = (m: Web.History.Model.t) =>
        Zipper.unselect_and_zip(
          Web.Page.Update.get_editor(m.current).editor.state.zipper,
        );
      let seg = source(before);
      let at = id(seg);
      List.iter(
        [E.Move(After(at(2))), Duplicate, Delete],
        ~f=op => {
          let after =
            H.apply(before, act(EditEntries([at(0), at(1)], op)));
          require(
            "edited",
            seg,
            !String.equal(H.text_of(before), H.text_of(after))
            && H.undo_len(after) == H.undo_len(before)
            + 1,
          );
          require(
            "undo",
            seg,
            Segment.equiv_mod_grout(seg, source(H.apply(after, H.undo))),
          );
        },
      );
      true;
    },
  );

/* Keep the entire state reached by the editor fuzzer after two movable
   definitions. Even a broken, unprintable suffix must stay untouched. */
let locality = {
  module F = Test_RoundtripFuzz;
  let programs = F.item_programs(~root=Exp);
  QuickAndSlow.law(
    ~quick=3,
    ~count=60,
    "a reorder preserves an edited suffix by identity",
    F.edits_of(programs),
    drawing => {
      let (_, z) = F.edited(programs, ~edit=F.wide_edit, drawing);
      let tail = MakeTerm.semantic_source(z);
      let head = List.drop_last_exn(read("let x = 1 in\nlet y = 2 in\n0"));
      let ids =
        List.filter_map(head, ~f=p =>
          Segment.is_in_tile(p) ? Some(Piece.id(p)) : None
        );
      let out =
        edit(
          head @ tail,
          [List.hd_exn(ids)],
          Move(After(List.last_exn(ids))),
        ).
          program;
      require(
        "changed suffix",
        out,
        Segment.ptr_eq(tail, List.drop(out, List.length(head))),
      );
      true;
    },
  );
};
/* Out past the module, then back to the original slot. Vary the
   member, including the last, where the semicolon changes sides. */
let crossing = QuickAndSlow.law(~quick=4,~count=90,
  "a member out and back keeps its row, spelling and parse",
  QCheck.int_bound(0xffffff), seed=>{
    let (_,tokens,_)=Test_CompletionLaw.unfinished_members(~root=Exp,seed);
    let seg=read(Test_CompletionLaw.Broken.text(tokens));
    let m=List.hd_exn(rows(seg));
    let k=seed mod List.length(m.children);
    let a=List.nth_exn(m.children,k);
    let out=edit(seg,[a.id],Move(After(m.id))).program;
    let expected={...m,children:List.filter(m.children,~f=r=> !Id.equal(a.id,r.id))};
    require("member out",out, String.equal(show([expected,a]),show(List.take(rows(out),2))) && Id.equal(a.id,List.nth_exn(rows(out),1).id));
    reload(out);
    let place=switch(List.nth(m.children,k+1)){
    | Some(next)=> Before(next.id)
    | None=> Into(m.id)
    };
    same(seg,edit(out,[a.id],Move(place)).program);
    true;
  });
let tests = (
  "EntryEdit",
  [
    test_case("move and delete", `Quick, examples),
    test_case("open end", `Quick, open_end),
    test_case("atomic refusals", `Quick, refusals),
  ]
  @ members
  @ crossing
  @ copies
  @ locality
  @ history,
);
