/* Count every encoded worker-to-page message for each key after the first
   answer. Include a key inside xs, so the tail probe captures a new list.
   A missing check, result, or captured value must not buy a smaller reply. */
open Alcotest;
open Language;
open Haz3lcore;

let program = (kind, n) => {
  let list = () =>
    "let xs = [\n"
    ++ String.concat(~sep=",\n", List.init(n, ~f=i => Int.to_string(i + 1)))
    ++ "\n] in\n";
  let sig_parts = () => (
    String.concat(
      ~sep=";\n",
      List.init(n, ~f=i =>
        if (i mod 5 == 0) {
          Printf.sprintf("  type T%d = ?", i);
        } else if (i mod 5 == 1) {
          Printf.sprintf("  type T%d = Int", i);
        } else {
          Printf.sprintf("  let x%d : Int", i);
        }
      ),
    ),
    String.concat(
      ~sep=";\n",
      List.init(n, ~f=i =>
        if (i mod 5 == 0 || i mod 5 == 1) {
          Printf.sprintf("  type T%d = Int", i);
        } else {
          Printf.sprintf("  let x%d = %d", i, i);
        }
      ),
    ),
  );
  switch (kind) {
  | `Chain =>
    String.concat(
      ~sep="\n",
      List.init(n, ~f=i =>
        "let x"
        ++ Int.to_string(i)
        ++ " = "
        ++ (i == 0 ? "1" : "x" ++ Int.to_string(i - 1))
        ++ " in"
      ),
    )
    ++ "\nx"
    ++ Int.to_string(n - 1)
    ++ " + 423"
  | `Bound => list() ++ "let n = length(xs) in\nn + 423"
  | `Changed => list() ++ "length(xs)"
  | `Direct => list() ++ "length(xs) +\n423"
  | `Signature =>
    let (sig_items, mod_items) = sig_parts();
    Printf.sprintf(
      "module M : {\n%s\n} = {\n%s;\n  let unlisted = 99\n} in\nmodule N = M in\nN.x2 + 423",
      sig_items,
      mod_items,
    );
  | `SignatureMember =>
    let (sig_items, mod_items) = sig_parts();
    Printf.sprintf(
      "module M : {\n%s\n} = {\n  let unlisted = 423;\n%s\n} in\nmodule N = M in\nN.x2",
      sig_items,
      mod_items,
    );
  };
};

/* Re-evaluating a small program can mint new ids for its integers. */
let same_capture = (a: Sample.Env.entry, b: Sample.Env.entry) =>
  Binding.equal(a.binding, b.binding)
  && (
    switch (a.value, b.value) {
    | (Val(x), Val(y)) =>
      Equality.semantic.exp(x, y)
      && Equality.syntactic_with_annotations.exp(x, y)
    | (Opaque, Opaque) => true
    | _ => false
    }
  );

/* Read the enclosing literal back from the page. This detects a lost
   element or separator id even if the evaluated length did not change. */
let same_literal = (source: CachedStatics.t, actual) => {
  let literal =
    List.find_map_exn(
      Id.Map.to_alist(source.info_map),
      ~f=
        fun
        | (_, Info.InfoExp({ user_term: { term: ListLit(_), _ }, _ } as i)) =>
          Some(i)
        | _ => None,
    );
  switch (
    PageStatics.lookup_exp(
      Exp.rep_id(literal.user_term),
      PageStatics.of_cache(actual),
    )
  ) {
  | Current(_, Some(i)) =>
    check(
      bool,
      "literal and separator ids",
      true,
      Poly.equal(literal.user_term, i.user_term),
    );
    check(
      bool,
      "elaborated literal",
      true,
      Equality.syntactic_with_annotations.exp(literal.elab_term, i.elab_term),
    );
  | _ => fail("the enclosing list was not answered")
  };
};

/* A list keeps its delimiters as well as the ids on each element,
   both where it is captured and where it is passed as an argument. */
let list_ids = (written, probes) => {
  /* The runtime packs the argument in a fresh list on every call.
     Keep the position and number of those ids across independent runs. */
  let addresses =
    List.map(~f=id => Id.Set.mem(written, id) ? Some(id) : None);
  let ids = (value: CallStack.elided_value) =>
    switch (value) {
    | Val({ term: ListLit((items, _)), annotation }) =>
      Some((
        addresses(annotation.ids),
        List.map(items, ~f=e => addresses(IdTagged.ids(e))),
      ))
    | Val(_)
    | Opaque => None
    };
  Id.Map.map(
    probes,
    ~f=
      List.map(~f=(s: Sample.t) =>
        (
          Option.bind(s.args, ~f=ids),
          List.filter_map(s.env, ~f=e => ids(e.value)),
        )
      ),
  );
};

/* With a single evaluation even the freshly allocated argument ids
   must survive sending a difference against the preceding samples. */
let capture_round_trip = (before, value, state: EvaluatorState.t) => {
  let response = probes => [
    (
      "slide",
      Ok((
        value,
        {
          ...state,
          probes,
        },
      )),
    ),
  ];
  let base =
    WorkerProgram.finished(WorkerProgram.empty, 1, response(before));
  let (short, refs) =
    WorkerProgram.difference(base, response(state.probes))
    |> Test_EditReplay.copy;
  switch (WorkerProgram.expand(base, refs, short)) {
  | [("slide", Ok((_, expanded)))] =>
    check(
      bool,
      "all sample fields including fresh ids",
      true,
      Id.Map.equal(Poly.equal, state.probes, expanded.probes),
    )
  | _ => fail("lost the result")
  };
};

/* A change to a captured value must reach the drawer in the same answer. */
let fresh_samples = (page, before) => {
  open Test_UndoDuringRun;
  let cell = cell(page);
  let s = local_check(page, cell.editor);
  same_literal(s, cell.editor.statics);
  let fresh =
    WorkerProgram.of_statics(
      ~prev=IncrEval.empty,
      ~pinned=None,
      ~targets=s.targets,
      s,
    );
  switch (WorkerServer.evaluate_sync(fresh)) {
  | Error(_) => fail("reference evaluation failed")
  | Ok((value, state)) =>
    capture_round_trip(before, value, state);
    let written = Test_Evaluator_Prelude.ids_in(s.term);
    let actual = Option.value_exn(cell.result.settled).probes;
    let expected = list_ids(written, state.probes);
    check(
      bool,
      "list in a sample and an argument",
      true,
      Id.Map.exists(
        expected,
        ~f=
          List.exists(~f=((arg, env)) =>
            Option.is_some(arg) && !List.is_empty(env)
          ),
      ),
    );
    check(
      bool,
      "written list and separator ids",
      true,
      Id.Map.equal(Poly.equal, expected, list_ids(written, actual)),
    );
    Test_Evaluator_Prelude.check_same_samples(
      "changed capture",
      written,
      state.probes,
      actual,
    );
  };
};

/* What was entered, the text appended to the edited number, and how
   much the list's length changes. Check every intermediate reply. */
let digits =
  List.init(3, ~f=i => (Test_Undo.insert("1"), String.make(i + 1, '1'), 0));
let budget = (~at=1, ~edits=digits, name, kind, n) => {
  Test_UndoDuringRun.(
    with_slide_worker(() => {
      let sizes = ref([]);
      let order = messages => {
        List.iter(
          messages,
          ~f=m => {
            let size =
              WorkerServer.Active.encode_response(m)
              |> WorkerServer.Active.size_response
              |> Byte_units.bytes_int_exn;
            let tag =
              switch (m) {
              | Checked(_) => `Checked
              | Result(_) => `Result
              | _ => `Other
              };
            sizes := [(tag, size), ...sizes^];
          },
        );
        messages;
      };
      with_page(
        ~order,
        (page, ~run as _, ~finish) => {
          let src = program(kind, n);
          act(page, Globals(ActiveEditor(Paste(src))));
          finish_all(finish);
          switch (kind) {
          | `Changed
          | `SignatureMember =>
            let pattern =
              Poly.equal(kind, `Changed) ? Int.to_string(at) : "423";
            let lines =
              String.split_lines(Test_Undo.text_of(history(page)));
            let (row, col) =
              List.find_mapi_exn(lines, ~f=(r, line) =>
                String.substr_index(line, ~pattern)
                |> Option.map(~f=c => (r, c + String.length(pattern)))
              );
            act(
              page,
              Globals(
                ActiveEditor(
                  Move(
                    Point(
                      {
                        row,
                        col,
                      },
                      None,
                    ),
                  ),
                ),
              ),
            );
          | `Chain
          | `Bound
          | `Direct
          | `Signature => act(page, Globals(ActiveEditor(Move(End))))
          };
          finish_all(finish);
          let captures = () => {
            let settled = Option.value_exn(cell(page).result.settled);
            Id.Map.map(settled.probes, ~f=rows =>
              List.map(rows, ~f=(s: Sample.t) => s.env)
            );
          };
          let before = captures();
          if (!
                Id.Map.exists(
                  before,
                  ~f=
                    List.exists(~f=env =>
                      !List.is_empty(Sample.Env.remove_opaques(env))
                    ),
                )) {
            fail("no captured binding");
          };
          List.iteri(
            edits,
            ~f=(i, (action, suffix, added)) => {
              let key = i + 1;
              let previous =
                Option.value_exn(cell(page).result.settled).probes;
              sizes := [];
              act(page, action);
              finish_all(finish);
              let bytes = List.sum((module Int), sizes^, ~f=snd);
              let (text, value) = shown(page);
              let term = () => Int.of_string("423" ++ suffix);
              let expected =
                switch (kind) {
                | `Changed => n + added
                | `Chain => term() + 1
                | `Signature => term() + 2
                | `SignatureMember => 2
                | `Bound
                | `Direct => term() + n
                };
              check(string, "value", Int.to_string(expected), value);
              if (Poly.equal(kind, `Changed)) {
                let line = List.nth_exn(String.split_lines(text), at);
                check(
                  string,
                  "edited the selected list element",
                  Int.to_string(at) ++ suffix ++ (at == n ? "" : ","),
                  String.lstrip(line),
                );
                fresh_samples(page, previous);
              } else {
                check(
                  bool,
                  "same captures",
                  true,
                  Id.Map.equal(
                    List.equal(List.equal(same_capture)),
                    before,
                    captures(),
                  ),
                );
              };
              let saw = tag => List.Assoc.mem(sizes^, tag, ~equal=Poly.equal);
              check(
                bool,
                "worker checked and evaluated",
                true,
                saw(`Checked) && saw(`Result),
              );
              Printf.printf("%s %d key %d: %d bytes\n", name, n, key, bytes);
              if (bytes > 1200) {
                failf(
                  "%s %d key %d sent %d bytes (budget 1200)",
                  name,
                  n,
                  key,
                  bytes,
                );
              };
            },
          );
        },
      );
    })
  );
};
let checked = z =>
  CachedStatics.init(
    ~settings=CoreSettings.on,
    ~root=Exp,
    ~stitch=Fn.id,
    ~is_dynamic_term=false,
    z,
  );

let received = (st: CachedStatics.t, reply) =>
  PageStatics.of_cache(
    PageReply.receive(
      ~request_id=st.revision,
      reply,
      {
        ...CachedStatics.empty,
        requested: st.revision,
      },
    ),
  );

let duplicate = () => {
  let z =
    Test_Editing.parse_zipper(
      "module M : { let x : Int; let (x¦ : Int) : Int } = { let x = 1 } in M.x",
    );
  let st = checked(z);
  let q = PageReply.question(Editor.Model.mk(~root=Exp, z));
  let marked = source =>
    Option.exists(Indicated.presented_ci(z, source), ~f=info =>
      switch (info) {
      | InfoSig({ marks: [SigDuplicateMember(_), ..._], _ }) => true
      | _ => false
      }
    );
  check(bool, "local duplicate", true, marked(PageStatics.of_cache(st)));
  check(
    bool,
    "reported duplicate",
    true,
    marked(received(st, PageReply.answer(q, st))),
  );
};

/* Insert a space on either side of each delimiter and in the
   preceding gap. Check the complete inspector after applying the patch,
   including the signature when it is the thing indicated. */
let separators = n => {
  let lines = f =>
    String.concat(
      ~sep=";\n",
      List.init(n, ~f=i => "  let x" ++ Int.to_string(i) ++ f(i)),
    );
  let text =
    "module M : {\n"
    ++ lines(_ => " : Int ")
    ++ "\n} = {\n"
    ++ lines(i => " = " ++ Int.to_string(i) ++ " ")
    ++ "\n} in\nM.x1";
  let z = Test_Editing.parse_text(text);
  let st = checked(z);
  let ask = z => PageReply.question(Editor.Model.mk(~root=Exp, z));

  let largest = ref(0);
  List.iteri(String.split_lines(text), ~f=(row, line) =>
    if (List.mem([0, 1, n + 1, n + 2], row, ~equal=Int.equal)) {
      String.iteri(line, ~f=(col, c) =>
        if (Char.equal(c, '{') || Char.equal(c, ';')) {
          List.iter(
            [col - 1, col, col + 1],
            ~f=col => {
              let caret =
                Test_Editing.perform(
                  z,
                  [
                    Move(
                      Point(
                        {
                          row,
                          col,
                        },
                        None,
                      ),
                    ),
                  ],
                );
              let base = PageReply.answer(ask(caret), st);
              let edited = Test_Editing.perform(caret, [Insert(" ")]);
              let q = ask(edited);
              let current = checked(edited);
              let reply =
                PageReply.difference(
                  (1, base),
                  PageReply.answer(~base, q, current),
                );
              let expanded =
                Option.value_exn(PageReply.expand(Some((1, base)), reply));
              let inspect = s =>
                Option.map(
                  Indicated.presented_ci(edited, s),
                  ~f=Info.sexp_of_t,
                );
              check(
                bool,
                "same inspector after expansion",
                true,
                Poly.equal(
                  inspect(PageStatics.of_cache(current)),
                  inspect(received(current, expanded)),
                ),
              );
              let size =
                WorkerServer.Active.encode_response(
                  Checked({
                    key: "s",
                    request_id: 2,
                    reply: Some(reply),
                  }),
                )
                |> WorkerServer.Active.size_response
                |> Byte_units.bytes_int_exn;
              if (size > 1200) {
                failf(
                  "%d members at %d,%d sent %d bytes (budget 1200)",
                  n,
                  row,
                  col,
                  size,
                );
              };
              largest := Int.max(largest^, size);
            },
          );
        }
      );
    }
  );
  check(bool, "measured delimiters", true, largest^ > 0);
  Printf.printf("separators %d up to %d bytes\n", n, largest^);
};

let punctuation = [
  test_case("ascribed duplicate", `Quick, duplicate),
  test_case("separators 32", `Quick, () => separators(32)),
  test_case("separators 200", `Quick, () => separators(200)),
];
let smallest =
  test_case("edit a two-element capture", `Quick, () =>
    budget("changed", `Changed, 2)
  );
let undo_change = (n, speed) =>
  test_case("undo a digit among " ++ Int.to_string(n), speed, () =>
    budget(
      ~edits=[(Test_Undo.insert("1"), "1", 0), (Test_Undo.undo, "", 0)],
      "undo",
      `Changed,
      n,
    )
  );
let undo_twice = (n, speed) =>
  test_case("undo two digits among " ++ Int.to_string(n), speed, () =>
    budget(
      ~edits=[
        (Test_Undo.insert("1"), "1", 0),
        (Test_Undo.insert("2"), "12", 0),
        (Test_Undo.undo, "1", 0),
        (Test_Undo.undo, "", 0),
      ],
      "twice",
      `Changed,
      n,
    )
  );
let add_element = (~at=1, n, speed) =>
  test_case(Printf.sprintf("insert after %d of %d", at, n), speed, () =>
    budget(
      ~at,
      ~edits=[
        (Web.Page.Update.Globals(ActiveEditor(Paste(",3"))), ",3", 1),
      ],
      "insert",
      `Changed,
      n,
    )
  );
/* Moving onto the whitespace before the closing bracket and back
   keeps the list in view. Neither answer should send it again. */
let space_at_end = (n, speed) =>
  test_case("space and undo after item " ++ Int.to_string(n), speed, () =>
    budget(
      ~at=n,
      ~edits=[(Test_Undo.insert(" "), " ", 0), (Test_Undo.undo, "", 0)],
      "space",
      `Changed,
      n,
    )
  );
/* Typing a comma after the last list item puts both the list's brackets
   and its new comma separator in details, pointing to the same Info.t.
   Packing must keep that record (and identical elab/program terms) shared
   so Marshal sends it once instead of twice (#3628). */
let comma_shares_list_detail = () => {
  Test_UndoDuringRun.(
    with_slide_worker(() => {
      let checked_bytes = ref(None);
      let order = messages => {
        List.iter(messages, ~f=m =>
          switch (m) {
          | WorkerServer.ServerMessage.Checked(_) =>
            checked_bytes :=
              Some(
                WorkerServer.Active.encode_response(m)
                |> WorkerServer.Active.size_response
                |> Byte_units.bytes_int_exn,
              )
          | _ => ()
          }
        );
        messages;
      };
      with_page(
        ~order,
        (page, ~run as _, ~finish) => {
          let src = program(`Changed, 1);
          act(page, Globals(ActiveEditor(Paste(src))));
          finish_all(finish);
          let lines = String.split_lines(Test_Undo.text_of(history(page)));
          let (row, col) =
            List.find_mapi_exn(lines, ~f=(r, line) =>
              String.substr_index(line, ~pattern="1")
              |> Option.map(~f=c => (r, c + 1))
            );
          act(
            page,
            Globals(
              ActiveEditor(
                Move(
                  Point(
                    {
                      row,
                      col,
                    },
                    None,
                  ),
                ),
              ),
            ),
          );
          finish_all(finish);
          let previous = Option.value_exn(cell(page).result.settled).probes;
          checked_bytes := None;
          act(page, Test_Undo.insert(","));
          finish_all(finish);
          let (_, value) = shown(page);
          check(string, "value", "2", value);
          fresh_samples(page, previous);
          /* Without sharing the duplicate InfoExp(ListLit) and its
             elab/program shells, Checked is 898 bytes; with sharing, 792. */
          let bytes = Option.value_exn(checked_bytes^);
          if (bytes > 840) {
            failf(
              "comma Checked sent %d bytes (expected <= 840 with shared list detail)",
              bytes,
            );
          };
        },
      );
    })
  );
};
let quick = (
  "Worker reply",
  [
    test_case(
      "comma shares multi-shard list detail",
      `Quick,
      comma_shares_list_detail,
    ),
    smallest,
    undo_change(2, `Quick),
    add_element(2, `Quick),
    undo_twice(4, `Quick),
    space_at_end(3, `Quick),
  ],
);
let tests = (
  "Worker answers",
  punctuation
  @ [smallest, undo_change(2, `Quick), undo_change(512, `Slow)]
  @ List.map([1, 257, 512], ~f=at =>
      test_case(
        "change element " ++ Int.to_string(at) ++ " of 512", `Slow, () =>
        budget(~at, "changed", `Changed, 512)
      )
    )
  @ [add_element(2, `Quick)]
  @ List.map([1, 257, 512], ~f=at => add_element(~at, 512, `Slow))
  @ List.concat_map(
      [("chain", `Chain), ("bound", `Bound), ("direct", `Direct)],
      ~f=((name, kind)) =>
      List.map([32, 512, Poly.equal(kind, `Chain) ? 2000 : 3996], ~f=n =>
        Alcotest.test_case(name ++ " " ++ Int.to_string(n), `Quick, () =>
          budget(name, kind, n)
        )
      )
    )
  @ List.map([32, 200], ~f=n =>
      Alcotest.test_case("signature " ++ Int.to_string(n), `Quick, () =>
        budget("signature", `Signature, n)
      )
    )
  @ List.map([32, 200], ~f=n =>
      Alcotest.test_case("signature member " ++ Int.to_string(n), `Quick, () =>
        budget("signature member", `SignatureMember, n)
      )
    )
  @ [undo_twice(4, `Quick), undo_twice(512, `Slow)]
  @ [space_at_end(3, `Quick), space_at_end(512, `Slow)],
);
