open Alcotest;
open Language;
open Haz3lcore;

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
let tests = ("Worker answers", punctuation);
