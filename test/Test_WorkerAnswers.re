/* Count every encoded worker-to-page message for each key after the first
   answer. The explicit probe captures x, n or the entire xs respectively.
   A missing check, result, or captured value must not buy a smaller reply. */
open Alcotest;
open Language;
open Web;

let program = (kind, n) => {
  let list = () =>
    "let xs = [\n"
    ++ String.concat(~sep=",\n", List.init(n, ~f=i => Int.to_string(i + 1)))
    ++ "\n] in\n";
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
    ++ "\n^^probe(x"
    ++ Int.to_string(n - 1)
    ++ ") + 423"
  | `Bound => list() ++ "let n = length(xs) in\n^^probe(n) + 423"
  | `Direct => list() ++ "^^probe(length(xs)) +\n423"
  };
};

/* Re-evaluating a small program can mint new ids for its integers. */
let same_value = (a: CallStack.elided_value, b: CallStack.elided_value) =>
  switch (a, b) {
  | (Val(x), Val(y)) => Equality.syntactic_with_annotations.exp(x, y)
  | (Opaque, Opaque) => true
  | (Opaque, Val(_))
  | (Val(_), Opaque) => false
  };

let same_capture = (a: Sample.t, b: Sample.t) =>
  Option.equal(same_value, a.args, b.args)
  && List.equal(
       (x: Sample.Env.entry, y: Sample.Env.entry) =>
         Binding.equal(x.binding, y.binding) && same_value(x.value, y.value),
       a.env,
       b.env,
     );

/* Include all messages in both phases and any intervening progress. */
let count = (sizes, messages) => {
  List.iter(
    messages,
    ~f=m => {
      let size =
        WorkerServer.Active.encode_response(m)
        |> WorkerServer.Active.size_response
        |> Byte_units.bytes_int_exn;
      let tag =
        switch (m) {
        | Checked({ reply: Some(_), _ }) => `Checked
        | Result({ response: [(_, Ok(_))], _ }) => `Result
        | Checked({ reply: None, _ })
        | Result(_)
        | Ack(_)
        | Checking(_)
        | Stream(_)
        | Coverage(_)
        | NeedFull(_) => `Other
        };
      sizes := [(tag, size), ...sizes^];
    },
  );
  messages;
};

let captures = page => {
  Option.value_exn(
    EvalResult.Model.probe_results(Test_UndoDuringRun.cell(page).result),
  );
};

/* The typed digit changes the result but none of the captured values. */
let same_answers = (page, expected, before) => {
  check(
    string,
    "value",
    Int.to_string(expected),
    snd(Test_UndoDuringRun.shown(page)),
  );
  check(
    bool,
    "same captures",
    true,
    Id.Map.equal(List.equal(same_capture), before, captures(page)),
  );
};

/* A repeated edit after loading the slide has a fixed reply budget. */
let fits_budget = (name, n, key, sizes) => {
  let saw = tag => List.Assoc.mem(sizes, tag, ~equal=Poly.equal);
  check(
    bool,
    "worker checked and evaluated",
    true,
    saw(`Checked) && saw(`Result),
  );
  let bytes = List.sum((module Int), sizes, ~f=snd);
  Printf.printf("%s %d key %d: %d bytes\n", name, n, key, bytes);
  if (bytes > 1200) {
    failf("%s %d key %d sent %d bytes (budget 1200)", name, n, key, bytes);
  };
};

let budget = (name, kind, n) =>
  Test_UndoDuringRun.(
    with_slide_worker(() => {
      let sizes = ref([]);
      with_page(
        ~order=count(sizes),
        (page, ~run as _, ~finish) => {
          act(page, Globals(ActiveEditor(Paste(program(kind, n)))));
          finish_all(finish);
          act(page, Globals(ActiveEditor(Move(End))));
          finish_all(finish);
          let before = captures(page);
          if (!
                Id.Map.exists(
                  before,
                  ~f=
                    List.exists(~f=(row: Sample.t) =>
                      !List.is_empty(Sample.Env.remove_opaques(row.env))
                    ),
                )) {
            fail("no captured binding");
          };
          if (Poly.equal(kind, `Direct)
              && !
                   Id.Map.exists(
                     before,
                     ~f=
                       List.exists(~f=(row: Sample.t) =>
                         switch (row.args) {
                         | Some(Val({ term: ListLit((xs, _)), _ })) =>
                           List.length(xs) == n
                         | Some(Val(_) | Opaque)
                         | None => false
                         }
                       ),
                   )) {
            fail("length did not capture the list argument");
          };
          for (key in 1 to 3) {
            sizes := [];
            act(page, Test_Undo.insert("1"));
            finish_all(finish);
            let term = Int.of_string("423" ++ String.make(key, '1'));
            same_answers(
              page,
              term + (Poly.equal(kind, `Chain) ? 1 : n),
              before,
            );
            fits_budget(name, n, key, sizes^);
          };
        },
      );
    })
  );

let tests = (
  "Worker answers",
  List.concat_map(
    [("chain", `Chain), ("bound", `Bound), ("direct", `Direct)],
    ~f=((name, kind)) =>
    List.map([32, 512, Poly.equal(kind, `Chain) ? 2000 : 3996], ~f=n =>
      Alcotest.test_case(name ++ " " ++ Int.to_string(n), `Quick, () =>
        budget(name, kind, n)
      )
    )
  ),
);
