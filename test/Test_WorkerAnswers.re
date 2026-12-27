/* Count every encoded worker-to-page message for each key after the first
   answer. The tail probe captures x, n or the entire xs respectively.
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
    ++ "\nx"
    ++ Int.to_string(n - 1)
    ++ " + 423"
  | `Bound => list() ++ "let n = length(xs) in\nn + 423"
  | `Direct => list() ++ "length(xs) +\n423"
  | `Signature =>
    let sig_items =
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
      );
    let mod_items =
      String.concat(
        ~sep=";\n",
        List.init(n, ~f=i =>
          if (i mod 5 == 0 || i mod 5 == 1) {
            Printf.sprintf("  type T%d = Int", i);
          } else {
            Printf.sprintf("  let x%d = %d", i, i);
          }
        ),
      );
    Printf.sprintf(
      "module M : {\n%s\n} = {\n%s;\n  let unlisted = 99\n} in\nmodule N = M in\nN.x2 + 423",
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
    | (Val(x), Val(y)) => Equality.semantic.exp(x, y)
    | (Opaque, Opaque) => true
    | _ => false
    }
  );

let with_worker = f => {
  let saved = WorkerClient.slide_mode^;
  WorkerClient.slide_mode := Slides;
  Exn.protect(
    ~finally=
      () => {
        SlideCheck.reset();
        WorkerClient.slide_mode := saved;
      },
    ~f,
  );
};

let budget = (name, kind, n) => {
  Test_UndoDuringRun.(
    with_worker(() => {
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
          act(page, Globals(ActiveEditor(Paste(program(kind, n)))));
          finish_all(finish);
          act(page, Globals(ActiveEditor(Move(End))));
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
          for (key in 1 to 3) {
            sizes := [];
            act(page, Test_Undo.insert("1"));
            finish_all(finish);
            let bytes = List.sum((module Int), sizes^, ~f=snd);
            let (_, value) = shown(page);
            let term = Int.of_string("423" ++ String.make(key, '1'));
            let base =
              switch (kind) {
              | `Chain => 1
              | `Signature => 2
              | `Bound
              | `Direct => n
              };
            check(string, "value", Int.to_string(term + base), value);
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
          };
        },
      );
    })
  );
};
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
  )
  @ List.map([32, 200], ~f=n =>
      Alcotest.test_case("signature " ++ Int.to_string(n), `Quick, () =>
        budget("signature", `Signature, n)
      )
    ),
);
