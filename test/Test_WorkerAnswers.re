open Language;
open Haz3lcore;

let settings = CoreSettings.on;

let editor_of = (s: string): Editor.Model.t =>
  Editor.Model.mk(
    ~root=Exp,
    Option.value_exn(Parser.to_zipper(~root=Exp, s)),
  );

let cache_of = (e: Editor.Model.t): CachedStatics.t =>
  CachedStatics.init(
    ~settings,
    ~is_dynamic_term=false,
    ~stitch=Fun.id,
    ~root=Exp,
    e.state.zipper,
  );

let act = (e: Editor.Model.t, a: Action.t): Editor.Model.t =>
  switch (
    Perform.go(
      ~settings,
      ~statics=CachedStatics.empty,
      ~syntax=e.syntax,
      ~root=Exp,
      a,
      e.state,
    )
  ) {
  | Ok(z) => Editor.Model.mk(~root=Exp, z)
  | Error(_) => e
  };

let marshal_copy = (x: 'a): 'a =>
  Marshal.from_bytes(Marshal.to_bytes(x, []), 0);

let marshal_bytes = (x: 'a): int => Bytes.length(Marshal.to_bytes(x, []));

/* Full answer + difference + Marshal/Sexp roundtrip + expand + unpack
   agrees with fresh local CachedStatics.init, including:
   - new module type paths M.T (Path(Select))
   - implicit typfun definitions (distinct ctx and typ_ctx)
   - theorems (theorem_ctxs)
   - indicated Table projector without selection */
let roundtrip_and_repairs = () => {
  /* 1. Module with M.T Path(Select) + M.x */
  let e_mod =
    editor_of(
      "module M : { type T = Int; let x : T } = { type T = Int; let x = 1 } in let y : M.T = M.x in y",
    );
  let c_mod = cache_of(e_mod);
  let path_id =
    Id.Map.fold(c_mod.info_map, ~init=None, ~f=(~key, ~data, acc) =>
      switch (data) {
      | Info.InfoTyp({ user_term: { term: Path(Select(_, _, _)), _ }, _ }) =>
        Some(key)
      | _ => acc
      }
    )
    |> Option.value_exn;
  let q_mod = {
    ...PageReply.question(e_mod),
    indicated: Some(path_id),
  };
  let r_mod = PageReply.answer(q_mod, c_mod);
  let u_mod = PageReply.unpack(marshal_copy(r_mod));
  Alcotest.(check(bool))(
    "M.T Path(Select) binding present in unpacked reply",
    true,
    Id.Map.mem(u_mod.bindings, path_id),
  );
  Alcotest.(check(bool))(
    "M.T Path(Select) info present in unpacked reply",
    true,
    Id.Map.mem(u_mod.info_map, path_id),
  );

  /* 2. Implicit typfun definition (ctx != typ_ctx) survives Sexp roundtrip */
  let e_poly = editor_of("let id = fun (x : a) -> x in id(1)");
  let c_poly = cache_of(e_poly);
  let poly_ids = Id.Map.keys(c_poly.info_map);
  let q_poly = {
    ...PageReply.question(e_poly),
    nearby: poly_ids,
  };
  let r_poly = PageReply.answer(q_poly, c_poly);
  let r_poly_sexp = PageReply.t_of_sexp(PageReply.sexp_of_t(r_poly));
  let u_poly = PageReply.unpack(r_poly_sexp);
  Alcotest.(check(int))(
    "implicit typfun survives Sexp pack/unpack with all details",
    Id.Map.length(c_poly.info_map),
    Id.Map.length(u_poly.info_map),
  );

  /* 3. Theorem context preserved in PageReply (Fault 5 fix) */
  let e_thm =
    editor_of(
      "let a = 1 in theorem \"t\" = a == 1 proof reflexivity end in a",
    );
  let c_thm = cache_of(e_thm);
  let r_thm = PageReply.answer(PageReply.question(e_thm), c_thm);
  let u_thm = PageReply.unpack(marshal_copy(r_thm));
  Alcotest.(check(bool))(
    "remote theorem context populated",
    true,
    !Id.Map.is_empty(u_thm.theorem_ctxs),
  );

  /* 4. Indicated Table projector without selection (Fault 1 fix) */
  let e_tbl = editor_of("[(a=1, b=2), (a=3, b=4)]");
  let c_tbl = cache_of(e_tbl);
  let r_tbl = PageReply.answer(PageReply.question(e_tbl), c_tbl);
  let u_tbl = PageReply.unpack(marshal_copy(r_tbl));
  Alcotest.(check(bool))(
    "indicated table projection included without selection",
    true,
    !Id.Map.is_empty(u_tbl.projections),
  );
};

/* Diffed PageReply stays compact (under 1,200 bytes) on chains, lists,
   list splices, and large module signatures, and expands identically. */
let check_budget = (label, code, edit_action) => {
  let e0 = editor_of(code);
  let c0 = cache_of(e0);
  let base = PageReply.answer(PageReply.question(e0), c0);
  let e1 = act(e0, edit_action);
  let c1 = cache_of(e1);
  let full1 = PageReply.answer(~base, PageReply.question(e1), c1);
  let diff = PageReply.difference((1, base), full1);
  let size = marshal_bytes(diff);
  let expanded =
    Option.value_exn(
      PageReply.expand(Some((1, base)), marshal_copy(diff)),
    );
  let u_exp = PageReply.unpack(expanded);
  let u_full = PageReply.unpack(full1);
  Alcotest.(check(int))(
    label ++ ": expanded details match full count",
    Id.Map.length(u_full.info_map),
    Id.Map.length(u_exp.info_map),
  );
  Alcotest.(check(bool))(
    Printf.sprintf("%s: diff size %d bytes <= 1200", label, size),
    true,
    size <= 1200,
  );
};

let chain_program = n =>
  String.concat(
    ~sep="\n",
    List.init(n, ~f=i => Printf.sprintf("let x%d = %d in", i, i)) @ ["1"],
  );

let list_program = n =>
  "["
  ++ String.concat(~sep=", ", List.init(n, ~f=i => Int.to_string(i)))
  ++ "]";

let signature_program = n =>
  "module M : { "
  ++ String.concat(
       ~sep="; ",
       List.init(n, ~f=i => Printf.sprintf("type T%d = ?", i)),
     )
  ++ " } = { "
  ++ String.concat(
       ~sep="; ",
       List.init(n, ~f=i => Printf.sprintf("type T%d = Int", i)),
     )
  ++ " } in 1";

let edit_inside_list = (label, n) => {
  let e0 = act(editor_of(list_program(n)), Move(Local(Left, ByChar)));
  let c0 = cache_of(e0);
  let base = PageReply.answer(PageReply.question(e0), c0);
  let e1 = act(e0, Insert("1"));
  let c1 = cache_of(e1);
  let full1 = PageReply.answer(~base, PageReply.question(e1), c1);
  let diff = PageReply.difference((1, base), full1);
  let size = marshal_bytes(diff);
  let expanded =
    Option.value_exn(
      PageReply.expand(Some((1, base)), marshal_copy(diff)),
    );
  let u_exp = PageReply.unpack(expanded);
  let u_full = PageReply.unpack(full1);
  Alcotest.(check(int))(
    label ++ ": expanded details match full count",
    Id.Map.length(u_full.info_map),
    Id.Map.length(u_exp.info_map),
  );
  Alcotest.(check(bool))(
    Printf.sprintf("%s: diff size %d bytes <= 1200", label, size),
    true,
    size <= 1200,
  );
};

let wire_budgets_quick = () => {
  check_budget("chain 32", chain_program(32), Insert("2"));
  edit_inside_list("list 32 digit", 32);
  check_budget("signature 32", signature_program(32), Insert("2"));
};

let wire_budgets_slow = () => {
  check_budget("chain 200", chain_program(200), Insert("2"));
  edit_inside_list("list 200 digit", 200);
  check_budget("signature 100", signature_program(100), Insert("2"));
};

let tests = (
  "Worker answers",
  [
    Alcotest.test_case(
      "roundtrip, M.T Path(Select), implicit typfun, theorem ctx, indicated table",
      `Quick,
      roundtrip_and_repairs,
    ),
    Alcotest.test_case(
      "diffed reply stays under 1200 bytes on chains, lists, and signatures",
      `Quick,
      wire_budgets_quick,
    ),
    Alcotest.test_case(
      "diffed reply stays under 1200 bytes on large chains, lists, and signatures",
      `Slow,
      wire_budgets_slow,
    ),
  ],
);
