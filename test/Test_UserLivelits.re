open Poly;
open Alcotest;
open Language;
open Test_Evaluator_Prelude;

/* User-defined livelits: `let ^name = { type Model; type Action;
   type Expansion; init; update; view; expand } in ...` binds a livelit
   whose uses elaborate through the runtime binding, synthesizing the
   declared Expansion. */

let statics = (text: string): (Statics.Map.t, Exp.t) => {
  let term = parse_exp(text);
  Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
};

let run = (text: string): Exp.t => {
  let (_, elaborated) = statics(text);
  Evaluator.evaluate(~env=Builtins.env_init, elaborated) |> fst;
};

let run_test = (msg, expected_text, program) =>
  check(dhexp_typ, msg, run(expected_text), run(program));

let has_mark = (pred: Mark.t => bool, m: Statics.Map.t): bool =>
  Id.Map.exists(m, ~f=info =>
    switch ((info: Info.t)) {
    | InfoExp({ marks, _ }) => List.exists(marks, ~f=pred)
    | _ => false
    }
  );

/* Eager definition-site checking is the requirement (Cyrus, 2026-09-23),
   and it is what these assert. What changed with `expand` becoming a sum is
   only WHICH mark carries it.

   Before, `expand_fun` was a bare function, `sig_sub` compared its
   synthesized type against the realized signature, and a mismatch surfaced
   as the livelit-specific DefMemberMismatch. Now the livelit declares
   `type Expand`, so `Functional(f)` is checked ANALYTICALLY against
   `Model -> Expansion` at the constructor application, and the mismatch is
   an ordinary inconsistency right at the offending expression -- a more
   precise location, reported earlier, but not the livelit-specific mark.

   So these accept either: the point is that the definition does not pass. */
/* The definition is rejected: marked invalid, or a member disagreeing
   with its signature, which is an ordinary mismatch where it is written.
   (This once accepted ANY mark, so a test using it passed whatever the
   error was.) */
let def_is_marked = (m): bool =>
  has_mark(
    fun
    | Mark.InvalidLivelitDef(_)
    | Mark.ExpectationMismatch(_) => true
    | _ => false,
    m,
  );

/* A definition is a module declaring Model, Action and Expansion and
   binding init, update, view and expand. `dbl` means twice its model. */
let dbl_def = "{
type Model = Int;
type Action = Int;
type Expansion = Int;
let init = Pure(0);
let update = fun m -> fun a -> Pure(a);
let view = fun m -> Pure(Html.text(\"\"));
let expand = Functional(fun m -> m * 2)
}";

/* view returns a ViewCmd, so a sampled view is a command tree until it is
   RUN. Mirrors LivelitProj.live_html: run it, and keep the sample as it
   is when it is not a command (the stream also carries the use's own
   value). */
let run_view_sample = v =>
  switch (Haz3lcore.ViewCmdRunner.run(v)) {
  | Ok(h) => h
  | Error(_) => v
  };

/* The standard definition plus one extra member, for tests about members
   other than the four required ones. */
let def_with = (~extra: string) =>
  "{
type Model = Int;
type Action = Int;
type Expansion = Int;
let init = Pure(0);
let update = fun m -> fun a -> Pure(a);
let view = fun m -> Pure(Html.text(\"\"));
let expand = Functional(fun m -> m * 2)"
  ++ (extra == "" ? "" : ";\n" ++ extra)
  ++ "
}";

/* Everything but the declared types and expand held fixed, so a test can
   vary just the interface it is about. */
let def = (~expansion: string, ~expand: string) =>
  "{
type Model = Int;
type Action = Int;
type Expansion = "
  ++ expansion
  ++ ";
let init = Pure(0);
let update = fun m -> fun a -> Pure(a);
let view = fun m -> Pure(Html.text(\"\"));
let expand = Functional("
  ++ expand
  ++ ")
}";

let parses_as_binder = () => {
  let term = parse_exp("let ^s = 5 in 1");
  switch (term.term) {
  | Let(p, _, _) =>
    switch (p.term) {
    | Var("^s") => ()
    | _ => fail("expected pattern Var(\"^s\"), got " ++ Pat.show(p))
    }
  | _ => fail("expected a let")
  };
};

let evaluates = () =>
  run_test(
    "^dbl(21) expands and evaluates",
    "42",
    "let ^dbl = " ++ dbl_def ++ " in ^dbl(21)",
  );

let multiple_uses = () =>
  run_test(
    "each use carries its own model",
    "12",
    "let ^dbl = " ++ dbl_def ++ " in ^dbl(1) + ^dbl(2) + ^dbl(3)",
  );

let members_out_of_order = () =>
  run_test(
    "members and types are found by name, in any order",
    "42",
    "let ^dbl = {
let expand = Functional(fun m -> m * 2);
type Expansion = Int;
let view = fun m -> Pure(Html.text(\"\"));
type Model = Int;
let init = Pure(0);
type Action = Int;
let update = fun (m, a) -> a
} in ^dbl(21)",
  );

let helpers_in_def = () =>
  run_test(
    "helpers bind outside the definition module",
    "5",
    "let ^inc = (let f = fun x -> x + 1 in "
    ++ def(~expansion="Int", ~expand="fun m -> f(m)")
    ++ ") in ^inc(4)",
  );

/* detect() descends through a leading type alias, and carries it into
   scope so a declared member type may be stated in terms of it. */
let type_alias_before_def = () =>
  run_test(
    "a type alias in front of the module is in scope for Expansion",
    "42",
    "let ^dbl = (type Pct = Int in "
    ++ def(~expansion="Pct", ~expand="fun m -> m * 2")
    ++ ") in ^dbl(21)",
  );

let shadows_builtin = () =>
  run_test(
    "a user ^slider shadows the builtin",
    "105",
    "let ^slider = "
    ++ def(~expansion="Int", ~expand="fun m -> m + 100")
    ++ " in ^slider(5)",
  );

let nested_shadowing = () =>
  run_test(
    "inner livelit binding wins",
    "30",
    "let ^d = "
    ++ dbl_def
    ++ " in let ^d = "
    ++ def(~expansion="Int", ~expand="fun m -> m * 3")
    ++ " in ^d(10)",
  );

let module_helpers = () =>
  run_test(
    "helpers are ordinary module members",
    "15",
    "let ^inc = {
type Model = Int;
type Action = Int;
type Expansion = Int;
let bump = fun x -> x + 1;
let init = Pure(0);
let update = fun m -> fun a -> Pure(a);
let view = fun m -> Pure(Html.text(\"\"));
let expand = Functional(fun m -> bump(m))
} in ^inc(4) + ^inc(9)",
  );

/* `expand` is deliberately NOT in funlet form here, and cannot be: it is a
   sum, not a function, so `let expand(m) = ...` does not typecheck. That is
   a real ergonomic cost of putting the Functional/Macro choice in the
   member's type -- the one member you most want to write as a function is
   the one that can no longer be written as one. update and view still
   carry the sugar, which is what this test is about. */
let module_funlet_members = () =>
  run_test(
    "funlet-form members are recognized by name",
    "8",
    "let ^dbl = {
type Model = Int;
type Action = Int;
type Expansion = Int;
let init = Pure(0);
let update(m, a) = a;
let view(m) = Html.text(\"\");
let expand = Functional(fun m -> m * 2)
} in ^dbl(4)",
  );

/* The definition-site check: `expand` must produce the type the definition
   DECLARES as Expansion. Here Expansion is Int but expand returns a String,
   which no use-site check would be needed to catch -- the definition alone
   is already wrong. */
/* REGRESSION. The definition-site check must fire on a member whose type
   is stated through the livelit's OWN type members, not only on one whose
   wrongness is visible without them. `expand = Functional(fun m : Model -> m)` under
   `Expansion = String` types as Model -> Model; left unrealized, those
   names mean nothing outside the module, degrade to ?, and the check
   passes whatever expand returns -- which is exactly what it used to do,
   leaving the error to appear only at the uses. */
let module_expand_mismatch_through_aliases = () => {
  let (m, _) =
    statics(
      "let ^s = "
      ++ def(~expansion="String", ~expand="fun m : Model -> m")
      ++ " in ^s(1)",
    );
  check(
    bool,
    "a mismatch stated in Model/Expansion is caught at the definition",
    true,
    def_is_marked(m),
  );
};

/* A bad member type is reported, but must not unbind the livelit: its uses
   should still resolve, so they keep getting their own check rather than
   collapsing into "variable not bound". */
let module_mismatch_still_binds = () => {
  let (m, _) =
    statics(
      "let ^s = "
      ++ def(~expansion="String", ~expand="fun m : Model -> m")
      ++ " in ^s(1)",
    );
  check(
    bool,
    "the use does not become unbound",
    false,
    has_mark(
      fun
      | Mark.Free(_) => true
      | _ => false,
      m,
    ),
  );
};

let module_expand_mismatch = () => {
  let (m, _) =
    statics(
      "let ^x = {
type Model = Int;
type Action = Int;
type Expansion = Int;
let init = Pure(0);
let update = fun m -> fun a -> Pure(a);
let view = fun m -> Pure(Html.text(\"\"));
let expand = Functional(fun m -> \"not an Int\")
} in 1",
    );
  check(
    bool,
    "expand's result type is checked against Expansion at the definition",
    true,
    def_is_marked(m),
  );
};

/* The same check, on the member whose type mentions Action: `update` must
   take (Model, Action) and give back a Model. */
let module_update_mismatch = () => {
  let (m, _) =
    statics(
      "let ^x = {
type Model = Int;
type Action = Int;
type Expansion = Int;
let init = Pure(0);
let update = fun m -> fun a -> Pure(\"wrong\");
let view = fun m -> Pure(Html.text(\"\"));
let expand = Functional(fun m -> m)
} in 1",
    );
  check(
    bool,
    "update's result type is checked against Model",
    true,
    def_is_marked(m),
  );
};

/* A definition that satisfies the signature is marked at all -- the second
   analytic pass must not fire on the livelits that already work. This is
   the negative control for the whole mechanism: analyzing every definition
   against a realized signature could easily reject good ones. */
let module_well_typed_no_mismatch = () => {
  let (m, _) = statics("let ^x = " ++ dbl_def ++ " in ^x(1)");
  check(
    bool,
    "a well-typed definition is not marked",
    false,
    has_mark(_ => true, m),
  );
};

/* Figure 3's shape: init is a command that makes the splices (Sec.
   3.2.1, Fig. 3 l.8-13), update writes one (l.46-53), and the model holds
   only refs (l.3-4). */
let spliced_def = "{
type Model = (r=SpliceRef, n=Int);
type Action = Int;
type Expansion = Int;
let init =
  do r <- new_splice((IntT, Some(IntLit(3)))) in
  Pure((r=r, n=1));
let update = fun m -> fun a ->
  do _ <- set_splice((m.r, IntLit(a))) in Pure(m);
let view = fun m -> Pure(Html.text(\"\"));
let expand = Functional(fun m -> m.n)
}";

let init_makes_splices_typechecks = () => {
  let (m, _) = statics("let ^c = " ++ spliced_def ++ " in 1");
  let marks =
    Id.Map.fold(m, ~init=[], ~f=(~key as _, ~data as info, acc) =>
      switch ((info: Info.t)) {
      | InfoExp({ marks, _ }) when marks != [] =>
        acc @ List.map(marks, ~f=Mark.show)
      | _ => acc
      }
    );
  check(list(string), "Figure 3's shape typechecks", [], marks);
};

/* init PERFORMED: one New effect, the ref carrying its starting code, and
   written out as a splice, in parens, at the ref's position. */
let init_makes_splices = () => {
  let cmd = run("let ^c = " ++ spliced_def ++ " in ^c.init");
  switch (Haz3lcore.UpdateCmdRunner.run(cmd)) {
  | Error(e) => fail("init did not run: " ++ e)
  | Ok((model, effects)) =>
    let news =
      List.filter_map(
        effects,
        ~f=
          fun
          | Haz3lcore.SpliceStore.New(id, _) => Some(id)
          | _ => None,
      );
    check(int, "one splice made", 1, List.length(news));
    let written =
      Haz3lcore.SpliceStore.write_model(~effects, ~existing=[], model);
    check(
      list(string),
      "the splice is written where its ref was",
      news,
      Haz3lcore.SpliceStore.splice_ids(written),
    );
  };
};

/* new_splice and set_splice take every lift: the code a splice starts
   with, or is overwritten with, is the literal of the lifted value. */
let splice_lifts = () => {
  let code_of = cmd =>
    switch (Haz3lcore.UpdateCmdRunner.run(run(cmd))) {
    | Error(e) => fail(cmd ++ " did not run: " ++ e)
    | Ok((_, effects)) =>
      /* new_splice also declares its type; the code is in New or Set. */
      switch (
        List.filter_map(
          effects,
          ~f=
            fun
            | Haz3lcore.SpliceStore.New(_, code)
            | Haz3lcore.SpliceStore.Set(_, code) => Some(code)
            | Haz3lcore.SpliceStore.Declare(_) => None,
        )
      ) {
      | [code] => code.term
      | _ => fail(cmd ++ ": expected one splice effect")
      }
    };
  check(
    bool,
    "new_splice with a FloatLit",
    true,
    code_of("new_splice((FloatT, Some(FloatLit(2.5))))") == Atom(Float(2.5)),
  );
  check(
    bool,
    "new_splice with a StringLit",
    true,
    code_of("new_splice((StringT, Some(StringLit(\"a\"))))")
    == Atom(String("a")),
  );
  check(
    bool,
    "set_splice with a BoolLit",
    true,
    code_of("set_splice((SpliceRef((\"s\", 1)), BoolLit(false)))")
    == Atom(Bool(false)),
  );
};

/* set_splice takes quoted code: the code is the quotation's body, with
   any antiquotes filled, under fresh ids, so none of its ids is shared
   with the quotation it came from. Code built with Abs is refused. */
let splice_takes_quoted_code = () => {
  let ids_of = (e: Exp.t) => {
    let found = ref([]);
    let _ =
      Exp.map_term(
        ~f_exp=
          (continue, e) => {
            found := IdTagged.ids(e) @ found^;
            continue(e);
          },
        e,
      );
    found^;
  };
  let set = code => "set_splice((SpliceRef((\"s\", 1)), " ++ code ++ "))";
  let written = cmd =>
    switch (Haz3lcore.UpdateCmdRunner.run(run(cmd))) {
    | Error(e) => Error(e)
    | Ok((_, [Haz3lcore.SpliceStore.Set(_, code)])) => Ok(code)
    | Ok(_) => fail(cmd ++ ": expected one Set")
    };
  let expect_code = (name, cmd, text) =>
    switch (written(cmd)) {
    | Error(e) => fail(name ++ ": " ++ e)
    | Ok(code) =>
      check(
        bool,
        name,
        true,
        Exp.fast_equal(code, Test_MakeTerm.parse_exp(text)),
      )
    };
  expect_code(
    "a quotation's body",
    set("quote string_of_int(1 + 2) end"),
    "string_of_int(1 + 2)",
  );
  expect_code(
    "with its antiquote filled",
    "let k = 5 in " ++ set("quote 1 + unquote IntLit(k) end end"),
    "1 + 5",
  );
  /* Fresh ids: the quotation's own body, as evaluated, shares none. */
  let quoted = run("quote string_of_int(1 + 2) end");
  let body =
    switch (quoted.term) {
    | Quote(b) => b
    | _ => fail("not a quotation")
    };
  switch (written(set("quote string_of_int(1 + 2) end"))) {
  | Error(e) => fail(e)
  | Ok(code) =>
    check(
      bool,
      "no id shared with the quotation",
      false,
      List.exists(ids_of(code), ~f=id =>
        List.mem(ids_of(body), id, ~equal=Poly.equal)
      ),
    )
  };
  check(
    bool,
    "code built with Abs is refused",
    true,
    Result.is_error(written(set("Abs(fun v -> v)"))),
  );
};

/* The whole trip for quoted code: update sets a splice to `quote 10 * (1
   + 2) end`, the commit writes the model back (SpliceStore.write_model),
   and that is printed as program text. The text, parsed again as a use of
   the livelit, must type-check and mean the splice's value, 30, and its
   splice must read back as the quoted code. */
let quoted_splice_survives_text = () => {
  let def = "{
type Model = (r = SpliceRef);
type Action = Int;
type Expansion = Int;
let init =
  do r <- new_splice((IntT, Some(IntLit(0)))) in
  Pure((r = r));
let update = fun m -> fun a ->
  do _ <- set_splice((m.r, quote 10 * (1 + 2) end)) in Pure(m);
let view = fun m -> Pure(Html.text(\"\"));
let expand = Macro(fun m : Model -> (quote fun x -> x end, [m.r]))
}";
  let id = "00000000-0000-0000-0000-000000000002";
  let m = "(r = SpliceRef((\"" ++ id ++ "\", 0)))";
  let cmd = run("let ^q = " ++ def ++ " in ^q.update(" ++ m ++ ")(1)");
  let written =
    switch (Haz3lcore.UpdateCmdRunner.run(cmd)) {
    | Error(e) => fail("update did not run: " ++ e)
    | Ok((model, effects)) =>
      Haz3lcore.SpliceStore.write_model(~effects, ~existing=[id], model)
    };
  let model_text =
    EditingPrelude.print_seg(Test_ExpToSegment.exp_to_segment(written));
  let program = "let ^q = " ++ def ++ " in ^q(" ++ model_text ++ ")";
  let (m_, elab) = statics(program);
  let marks =
    Id.Map.fold(m_, ~init=[], ~f=(~key as _, ~data as info, acc) =>
      switch ((info: Info.t)) {
      | InfoExp({ marks, _ }) when marks != [] =>
        acc @ List.map(marks, ~f=Mark.show)
      | _ => acc
      }
    );
  check(
    list(string),
    "reparsed as " ++ model_text ++ ": typechecks",
    [],
    marks,
  );
  check(
    Test_Evaluator_Prelude.dhexp_typ,
    "means the splice's value",
    run("30"),
    Evaluator.evaluate(~env=Builtins.env_init, elab) |> fst,
  );
  /* The splice's code, read back out of the text, is the quoted code. */
  switch (Haz3lcore.Parser.to_term(model_text, ~root=Exp)) {
  | None => fail("the model did not parse: " ++ model_text)
  | Some(model) =>
    let rec strip = (e: Exp.t): Exp.t =>
      switch (e.term) {
      | Parens(e) => strip(e)
      | _ => e
      };
    let field =
      switch (strip(model).term) {
      | Tuple([{ term: TupLabel(_, v), _ }])
      | TupLabel(_, v) => strip(v)
      | _ => fail("not the model: " ++ model_text)
      };
    check(
      bool,
      "the splice holds 10 * (1 + 2)",
      true,
      Exp.fast_equal(field, Test_MakeTerm.parse_exp("10 * (1 + 2)")),
    );
  };
};

/* The printed marks of a statics map, as the editor would show them.
   (Test_ExpansionErrors has the same helper, but depends on this file.) */
let error_messages = (m: Statics.Map.t): list(string) =>
  Id.Map.fold(m, ~init=[], ~f=(~key as _, ~data as info, acc) =>
    switch (Info.marks_of(info)) {
    | [] => acc
    | marks => [Haz3lcore.ErrorPrint.string_of_marks(info, marks), ...acc]
    }
  )
  |> List.dedup_and_sort(~compare=String.compare);

/* new_splice's declared type is kept (Sec. 3.2.1): in the text, as an
   ascription outside the splice, `(3 : Int)`, which survives reload, is
   checked by Hazel's own ascription, and is what the Macro check sees. */
let splice_types_are_kept = () => {
  /* 1. The runner declares it. */
  switch (
    Haz3lcore.UpdateCmdRunner.run(run("new_splice((IntT, Some(IntLit(3))))"))
  ) {
  | Error(e) => fail(e)
  | Ok((_, effects)) =>
    check(
      bool,
      "new_splice declares Int",
      true,
      List.exists(
        effects,
        ~f=
          fun
          | Haz3lcore.SpliceStore.Declare(_, { term: Atom(Int), _ }) => true
          | _ => false,
      ),
    )
  };
  /* 2. The write-back puts it in the text. */
  switch (
    Haz3lcore.UpdateCmdRunner.run(
      run("let ^c = " ++ spliced_def ++ " in ^c.init"),
    )
  ) {
  | Error(e) => fail(e)
  | Ok((model, effects)) =>
    let written =
      Haz3lcore.SpliceStore.write_model(~effects, ~existing=[], model);
    let text =
      EditingPrelude.print_seg(Test_ExpToSegment.exp_to_segment(written));
    check(
      bool,
      "written as (3 : Int), in " ++ text,
      true,
      Str.string_match(Str.regexp(".*(3 *: *Int)"), text, 0),
    );
    check(
      list(string),
      "the declared type is read back by id",
      Haz3lcore.SpliceStore.splice_ids(written),
      List.map(Haz3lcore.SpliceStore.declared_types(written), ~f=fst),
    );
  };
  /* 3. Reload splices the code, not the ascription. */
  let spliced_code = text =>
    switch (Haz3lcore.Parser.to_segment(text, ~root=Exp)) {
    | None => fail("did not parse: " ++ text)
    | Some(seg) =>
      switch (Haz3lcore.LivelitProj.splice_marked_fields(seg)) {
      | None => fail("nothing marked in " ++ text)
      | Some(seg') =>
        let rec contents = (seg: Haz3lcore.Base.segment) =>
          List.concat_map(seg, ~f=(p: Haz3lcore.Base.piece) =>
            switch (p) {
            | Splice(sp) => [EditingPrelude.print_seg(sp.content)]
            | Tile(t) => List.concat_map(t.children, ~f=contents)
            | _ => []
            }
          );
        (
          contents(seg'),
          Haz3lcore.LivelitProj.splice_marked_fields(seg') == None,
        );
      }
    };
  let (codes, idempotent) = spliced_code("^c((r = (1 : Int), n = 2))");
  check(list(string), "only the code is spliced", ["1"], codes);
  check(bool, "marking twice changes nothing", true, idempotent);
  /* An ascription binds tighter than `*`: `(x * 10 : Int)` is
     x * (10 : Int), not typed code, so it is spliced whole; compound
     typed code is written with parens of its own, which stay inside. */
  let (codes, _) = spliced_code("^c((r = (x * 10 : Int), n = 2))");
  check(list(string), "x * 10 : Int is not split", ["x * 10 : Int"], codes);
  let (codes, idempotent) =
    spliced_code("^c((r = ((x * 10) : Int), n = 2))");
  check(
    list(string),
    "((x * 10) : Int) splices (x * 10)",
    ["(x * 10)"],
    codes,
  );
  check(bool, "marking twice changes nothing", true, idempotent);
  /* The write-back parenthesizes compound typed code, so it reads back as
     the same term: Asc of the code, not an operator over an Asc. */
  let id = "00000000-0000-0000-0000-000000000003";
  switch (
    Haz3lcore.UpdateCmdRunner.run(
      run(
        "let ^c = "
        ++ spliced_def
        ++ " in do _ <- set_splice((SpliceRef((\""
        ++ id
        ++ "\", 0)), quote 10 * 3 end)) in Pure((r = SpliceRef((\""
        ++ id
        ++ "\", 0)), n = 1))",
      ),
    )
  ) {
  | Error(e) => fail("set_splice did not run: " ++ e)
  | Ok((model, effects)) =>
    let written =
      Haz3lcore.SpliceStore.write_model(
        ~effects,
        ~existing=[id],
        ~declared=[(id, IdTagged.FreshGrammar.Typ.int())],
        model,
      );
    let text =
      EditingPrelude.print_seg(Test_ExpToSegment.exp_to_segment(written));
    switch (Haz3lcore.Parser.to_term(text, ~root=Exp)) {
    | None => fail("did not parse: " ++ text)
    | Some(back) =>
      let rec field = (e: Exp.t) =>
        switch (e.term) {
        | Parens(e) => field(e)
        | Tuple([{ term: TupLabel(_, v), _ }, ..._]) => v
        | _ => fail("not the model: " ++ text)
        };
      let rec strip = (e: Exp.t) =>
        switch (e.term) {
        | Parens(e) => strip(e)
        | _ => e
        };
      check(
        bool,
        "printed as " ++ text ++ ", it reads back as (10 * 3) : Int",
        true,
        switch (strip(field(back)).term) {
        | Asc({ term: Parens({ term: BinOp(_), _ }), _ }, _) => true
        | _ => false
        },
      );
    };
  };
  /* 4. The ascription checks the client's code. */
  let use = model => "let ^c = " ++ spliced_def ++ " in ^c(" ++ model ++ ")";
  let errors = text => error_messages(fst(statics(text)));
  check(
    list(string),
    "an Int splice",
    [],
    errors(use("(r = (1 : Int), n = 1)")),
  );
  check(
    bool,
    "a String in an Int splice is an error",
    true,
    errors(use("(r = (\"hi\" : Int), n = 1)")) != [],
  );
};

/* 5. The Macro check (Fig. 5, premise 5) sees the declared type: a hole
   declared Int cannot feed code taking a String, where an untyped hole,
   of unknown type, can. */
let macro_sees_declared_type = () => {
  let def = "{
type Model = (r = SpliceRef);
type Action = Int;
type Expansion = String;
let init = Pure((r = SpliceRef((\"x\", 0))));
let update = fun m -> fun a -> Pure(m);
let view = fun m -> Pure(Html.text(\"\"));
let expand = Macro(fun m : Model -> (quote fun s : String -> s end, [m.r]))
}";
  let errors = model =>
    error_messages(
      fst(statics("let ^s = " ++ def ++ " in ^s(" ++ model ++ ")")),
    );
  check(list(string), "an untyped hole fits", [], errors("(r = (?))"));
  check(
    bool,
    "a hole declared Int does not",
    true,
    errors("(r = (? : Int))") != [],
  );
};

/* A StringLit's code is written into the program text, so it must print
   as a string that parses back to itself, quotes and backslashes too. */
let string_lift_survives_text = () => {
  let lift = v =>
    Haz3lcore.SpliceStore.code_of_exp(
      IdTagged.FreshGrammar.Exp.(
        ap(Forward, constructor("StringLit", None), string(v))
      ),
    );
  /* A backslash is kept as written, so it prints and parses back. */
  let v = "a \\ b";
  switch (lift(v)) {
  | Error(e) => fail(e)
  | Ok(code) =>
    let text =
      EditingPrelude.print_seg(Test_ExpToSegment.exp_to_segment(code));
    switch (Haz3lcore.Parser.to_term(text, ~root=Exp)) {
    | Some({ term: Atom(String(back)), _ }) =>
      check(string, "printed as " ++ text ++ ", parsed back", v, back)
    | _ => fail("did not parse back to a string: " ++ text)
    };
  };
  /* A double quote cannot be spelled by a Hazel literal, and would corrupt
     the text: built here rather than parsed, as a widget would compute
     it, and refused. */
  check(
    bool,
    "a double quote is refused",
    true,
    Result.is_error(lift("say \"hi\"")),
  );
};

/* A ref that passed through an annotated helper arrives wrapped (an Asc
   from the annotation), and must still be written as its splice, not as
   a literal. Splices, Dynamically (draft) wrote SpliceRef("...", ?) into
   its text this way. */
let wrapped_ref_is_written = () => {
  let def = "{
type Model = (refs = [SpliceRef]);
type Action = Int;
type Expansion = Int;
let ins : ([SpliceRef], SpliceRef) -> [SpliceRef] = fun (xs, r) -> r :: xs;
let init = Pure((refs = []));
let update = fun m -> fun a ->
  do r <- new_splice(IntT, None) in Pure((refs = ins((m.refs, r))));
let view = fun m -> Pure(Html.text(\"\"));
let expand = Functional(fun m -> 0)
}";
  switch (
    Haz3lcore.UpdateCmdRunner.run(
      run("let ^cells = " ++ def ++ " in ^cells.update((refs = []))(0)"),
    )
  ) {
  | Error(e) => fail("update did not run: " ++ e)
  | Ok((model, effects)) =>
    let written =
      Haz3lcore.SpliceStore.write_model(~effects, ~existing=[], model);
    check(
      int,
      "the new ref is written as a splice",
      1,
      List.length(Haz3lcore.SpliceStore.splice_ids(written)),
    );
  };
};

/* Loading a use from TEXT rebuilds its splices from their parens (the
   projector's init). A labeled field's value in parens, and each element
   in parens of a list literal: Splices, Dynamically keeps its row as
   refs = [(...), (...)], which a reload used to drop. Marking twice
   changes nothing. */
let rec count_splices = (seg: Haz3lcore.Base.segment): int =>
  List.fold_left(seg, ~init=0, ~f=(n, p: Haz3lcore.Base.piece) =>
    switch (p) {
    | Tile(t) =>
      n
      + List.fold_left(t.children, ~init=0, ~f=(m, c) =>
          m + count_splices(c)
        )
    | Splice(sp) => n + 1 + count_splices(sp.content)
    | _ => n
    }
  );

let text_reload_rebuilds_splices = () => {
  let marked = text =>
    switch (Haz3lcore.Parser.to_segment(text, ~root=Exp)) {
    | None => fail("did not parse: " ++ text)
    | Some(seg) =>
      switch (Haz3lcore.LivelitProj.splice_marked_fields(seg)) {
      | None => (0, None)
      | Some(seg') => (
          count_splices(seg'),
          Haz3lcore.LivelitProj.splice_marked_fields(seg'),
        )
      }
    };
  let (n, again) = marked("^c((r = (1), n = 2))");
  check(int, "a labeled field in parens", 1, n);
  check(bool, "marking twice changes nothing", true, again == None);
  let (n, again) = marked("^cells((orient = Row, refs = [(1), (2), 3]))");
  check(int, "list elements in parens, not bare ones", 2, n);
  check(bool, "marking twice changes nothing", true, again == None);
};

/* The Splices, Dynamically slide's own view, read from the slide, applied
   to three refs and RUN: its answer must be Html. */
/* From the repository root locally, from _build/default/test under CI's
   `dune test`: try both rather than depend on the working directory. */
let read_file = path => {
  let path =
    List.find(
      [path, Filename.concat("../../..", path)],
      ~f=Stdlib.Sys.file_exists,
    )
    |> Option.value(~default=path);
  let s = In_channel.read_all(path);
  s;
};

let row_view_of = (path, ()) => {
  let slide = read_file(path);
  let cut = {
    let marker = "\n} in";
    let rec find = i =>
      if (i + String.length(marker) > String.length(slide)) {
        fail("no end of the ^cells definition");
      } else if (String.sub(slide, ~pos=i, ~len=String.length(marker))
                 == marker) {
        i + String.length(marker);
      } else {
        find(i + 1);
      };
    find(0);
  };
  let program =
    String.sub(slide, ~pos=0, ~len=cut)
    ++ " ^cells.view((orient = Row, refs = [SpliceRef((\"a\", 1)), "
    ++ "SpliceRef((\"b\", 2)), SpliceRef((\"c\", ?))]))";
  let (m, _) = statics(program);
  let marks =
    Id.Map.fold(m, ~init=[], ~f=(~key as _, ~data as info, acc) =>
      switch ((info: Info.t)) {
      | InfoExp({ marks, _ }) when marks != [] =>
        acc @ List.map(marks, ~f=Mark.show)
      | _ => acc
      }
    );
  check(list(string), path ++ ": typechecks", [], marks);
  let v = run(program);
  switch (Haz3lcore.ViewCmdRunner.run(v)) {
  | Ok(h) =>
    check(
      bool,
      path ++ ": the view answers Html",
      true,
      Haz3lcore.MvuShape.is_html(h),
    )
  | Error(e) =>
    fail(
      "view did not run: "
      ++ e
      ++ "\n  evaluated to: "
      ++ String.sub(
           Exp.show(v),
           ~pos=0,
           ~len=min(1500, String.length(Exp.show(v))),
         ),
    )
  };
};

/* Color (Figure 3)'s own init, in the paper's form (l.8-13): four
   new_splices starting at 0, 0, 0 and 100, answered positionally. */
let color_init = () => {
  let def = "{
type Expansion = (r = Int, g = Int, b = Int, a = Int);
type Model = (r = SpliceRef, g = SpliceRef, b = SpliceRef, a = SpliceRef);
type Action = Int;
let init =
  do r <- new_splice(IntT, Some(IntLit(0))) in
  do g <- new_splice(IntT, Some(IntLit(0))) in
  do b <- new_splice(IntT, Some(IntLit(0))) in
  do a <- new_splice(IntT, Some(IntLit(100))) in
  Pure((r, g, b, a));
let update = fun m -> fun a -> Pure(m);
let view = fun m -> Pure(Html.text(\"\"));
let expand = Functional(fun m -> (r = 0, g = 0, b = 0, a = 0))
}";
  let (m, _) = statics("let ^color = " ++ def ++ " in 1");
  check(bool, "typechecks", false, has_mark(_ => true, m));
  switch (
    Haz3lcore.UpdateCmdRunner.run(
      run("let ^color = " ++ def ++ " in ^color.init"),
    )
  ) {
  | Error(e) => fail("init did not run: " ++ e)
  | Ok((model, effects)) =>
    let codes =
      List.filter_map(
        effects,
        ~f=
          fun
          | Haz3lcore.SpliceStore.New(_, code) =>
            switch (code.term) {
            | Atom(Int(n)) => Bigint.to_int(n)
            | _ => None
            }
          | _ => None,
      );
    check(list(int), "four splices, 0 0 0 100", [0, 0, 0, 100], codes);
    let written =
      Haz3lcore.SpliceStore.write_model(~effects, ~existing=[], model);
    check(
      int,
      "all four written into the model",
      4,
      List.length(Haz3lcore.SpliceStore.splice_ids(written)),
    );
  };
};

/* update's set_splice: a Set effect, and the commit writes a FRESH splice
   in place of the old one, so reattaching by id cannot restore the old
   code; the ref is decoded from its position next pass. */
let set_splice_rewrites = () => {
  let id = "00000000-0000-0000-0000-000000000001";
  let m = "(r=SpliceRef((\"" ++ id ++ "\", 3)), n=1)";
  let cmd =
    run("let ^c = " ++ spliced_def ++ " in ^c.update(" ++ m ++ ")(7)");
  switch (Haz3lcore.UpdateCmdRunner.run(cmd)) {
  | Error(e) => fail("update did not run: " ++ e)
  | Ok((model, effects)) =>
    let sets =
      List.filter_map(
        effects,
        ~f=
          fun
          | Haz3lcore.SpliceStore.Set(i, _) => Some(i)
          | _ => None,
      );
    check(list(string), "one set, of that splice", [id], sets);
    let written =
      Haz3lcore.SpliceStore.write_model(~effects, ~existing=[id], model);
    let ids = Haz3lcore.SpliceStore.splice_ids(written);
    check(int, "one splice written", 1, List.length(ids));
    check(bool, "under a fresh id", false, ids == [id]);
  };
};

/* A do-block is in one monad (Sec. 3.2.4): update may not evaluate a
   splice. The same bind in view is the control. */
let bind_def = (~update: string, ~view: string) =>
  "let ^x = {
type Model = Int;
type Action = Int;
type Expansion = Int;
let init = Pure(0);
let update = fun m -> fun a -> "
  ++ update
  ++ ";
let view = fun m -> "
  ++ view
  ++ ";
let expand = Functional(fun m -> m)
} in 1";

let bind_stays_in_its_monad = () => {
  let eval_then = k => "do _ <- eval_splice(SpliceRef((\"s\", 7))) in " ++ k;
  let (m, _) =
    statics(
      bind_def(~update=eval_then("Pure(m)"), ~view="Pure(Html.text(\"\"))"),
    );
  check(bool, "update cannot eval_splice", true, has_mark(_ => true, m));
  let (m, _) =
    statics(
      bind_def(~update="Pure(m)", ~view=eval_then("Pure(Html.text(\"\"))")),
    );
  check(bool, "view can", false, has_mark(_ => true, m));
};

/* Named, because the fixture has other unused binders (update's `a`). */
let warns_unused = (name: string, m: Statics.Map.t): bool =>
  Id.Map.exists(m, ~f=info =>
    List.mem(
      Info.warnings_of(info),
      Warning.Pat(UnusedVar(name)),
      ~equal=Poly.equal,
    )
  );

/* A variable a do binds, and the body uses, is not unused. */
let bind_vars_counted_used = () => {
  let view = use =>
    bind_def(
      ~update="Pure(m)",
      ~view=
        "do r <- eval_splice(SpliceRef((\"s\", 7))) in Pure(Html.text("
        ++ use
        ++ "))",
    );
  let (m, _) =
    statics(view("case r | Some(_) => \"y\" | None => \"n\" end"));
  check(bool, "used: no warning", false, warns_unused("r", m));
  let (m, _) = statics(view("\"n\""));
  check(bool, "unused: warned", true, warns_unused("r", m));
};

/* Each splice command EVALUATES to its one-node command tree. They did
   not: a bare `fun` builtin has no closure, so applying one was Indet,
   and every runner saw a stuck application instead of a command. */
let splice_commands_evaluate = () =>
  List.iter(
    [
      ("new_splice((IntT, None))", "NewSplice"),
      ("set_splice((SpliceRef((\"s\", 7)), ?))", "SetSplice"),
      ("eval_splice(SpliceRef((\"s\", 7)))", "EvalSplice"),
      ("editor((SpliceRef((\"s\", 7)), FixedWidth(6)))", "Editor"),
      ("result_view((SpliceRef((\"s\", 7)), FixedWidth(6)))", "ResultView"),
    ],
    ~f=((src, ctor)) =>
    check(
      option(string),
      src,
      Some(ctor),
      Option.map(Haz3lcore.MvuShape.of_constructor_raw(run(src)), ~f=fst),
    )
  );

/* editor runs (Sec. 3.2.3): its answer is Html holding a Splice node for
   the ref, which HazelDOM resolves to the projector's own splice when it
   draws. The do is at top level, so its first command sets the monad. */
let editor_runs = () => {
  let v =
    run(
      "do e <- editor((SpliceRef((\"s\", 7)), FixedWidth(6))) in "
      ++ "Pure(Html.div([], [e]))",
    );
  let children = h =>
    Haz3lcore.MvuShape.(
      switch (of_constructor_raw(h)) {
      | Some(("Div", b)) =>
        switch (of_tuple(b)) {
        | Some([_, cs]) => of_list(cs)
        | _ => None
        }
      | _ => None
      }
    );
  let id =
    switch (Haz3lcore.ViewCmdRunner.run(v)) {
    | Error(e) => fail("editor did not run: " ++ e)
    | Ok(html) =>
      Haz3lcore.MvuShape.(
        switch (Option.map(children(html), ~f=List.map(~f=children))) {
        | Some([Some([sp])]) =>
          switch (of_constructor_raw(sp)) {
          | Some(("Splice", r)) =>
            switch (of_constructor(strip_wrappers(r))) {
            | Some(("SpliceRef", p)) =>
              switch (of_tuple(p)) {
              | Some([s, _]) => of_string(s)
              | _ => None
              }
            | _ => None
            }
          | _ => None
          }
        | _ => None
        }
      )
    };
  check(option(string), "the editor holds the ref's splice", Some("s"), id);
};

/* eval_splice reads the value its ref carries from this run (Sec. 3.2.3):
   Val when the code reduced, Indet when it did not -- a hole here. */
let eval_splice_reads_the_run = () => {
  let read = code =>
    run(
      "do x <- eval_splice(SpliceRef((\"s\", "
      ++ code
      ++ "))) in Pure(case x | Some(Val(n)) => n | Some(Indet) => -1 "
      ++ "| None => -2 end)",
    );
  let answer = code =>
    switch (Haz3lcore.ViewCmdRunner.run(read(code))) {
    | Ok(v) => Haz3lcore.MvuShape.of_int(v)
    | Error(e) => fail("eval_splice did not run: " ++ e)
    };
  check(option(int), "a value", Some(7), answer("3 + 4"));
  check(option(int), "a hole is indeterminate", Some(-1), answer("?"));
};

/* A let in a do-block that shadows the name it matches on, as a slide
   would write `let b = case b | Some(Val(n)) => n | _ => 0 end`. The
   body's closure is substituted away when the command runs, and that once
   renamed the definition's b along with the binder, to an unbound b', so
   the run answered an unreduced case. */
let shadowing_let_in_a_do_block = () => {
  let answer = body =>
    switch (
      Haz3lcore.ViewCmdRunner.run(
        run("do b <- eval_splice(SpliceRef((\"b\", 60))) in " ++ body),
      )
    ) {
    | Ok(v) => Haz3lcore.MvuShape.of_int(v)
    | Error(e) => fail("the command did not run: " ++ e)
    };
  check(
    option(int),
    "a fresh name",
    Some(60),
    answer("let c = case b | Some(Val(n)) => n | _ => 0 end in Pure(c)"),
  );
  check(
    option(int),
    "the same name",
    Some(60),
    answer("let b = case b | Some(Val(n)) => n | _ => 0 end in Pure(b)"),
  );
};

/* (foreign-ref design) Foreign data lives in ForeignStore, not in the
   text: an update's foreign_set writes the store when the run succeeds,
   the ref in the model keeps the value it started from, and foreign_get
   and foreign_query read the store. */
let foreign_store_round_trip = () => {
  let ref_of = cmd =>
    switch (Haz3lcore.UpdateCmdRunner.run(run(cmd))) {
    | Error(e) => fail("the update did not run: " ++ e)
    | Ok((model, _)) =>
      switch (Haz3lcore.UpdateCmdRunner.foreign_ref(model)) {
      | Some(r) => r
      | None => fail("the model is not a ForeignRef")
      }
    };
  let (id, init) =
    ref_of("do r <- foreign_new(1) in do _u <- foreign_set(r, 5) in Pure(r)");
  check(dhexp_typ, "the ref keeps its first value", run("1"), init);
  check(
    option(dhexp_typ),
    "the store holds the new one",
    Some(run("5")),
    ForeignStore.find(id),
  );
  let r = "ForeignRef(\"" ++ id ++ "\", 1)";
  /* (foreign_get is not checked here: outside a livelit's typed update
     or view, a `do` over it, which is both an UpdateCmd and a ViewCmd,
     answers neither command) */
  check(
    dhexp_typ,
    "foreign_query reads the store",
    run("6"),
    run("foreign_query(" ++ r ++ ", fun x -> x + 1, 1.)"),
  );
  check(
    dhexp_typ,
    "an id with nothing stored reads the ref's own value",
    run("4"),
    run("foreign_query(ForeignRef(\"never-stored\", 3), fun x -> x + 1, 1.)"),
  );
};

/* foreign_get is both an UpdateCmd and a ViewCmd, so a `do` over it takes
   the monad of the update or view it is in, and each runner runs it. */
let foreign_get_in_update_and_view = () => {
  let def = "{
type Model = ForeignRef;
type Action = Int;
type Expansion = Int;
let init = foreign_new(1);
let update = fun r : Model -> fun a : Action ->
  do m <- foreign_get(r) in do _u <- foreign_set(r, m + a) in Pure(r);
let view = fun r : Model ->
  do m <- foreign_get(r) in Pure(Html.text(string_of_int(m)));
let expand = Functional(fun r : Model -> 0)
}";
  let r = "ForeignRef(\"foreign-get-test\", 1)";
  switch (
    Haz3lcore.UpdateCmdRunner.run(
      run("let ^fg = " ++ def ++ " in ^fg.update(" ++ r ++ ")(4)"),
    )
  ) {
  | Error(e) => fail("the update did not run: " ++ e)
  | Ok(_) => ()
  };
  check(
    option(dhexp_typ),
    "the update read the ref and wrote 1 + 4",
    Some(run("5")),
    ForeignStore.find("foreign-get-test"),
  );
  switch (
    Haz3lcore.ViewCmdRunner.run(
      run("let ^fg = " ++ def ++ " in ^fg.view(" ++ r ++ ")"),
    )
  ) {
  | Error(e) => fail("the view did not run: " ++ e)
  | Ok(h) =>
    check(dhexp_typ, "the view read the store", run("Html.text(\"5\")"), h)
  };
};

/* foreign.hz's ^tape: its update and view, each a `do` over foreign_get,
   run under the interpreter. */
let foreign_slide_runs = () => {
  let slide = read_file("hazel-programs/docs/livelits/foreign.hz");
  let defs =
    switch (String.substr_index(slide, ~pattern="# ---- The use")) {
    | Some(i) => String.prefix(slide, i)
    | None => fail("foreign.hz has no use section")
    };
  let r = "ForeignRef(\"foreign-slide-test\", [])";
  switch (
    Haz3lcore.UpdateCmdRunner.run(
      run(defs ++ "^tape.update(" ++ r ++ ")(Grow(2))"),
    )
  ) {
  | Error(e) => fail("^tape's update did not run: " ++ e)
  | Ok(_) => ()
  };
  check(
    bool,
    "the update stored the tape",
    true,
    Option.is_some(ForeignStore.find("foreign-slide-test")),
  );
  check(
    dhexp_typ,
    "two rows in the store",
    run("2"),
    run(defs ++ "length(foreign_query(" ++ r ++ ", fun g -> g, 1.))"),
  );
  switch (
    Haz3lcore.ViewCmdRunner.run(run(defs ++ "^tape.view(" ++ r ++ ")"))
  ) {
  | Error(e) => fail("^tape's view did not run: " ++ e)
  | Ok(_) => ()
  };
};

/* (^ticket(1071)) a field read or a case on a query value elaborates to
   foreign_query, so it reads the store */
let query_elaborates = () => {
  let q = "let q = (foreign_ref = ForeignRef(\"query-test\", 3), period = 1., project = fun x : Int -> (n = x, m = x + 1)) in ";
  let calls = (e: Exp.t): int => {
    let n = ref(0);
    let _ =
      Exp.map_term(
        ~f_exp=
          (continue, e: Exp.t) => {
            switch (e.term) {
            | Var("foreign_query") => incr(n)
            | _ => ()
            };
            continue(e);
          },
        e,
      );
    n^;
  };
  check(int, "a field read", 1, calls(snd(statics(q ++ "q.n"))));
  check(
    int,
    "a case",
    1,
    calls(snd(statics(q ++ "case q | (n = a, m = b) => a + b end"))),
  );
  check(dhexp_typ, "the field, before a write", run("3"), run(q ++ "q.n"));
  ForeignStore.set("query-test", run("10"));
  check(dhexp_typ, "the field, after a write", run("11"), run(q ++ "q.m"));
  check(
    dhexp_typ,
    "the case, after a write",
    run("21"),
    run(q ++ "case q | (n = a, m = b) => a + b end"),
  );
};

/* result_view draws the value its ref carries (Sec. 3.2.3, "Result
   Rendering"): Some(Html) holding a SpliceResult of the ref, sized like
   editor's, when the code reduced to a value, and None when eval_splice
   would say Indet -- a hole here. */
let result_view_draws_the_run = () => {
  open Haz3lcore.MvuShape;
  let answer = code =>
    switch (
      Haz3lcore.ViewCmdRunner.run(
        run(
          "result_view((SpliceRef((\"s\", " ++ code ++ ")), FixedWidth(6)))",
        ),
      )
    ) {
    | Ok(v) => v
    | Error(e) => fail("result_view did not run: " ++ e)
    };
  /* Some(Div(attrs, [SpliceResult(SpliceRef((id, v)))])) -> (id, v) */
  let drawn = v =>
    switch (of_constructor_raw(v)) {
    | Some(("Some", h)) =>
      switch (of_constructor_raw(h)) {
      | Some(("Div", b)) =>
        switch (Option.bind(of_tuple(b), ~f=l => List.nth(l, 1))) {
        | Some(cs) =>
          switch (of_list(cs)) {
          | Some([sr]) =>
            switch (of_constructor_raw(sr)) {
            | Some(("SpliceResult", r)) =>
              switch (of_constructor(strip_wrappers(r))) {
              | Some(("SpliceRef", p)) =>
                switch (of_tuple(p)) {
                | Some([s, x]) =>
                  Option.map(of_string(s), ~f=s => (s, of_int(x)))
                | _ => None
                }
              | _ => None
              }
            | _ => None
            }
          | _ => None
          }
        | None => None
        }
      | _ => None
      }
    | _ => None
    };
  check(
    option(pair(string, option(int))),
    "a value is drawn",
    Some(("s", Some(7))),
    drawn(answer("3 + 4")),
  );
  check(
    option(string),
    "a hole has no result",
    Some("None"),
    Option.map(of_constructor_raw(answer("?")), ~f=fst),
  );
};

/* The rewrite a use's model argument gets is directed by Model: a marked
   field becomes a bare ref where Model says SpliceRef, the stopgap pair
   where it says (ref=SpliceRef, value=t), and is left as code elsewhere.
   Built by hand: only the editor makes Splice terms, never the parser. */
let rewrite_follows_model = () => {
  open IdTagged.FreshGrammar;
  let marked = n => {
    let code = Exp.int(n);
    Exp.parens({
      ...Exp.int(n),
      term: Splice(code),
    });
  };
  let arg =
    Exp.tuple([
      Exp.tup_label(Exp.label("r"), marked(1)),
      Exp.tup_label(Exp.label("p"), marked(2)),
      Exp.tup_label(Exp.label("n"), marked(3)),
    ]);
  let model_t =
    Typ.prod([
      Typ.tup_label(Typ.label("r"), Typ.var("SpliceRef")),
      Typ.tup_label(
        Typ.label("p"),
        Typ.prod([
          Typ.tup_label(Typ.label("ref"), Typ.var("SpliceRef")),
          Typ.tup_label(Typ.label("value"), Typ.int()),
        ]),
      ),
      Typ.tup_label(Typ.label("n"), Typ.int()),
    ]);
  let out =
    UserLivelit.expose_splice_refs(
      ~ctx=Builtins.ctx_init(Some(Int)),
      ~model_t,
      arg,
    );
  let shape = (e: Exp.t) =>
    switch (e.term) {
    | Ap(_, { term: Constructor("SpliceRef", _), _ }, _) => "ref"
    | Let(_, _, _) => "pair"
    | Parens({ term: Splice(_), _ }) => "code"
    | _ => "other"
    };
  let shapes =
    switch (out.term) {
    | Tuple(fs) =>
      List.map(fs, ~f=(f: Exp.t) =>
        switch (f.term) {
        | TupLabel(_, v) => shape(v)
        | _ => "unlabeled"
        }
      )
    | _ => []
    };
  check(list(string), "ref, pair, code", ["ref", "pair", "code"], shapes);
};

/* A livelit that lacks members is a MODULE that lacks members, and says so
   with the module system's own mark. DefMissingMembers and DefMissingTypes
   were livelit-specific restatements of it; ModuleMissingMembers already
   carries both kinds, since ModuleHelpers.member_names is
   value_names @ type_names. This fixture declares no types either, so all
   five are named. */
let module_missing_members = () => {
  let (m, _) =
    statics("let ^x = {let init = 0; let view = fun m -> 0} in 1");
  let named = (want: list(string)) =>
    has_mark(
      fun
      | Mark.ModuleMissingMembers(names) =>
        List.for_all(want, ~f=w => List.mem(names, w, ~equal=Poly.equal))
      | _ => false,
      m,
    );
  check(
    bool,
    "missing value members reported by name",
    true,
    named(["update", "expand"]),
  );
  check(
    bool,
    "missing type members reported the same way",
    true,
    named(["Model", "Action", "Expansion"]),
  );
};

/* Build the livelit the adapter would put in the context, or fail. */
let mk_ll = (def_text: string): LivelitCtx.raw_livelit => {
  let def_user = parse_exp(def_text);
  let ctx = Builtins.ctx_init(Some(Int));
  let (m, def_elab) = Statics.mk(CoreSettings.on, ctx, def_user);
  switch (
    UserLivelit.mk(~ctx, ~m, ~name="s", ~id=Id.invalid, ~def_user, ~def_elab)
  ) {
  | (Some(ll), _) => ll
  | (None, _) => fail("adapter rejected a well-formed module definition")
  };
};

let module_adapter = () => {
  let ll = mk_ll(def_with(~extra="let shape = Tab(30, 5)"));
  check(
    dhexp_typ,
    "model_default is the init member, a command the trigger runs",
    parse_exp("Pure(0)"),
    ll.model_default,
  );
  check(
    bool,
    "shape member sets the projector shape",
    true,
    ll.shape
    == {
         horizontal: 30,
         vertical: Tab(4) /* 5 lines = 4 linebreaks */
       },
  );
};

/* Each LivelitShape constructor, since the vertical is derived: Inline is one
   line, Block and Tab are h LINES and the internal count is linebreaks. A
   one-line Block or Tab degenerates to Inline. */
let shape_member = () => {
  let shape = (s: string) =>
    mk_ll(def_with(~extra="let shape = " ++ s)).shape;
  let expect = (s, want: Util.ProjectorShape.t) =>
    check(bool, s, true, shape(s) == want);
  expect(
    "Inline(20)",
    {
      horizontal: 20,
      vertical: Inline,
    },
  );
  expect(
    "Block(32, 8)",
    {
      horizontal: 32,
      vertical: Block(7),
    },
  );
  expect(
    "Tab(16, 5)",
    {
      horizontal: 16,
      vertical: Tab(4),
    },
  );
  expect(
    "Block(12, 1)",
    {
      horizontal: 12,
      vertical: Inline,
    },
  );
  /* no shape member at all falls back to the default */
  check(
    bool,
    "default shape without the member",
    true,
    mk_ll(def_with(~extra="")).shape == UserLivelit.default_shape,
  );
};

/* A shape computed rather than written -- as ^choice counts its buttons'
   rows -- is not a literal, so the static reading gives the default, and
   the projector evaluates the definition for it (evaluated_shape). */
let computed_shape_member = () => {
  let ll = mk_ll(def_with(~extra="let shape = Block(18 * 2, 1 + 2)"));
  check(
    bool,
    "the static reading falls back to the default",
    true,
    ll.shape == UserLivelit.default_shape,
  );
  let evaluated =
    Option.bind(ll.user_def, ~f=Haz3lcore.LivelitProj.evaluated_shape);
  check(
    bool,
    "evaluating the definition gives the shape",
    true,
    evaluated
    == Some(
         {
           horizontal: 36,
           vertical: Block(2),
         }: Util.ProjectorShape.t,
       ),
  );
  /* a function of the model is model_shape's, not this */
  let by_model =
    mk_ll(def_with(~extra="let shape = fun _m -> Inline(20)")).user_def;
  check(
    bool,
    "a shape function is left alone",
    true,
    Option.bind(by_model, ~f=Haz3lcore.LivelitProj.evaluated_shape) == None,
  );
};

let bad_def_marked = () => {
  let (m, _) = statics("let ^x = 5 in 1");
  check(
    bool,
    "non-module definition gets InvalidLivelitDef",
    true,
    has_mark(
      fun
      | Mark.InvalidLivelitDef(DefNotModule) => true
      | _ => false,
      m,
    ),
  );
};

/* A tuple has nowhere to declare Model, Action and Expansion, so the form
   the module desugars to is no longer a definition on its own. */
let tuple_def_marked = () => {
  let (m, _) =
    statics("let ^x = (0, fun (m, a) -> a, fun m -> 0, fun m -> m) in 1");
  check(
    bool,
    "the tuple form is no longer a definition",
    true,
    has_mark(
      fun
      | Mark.InvalidLivelitDef(DefNotModule) => true
      | _ => false,
      m,
    ),
  );
};

let missing_types_marked = () => {
  let (m, _) =
    statics(
      "let ^x = {
let init = Pure(0);
let update = fun m -> fun a -> Pure(a);
let view = fun m -> Pure(Html.text(\"\"));
let expand = Functional(fun m -> m)
} in 1",
    );
  check(
    bool,
    "missing type members reported by name",
    true,
    has_mark(
      fun
      | Mark.ModuleMissingMembers(["Model", "Action", "Expansion"]) => true
      | _ => false,
      m,
    ),
  );
};

let unbound_use_marked = () => {
  let (m, _) = statics("^nope(3)");
  check(
    bool,
    "unbound livelit use is Free",
    true,
    has_mark(
      fun
      | Mark.Free("nope") => true
      | _ => false,
      m,
    ),
  );
};

let good_def_unmarked = () => {
  let (m, _) = statics("let ^dbl = " ++ dbl_def ++ " in ^dbl(21)");
  check(
    bool,
    "well-formed program has no livelit marks",
    false,
    has_mark(
      fun
      | Mark.InvalidLivelitDef(_)
      | Mark.BadLivelitExpansion(_)
      | Mark.Free(_) => true
      | _ => false,
      m,
    ),
  );
};

/* The adapter contract LivelitProj relies on: the captured definition
   evaluates closed, its fields extract, and view(model) yields HTML. */
let adapter = () => {
  let def_text = "{
type Model = Int;
type Action = Int;
type Expansion = Int;
let init = Pure(50);
let update = fun m -> fun a -> Pure(a);
let view = fun m -> Pure(Html.text(\"hi\"));
let expand = Functional(fun m -> m)
}";
  let def_user = parse_exp(def_text);
  let ctx = Builtins.ctx_init(Some(Int));
  let (m, def_elab) = Statics.mk(CoreSettings.on, ctx, def_user);
  let ll =
    switch (
      UserLivelit.mk(
        ~ctx,
        ~m,
        ~name="s",
        ~id=Id.invalid,
        ~def_user,
        ~def_elab,
      )
    ) {
    | (Some(ll), _) => ll
    | (None, _) => fail("adapter rejected a well-formed definition")
    };
  /* model_default comes from init */
  check(
    dhexp_typ,
    "model_default is the init member, a command the trigger runs",
    parse_exp("Pure(50)"),
    ll.model_default,
  );
  /* the stored definition evaluates and view(model) is HTML */
  let record =
    switch (ll.user_def) {
    | Some(def) => evaluate(def)
    | None => fail("user_def not captured")
    };
  /* A module evaluates to a Module of ModVal bindings, read by name (last
     binding wins) -- the lookup LivelitProj.record_field does at render
     time */
  let member = (label: string) =>
    switch (Haz3lcore.MvuShape.strip_wrappers(record).term) {
    | Module(items) =>
      List.fold_left(items, ~init=None, ~f=(acc, item: Mod.t) =>
        switch (item.term) {
        | ModVal(x, v) when x == label => Some(v)
        | _ => acc
        }
      )
    | _ => None
    };
  switch (member("view")) {
  | Some(view_fn) =>
    /* view(model) is a ViewCmd; running it is what yields the Html */
    let html =
      switch (
        Haz3lcore.ViewCmdRunner.run(
          evaluate(
            IdTagged.FreshGrammar.Exp.ap(Forward, view_fn, parse_exp("50")),
          ),
        )
      ) {
      | Ok(h) => h
      | Error(e) => fail("view did not run: " ++ e)
      };
    check(
      bool,
      "view(model), run, is Html.T",
      true,
      Haz3lcore.MvuShape.is_html(html),
    );
  | None => fail("definition record has no view member")
  };
};

/* The event path's commit-vs-ephemeral decision: an update result that
   carries a captured environment (a mid-run Closure, e.g. off a sampled
   value) must not commit to the program text — it stays optimistic-only
   and the widget keeps running. First-order data commits. */
let commit_decision = () => {
  open IdTagged.FreshGrammar;
  check(
    bool,
    "first-order update result commits",
    true,
    Haz3lcore.LivelitProj.commit_decision(
      run("(fun (m, a) -> (m + 1, a))((1, 2))"),
    )
    == `Commit,
  );
  let env = Environment.of_list([("y", parse_exp("3"))]);
  let closure_fn =
    Exp.closure(env, Exp.fn(Pat.var("x"), Exp.var("y"), None, None));
  check(
    bool,
    "closure-carrying update result is ephemeral",
    true,
    Haz3lcore.LivelitProj.commit_decision(
      Exp.tuple([parse_exp("1"), closure_fn]),
    )
    == `Ephemeral,
  );
};

/* View fold-in: a projected use also computes view(model) in the main run,
   so probes inside view fire and the projector's sample stream carries the
   live HTML. Pipeline mirrors the CLI probe command. */
let probe_run = (text: string) => {
  switch (Haz3lcore.Parser.to_zipper(~root=Exp, text)) {
  | None => fail("failed to parse: " ++ text)
  | Some(z) =>
    let mtr = Haz3lcore.MakeTerm.from_zip_for_sem(z, ~root=Exp);
    let probe_ids =
      Haz3lcore.CachedStatics.probe_ids_of_zipper(
        ~projectors=mtr.projectors,
        z,
      );
    let (info_map, elaborated) =
      Statics.mk(
        ~probe_ids,
        CoreSettings.on,
        Builtins.ctx_init(Some(Int)),
        mtr.term,
      );
    let targets =
      Haz3lcore.CachedStatics.compute_targets(
        ~settings=CoreSettings.on,
        ~info_map,
        ~probe_ids,
      );
    let (_, state) =
      Evaluator.evaluate(
        ~eval_info=EvalInfo.of_targets(targets),
        ~env=Builtins.env_init,
        elaborated,
      );
    (
      mtr,
      List.map(z.refractors.manuals, ~f=fst),
      EvaluatorState.get_probes(state),
    );
  };
};

let view_probe_def = "let ^dbl = {
type Model = Int;
type Action = Int;
type Expansion = Int;
let init = Pure(0);
let update = fun m -> fun a -> Pure(a);
let view = fun m -> Pure(Html.text(string_of_int(^^probe(m * 3))));
let expand = Functional(fun m -> m * 2)
} in ";

let view_probes_fire = () => {
  let (_, _, probes) =
    probe_run(view_probe_def ++ "^^livelit(^dbl(21)) + ^^livelit(^dbl(4))");
  /* the manual probe inside view records once per projected use */
  let view_samples =
    Sample.Map.fold(
      (_, samples, acc) =>
        acc
        + List.length(
            List.filter(samples, ~f=(s: Sample.t) =>
              switch (Haz3lcore.MvuShape.strip_wrappers(s.value).term) {
              | Atom(Int(n)) =>
                Bigint.to_int(n) == Some(63)
                || Bigint.to_int(n) == Some(12)
              | _ => false
              }
            ),
          ),
      probes,
      0,
    );
  check(int, "view probe sampled once per use", 2, view_samples);
};

let projector_gets_html_sample = () => {
  let (mtr, _, probes) =
    probe_run(view_probe_def ++ "^^livelit(^dbl(21)) + 1");
  let html_samples =
    Id.Map.fold(mtr.projectors, ~init=0, ~f=(~key as id, ~data as _, acc) =>
      acc
      + (
        switch (Sample.Map.lookup(id, probes)) {
        | Some(samples) =>
          List.length(
            List.filter(samples, ~f=(s: Sample.t) =>
              Haz3lcore.MvuShape.is_html(
                run_view_sample(Haz3lcore.MvuShape.strip_wrappers(s.value)),
              )
            ),
          )
        | None => 0
        }
      )
    );
  check(int, "projector stream carries the live Html.T", 1, html_samples);
};

let unprojected_view_not_run = () => {
  let (_, _, probes) = probe_run(view_probe_def ++ "^dbl(21)");
  let total =
    Sample.Map.fold((_, ss, acc) => acc + List.length(ss), probes, 0);
  check(int, "no projector, no view run, no samples", 0, total);
};

/* ^name.expand hands back the SUM, not a function, so a client reading it
   has to say which kind of livelit it expected. That is the point -- the
   kind is now visible in the value rather than in which signature the
   definition answered to. */
let member_access = () =>
  run_test(
    "^name.member accesses the definition record",
    "51",
    "let ^dbl = "
    ++ dbl_def
    ++ " in (case ^dbl.expand | Functional(f) => f(21) | Macro(_) => 0 end) "
    /* update is curried and answers a COMMAND: read the model out of Pure */
    ++ "+ (case ^dbl.update(3)(9) | Pure(x) => x | _ => 0 end)",
  );

/* The projector now commits the performed update's VALUE. It used to leave
   the redex ^dbl.update(m, a) in the text, but update returns a command, so
   that redex would put a command tree where a model belongs. What the text
   carries is an ordinary model argument, so that is what this checks. */
let committed_value_as_model = () =>
  run_test(
    "a committed model is an ordinary argument",
    "18",
    "let ^dbl = " ++ dbl_def ++ " in ^dbl(9)",
  );

let update_probe_def = "let ^dbl = {
type Model = Int;
type Action = Int;
type Expansion = Int;
let init = Pure(0);
let update = fun m -> fun a -> Pure(^^probe(m + a));
let view = fun m -> Pure(Html.text(string_of_int(m)));
let expand = Functional(fun m -> m * 2)
} in ";

/* update runs in the PROJECTOR, at event time, and never in the main
   evaluation -- that is what performing it as a command means. So a probe
   inside update must not fire during an ordinary run. A zero on its own
   proves nothing (the probes could simply be broken), so the model value is
   checked to be sampled too: the machinery is live, and update is silent. */
let update_not_run_in_main = () => {
  let (_, manuals, probes) =
    probe_run(update_probe_def ++ "^^livelit(^dbl(12))");
  let count_12 = ids =>
    List.fold_left(ids, ~init=0, ~f=(acc, id) =>
      acc
      + List.length(
          List.filter(
            Option.value(Sample.Map.lookup(id, probes), ~default=[]),
            ~f=(s: Sample.t) =>
            switch (Haz3lcore.MvuShape.strip_wrappers(s.value).term) {
            | Atom(Int(n)) => Bigint.to_int(n) == Some(12)
            | _ => false
            }
          ),
        )
    );
  check(
    int,
    "update's probe never fires in the main run",
    0,
    count_12(manuals),
  );
  let all_ids = Sample.Map.fold((id, _, acc) => [id, ...acc], probes, []);
  check(
    bool,
    "the model value IS sampled, so the probes are live",
    true,
    count_12(all_ids) >= 1,
  );
};

/* Regression (color picker): a mid-run HTML sample is Closure-wrapped with
   OPEN handler funs inside; consuming it must substitute the environment
   (close_value), not strip it, or handlers lose their definitions */
let sampled_handlers_are_closed = () => {
  let (mtr, _, probes) =
    probe_run(
      "let ^pk = {
type Model = Int;
type Action = Int;
type Expansion = Int;
let bump = fun x -> x + 1;
let init = Pure(0);
let update = fun m -> fun a -> Pure(a);
let view = fun m -> Pure(Html.div([Attr.on_click_at(fun (x, y) -> bump(x + m))], []));
let expand = Functional(fun m -> m)
} in ^^livelit(^pk(5))",
    );
  let html =
    Id.Map.fold(mtr.projectors, ~init=None, ~f=(~key as id, ~data as _, acc) =>
      switch (acc) {
      | Some(_) => acc
      | None =>
        Option.bind(Sample.Map.lookup(id, probes), ~f=samples =>
          List.find_map(
            samples,
            ~f=(s: Sample.t) => {
              let v =
                run_view_sample(Haz3lcore.MvuShape.close_value(s.value));
              Haz3lcore.MvuShape.is_html(v) ? Some(v) : None;
            },
          )
        )
      }
    );
  switch (html) {
  | None => fail("no Html.T sample recorded")
  | Some(html) =>
    let handler =
      switch (Haz3lcore.MvuShape.of_constructor_raw(html)) {
      | Some(("Div", body)) =>
        switch (Haz3lcore.MvuShape.of_tuple(body)) {
        | Some([attrs, _children]) =>
          switch (Haz3lcore.MvuShape.of_list(attrs)) {
          | Some([attr]) =>
            switch (Haz3lcore.MvuShape.of_constructor_raw(attr)) {
            | Some(("OnClickAt", handler)) => handler
            | _ => fail("expected OnClickAt attr")
            }
          | _ => fail("expected one attr")
          }
        | _ => fail("expected (attrs, children)")
        }
      | _ => fail("expected a Div sample")
      };
    let action =
      evaluate(
        IdTagged.FreshGrammar.Exp.ap(Forward, handler, parse_exp("(2, 3)")),
      );
    check(dhexp_typ, "sampled handler evaluates closed", run("8"), action);
  };
};

/* ---- The expansion obligation ----

   A use of ^name synthesizes the DECLARED Expansion, so statics owes a
   check that the expansion actually has that type. */

let expansion_mark = (m: Statics.Map.t): option(Mark.t) =>
  Id.Map.fold(m, ~init=None, ~f=(~key as _, ~data as info, acc) =>
    switch (acc, info: Info.t) {
    | (Some(_), _) => acc
    | (None, InfoExp({ marks, _ })) =>
      List.find(
        marks,
        ~f=
          fun
          | Mark.BadLivelitExpansion(_) => true
          | _ => false,
      )
    | (None, _) => None
    }
  );

/* THE USE-SITE CHECK IS NOW VACUOUS FOR FUNCTIONAL LIVELITS, and these two
   tests record that rather than pretending otherwise.

   The paper checks per use (PLDI 2021, S3.2.5) because a MACRO expansion is
   a program whose type depends on the model value, which no definition-site
   check can see. A functional livelit is different: with eager
   definition-site checking (what Cyrus asked for, and what #2596 had),
   `Functional(f)` is checked against `Model -> Expansion` where it is
   written, so `f(model)` has type Expansion at every use, and there is
   nothing left for the use site to catch.

   So the fixture below -- `Expansion = String`, expand returns `Model` --
   no longer reaches the use at all. It is rejected at the definition, with
   a more precise error, which is the better outcome and the reason these
   assertions moved.

   The use-site machinery stays in Statics.re, untouched and still covered
   by the negative tests below. It becomes load-bearing again when the Macro
   arm is inhabitable, which is what `Exp` is for. Do not read these two
   tests as evidence the use-site check was removed. */
let expansion_mismatch_marked = () => {
  let (m, _) =
    statics(
      "let ^s = "
      ++ def(~expansion="String", ~expand="fun m : Model -> m")
      ++ " in ^s(1)",
    );
  check(
    bool,
    "an expansion inconsistent with Expansion is rejected at the definition",
    true,
    def_is_marked(m),
  );
  check(
    bool,
    "and never reaches the use, so no use-site mark is owed",
    true,
    Option.is_none(expansion_mark(m)),
  );
};

/* The check is discharged per use, since the expansion is a function of
   that use's model. A use spreads its info over its own ids and its
   expansion's, so count relative to one use rather than absolutely. */
let expansion_mismatch_at_each_use = () => {
  let marked = (uses: string) => {
    let (m, _) =
      statics(
        "let ^s = "
        ++ def(~expansion="String", ~expand="fun m : Model -> m")
        ++ " in "
        ++ uses,
      );
    Id.Map.fold(m, ~init=0, ~f=(~key as _, ~data as info, acc) =>
      switch ((info: Info.t)) {
      | InfoExp({ marks, _ }) =>
        acc
        + List.length(
            List.filter(
              marks,
              ~f=
                fun
                | Mark.BadLivelitExpansion(_) => true
                | _ => false,
            ),
          )
      | _ => acc
      }
    );
  };
  /* Was: one use marked, two uses marked twice over -- the per-use
     discharge. With eager definition-site checking this fixture dies at
     the definition, so no use is marked however many there are. The
     per-use SHAPE is still what the code does; see the comment above. */
  check(
    int,
    "no use is marked: the definition already failed",
    0,
    marked("^s(1)"),
  );
  check(int, "and still none with two uses", 0, marked("(^s(1), ^s(2))"));
};

/* The declaration is what clients type against: `^s(7) ++ "!"` is fine
   because Expansion is String, whatever expand happens to return. */
let declared_type_is_the_interface = () =>
  run_test(
    "clients type against the declared Expansion",
    "\"7!\"",
    "let ^s = "
    ++ def(~expansion="String", ~expand="fun m -> string_of_int(m)")
    ++ " in ^s(7) ++ \"!\"",
  );

let declared_type_no_marks = () => {
  let (m, _) =
    statics(
      "let ^s = "
      ++ def(~expansion="String", ~expand="fun m -> string_of_int(m)")
      ++ " in ^s(7) ++ \"!\"",
    );
  check(
    bool,
    "a consistent expansion is unmarked",
    false,
    has_mark(
      fun
      | Mark.BadLivelitExpansion(_) => true
      | _ => false,
      m,
    ),
  );
};

/* Consistency, not equality, is the test — an expansion statics can only
   type as Unknown stays gradual, as it would anywhere else. */
let unknown_expansion_not_marked = () => {
  let (m, _) =
    statics(
      "let ^s = "
      ++ def(~expansion="String", ~expand="fun m -> m")
      ++ " in ^s(1)",
    );
  check(
    bool,
    "an Unknown expansion is not marked",
    false,
    has_mark(
      fun
      | Mark.BadLivelitExpansion(_) => true
      | _ => false,
      m,
    ),
  );
};

/* The declared type is stated independently of the definition, so a
   deliberately abstract Expansion narrows what clients may assume. */
let abstract_expansion_hides_the_model = () => {
  let (m, _) =
    statics(
      "let ^s = "
      ++ def(~expansion="String", ~expand="fun m -> string_of_int(m)")
      ++ " in ^s(7) + 1",
    );
  check(
    bool,
    "the client's misuse of Expansion is the client's error",
    true,
    has_mark(
      fun
      | Mark.ExpectationMismatch(_) => true
      | _ => false,
      m,
    ),
  );
};

/* (Matthew and Cyrus, 12-24) The JS monad. A JS(T) runs only in a
   livelit's init and update, which the livelit runner performs: it walks a
   JS computation as it walks UpdateCmd's commands, and a JS bind's first
   part may be one of those commands. */
let runs_to = (cmd: string): (Exp.t, list(Haz3lcore.SpliceStore.effect)) =>
  switch (Haz3lcore.UpdateCmdRunner.run(run(cmd))) {
  | Error(e) => fail(cmd ++ " did not run: " ++ e)
  | Ok(r) => r
  };

let runner_runs_js = () => {
  let (v, effects) =
    runs_to(
      "let a = floats32(1) in bind(set(cell(a, 0), 2.), fun _ -> bind(get(cell(a, 0)), fun x -> pure(x +. 1.)))",
    );
  check(dhexp_typ, "the computation's answer", run("3."), v);
  check(int, "no splice effects", 0, List.length(effects));
  let (v, _) =
    runs_to(
      "let a = floats32(3) in bind(each(0, 3, fun i -> set(cell(a, i), 2.)), fun _ -> get(cell(a, 2)))",
    );
  check(dhexp_typ, "each, walked by the runner", run("2."), v);
};

let js_bind_over_commands = () => {
  let ref_of = (model: Exp.t) =>
    switch (Haz3lcore.UpdateCmdRunner.foreign_ref(model)) {
    | Some(r) => r
    | None => fail("the model is not a ForeignRef")
    };
  let (model, _) =
    runs_to(
      "bind(foreign_new(1), fun r -> bind(foreign_set(r, 5), fun _ -> pure(r)))",
    );
  let (id, _) = ref_of(model);
  check(
    option(dhexp_typ),
    "foreign_set in a JS bind wrote the store",
    Some(run("5")),
    ForeignStore.find(id),
  );
  let (_, effects) =
    runs_to("bind(new_splice((IntT, Some(IntLit(3)))), fun r -> pure(r))");
  check(
    int,
    "new_splice in a JS bind made one splice",
    1,
    List.length(
      List.filter(
        effects,
        ~f=
          fun
          | Haz3lcore.SpliceStore.New(_) => true
          | _ => false,
      ),
    ),
  );
  let (model, _) =
    runs_to(
      "do r <- foreign_new(1) in bind(foreign_set(r, 7), fun _ -> pure(r))",
    );
  let (id, _) = ref_of(model);
  check(
    option(dhexp_typ),
    "a command's continuation answering a JS computation",
    Some(run("7")),
    ForeignStore.find(id),
  );
};

let js_def = "{
type Model = Int;
type Action = Int;
type Expansion = Int;
let init = pure(1);
let update = fun m -> fun a ->
  let r : JS(Model) = bind(foreign_new(a), fun _ -> pure(m + a)) in r;
let view = fun m -> Pure(Html.text(\"\"));
let expand = Functional(fun m -> m)
}";

let js_typechecks = () => {
  let marks_of = (text: string) => {
    let (m, _) = statics(text);
    Id.Map.fold(m, ~init=[], ~f=(~key as _, ~data as info, acc) =>
      switch ((info: Info.t)) {
      | InfoExp({ marks, _ }) when marks != [] =>
        acc @ List.map(marks, ~f=Mark.show)
      | _ => acc
      }
    );
  };
  check(
    list(string),
    "init and update answering JS(Model)",
    [],
    marks_of("let ^c = " ++ js_def ++ " in 1"),
  );
  check(
    list(string),
    "an UpdateCmd command as JS bind's first part",
    [],
    marks_of(
      "let m : JS(ForeignRef) = bind(foreign_new(1), fun r -> pure(r)) in m",
    ),
  );
  let (model, _) = runs_to("let ^c = " ++ js_def ++ " in ^c.init");
  check(dhexp_typ, "init, a JS computation, runs", run("1"), model);
};

let tests = [
  (
    "UserLivelits",
    [
      test_case("pattern parses as binder", `Quick, parses_as_binder),
      test_case("expansion evaluates", `Quick, evaluates),
      test_case("module helpers", `Quick, module_helpers),
      test_case("module funlet members", `Quick, module_funlet_members),
      test_case("module expand mismatch", `Quick, module_expand_mismatch),
      test_case(
        "module expand mismatch through aliases",
        `Quick,
        module_expand_mismatch_through_aliases,
      ),
      test_case(
        "module mismatch still binds",
        `Quick,
        module_mismatch_still_binds,
      ),
      test_case("module update mismatch", `Quick, module_update_mismatch),
      test_case(
        "module well typed no mismatch",
        `Quick,
        module_well_typed_no_mismatch,
      ),
      test_case("module missing members", `Quick, module_missing_members),
      test_case("module missing types", `Quick, missing_types_marked),
      test_case("module adapter", `Quick, module_adapter),
      test_case("shape member", `Quick, shape_member),
      test_case("computed shape member", `Quick, computed_shape_member),
      test_case("multiple uses", `Quick, multiple_uses),
      test_case("members out of order", `Quick, members_out_of_order),
      test_case("helpers inside definition", `Quick, helpers_in_def),
      test_case(
        "type alias before definition",
        `Quick,
        type_alias_before_def,
      ),
      test_case("shadows builtin", `Quick, shadows_builtin),
      test_case("nested shadowing", `Quick, nested_shadowing),
      test_case("bad definition marked", `Quick, bad_def_marked),
      test_case("tuple definition marked", `Quick, tuple_def_marked),
      test_case("unbound use marked", `Quick, unbound_use_marked),
      test_case("good definition unmarked", `Quick, good_def_unmarked),
      test_case("adapter contract", `Quick, adapter),
      test_case(
        "expansion mismatch marked",
        `Quick,
        expansion_mismatch_marked,
      ),
      test_case(
        "expansion mismatch at each use",
        `Quick,
        expansion_mismatch_at_each_use,
      ),
      test_case(
        "declared type is the interface",
        `Quick,
        declared_type_is_the_interface,
      ),
      test_case(
        "consistent expansion unmarked",
        `Quick,
        declared_type_no_marks,
      ),
      test_case(
        "unknown expansion not marked",
        `Quick,
        unknown_expansion_not_marked,
      ),
      test_case(
        "abstract expansion hides the model",
        `Quick,
        abstract_expansion_hides_the_model,
      ),
      test_case("commit vs ephemeral decision", `Quick, commit_decision),
      test_case("view probes fire when projected", `Quick, view_probes_fire),
      test_case(
        "projector samples the live Html.T",
        `Quick,
        projector_gets_html_sample,
      ),
      test_case(
        "unprojected uses don't run view",
        `Quick,
        unprojected_view_not_run,
      ),
      test_case("member access", `Quick, member_access),
      test_case("committed value as model", `Quick, committed_value_as_model),
      test_case("update not run in main", `Quick, update_not_run_in_main),
      test_case(
        "sampled handlers are closed",
        `Quick,
        sampled_handlers_are_closed,
      ),
      test_case(
        "init makes splices: typechecks",
        `Quick,
        init_makes_splices_typechecks,
      ),
      test_case("init makes splices", `Quick, init_makes_splices),
      test_case("set_splice rewrites", `Quick, set_splice_rewrites),
      test_case("Color (Figure 3) init", `Quick, color_init),
      test_case("wrapped ref is written", `Quick, wrapped_ref_is_written),
      test_case(
        "row slide view runs",
        `Quick,
        row_view_of("hazel-programs/docs/livelits/splice-row.hz"),
      ),
      test_case(
        "text reload rebuilds splices",
        `Quick,
        text_reload_rebuilds_splices,
      ),
      test_case("bind stays in its monad", `Quick, bind_stays_in_its_monad),
      test_case("bind vars counted used", `Quick, bind_vars_counted_used),
      test_case("splice commands evaluate", `Quick, splice_commands_evaluate),
      test_case("editor runs", `Quick, editor_runs),
      test_case(
        "eval_splice reads the run",
        `Quick,
        eval_splice_reads_the_run,
      ),
      test_case(
        "a shadowing let in a do-block",
        `Quick,
        shadowing_let_in_a_do_block,
      ),
      test_case("splices take every lift", `Quick, splice_lifts),
      test_case("splice types are kept", `Quick, splice_types_are_kept),
      test_case(
        "the Macro check sees a declared type",
        `Quick,
        macro_sees_declared_type,
      ),
      test_case(
        "set_splice takes quoted code",
        `Quick,
        splice_takes_quoted_code,
      ),
      test_case(
        "a quoted-code splice survives the program text",
        `Quick,
        quoted_splice_survives_text,
      ),
      test_case(
        "a StringLit survives the program text",
        `Quick,
        string_lift_survives_text,
      ),
      test_case(
        "result_view draws the run",
        `Quick,
        result_view_draws_the_run,
      ),
      test_case("rewrite follows Model", `Quick, rewrite_follows_model),
      test_case(
        "foreign data round-trips through the store",
        `Quick,
        foreign_store_round_trip,
      ),
      test_case(
        "foreign_get runs in a livelit's update and view",
        `Quick,
        foreign_get_in_update_and_view,
      ),
      test_case(
        "foreign.hz's update and view run",
        `Quick,
        foreign_slide_runs,
      ),
      test_case(
        "a read of a query elaborates to foreign_query",
        `Quick,
        query_elaborates,
      ),
      test_case(
        "the livelit runner runs a JS computation",
        `Quick,
        runner_runs_js,
      ),
      test_case(
        "a JS bind runs UpdateCmd's commands",
        `Quick,
        js_bind_over_commands,
      ),
      test_case(
        "JS(T) and UpdateCmd(T) are consistent",
        `Quick,
        js_typechecks,
      ),
    ],
  ),
];
