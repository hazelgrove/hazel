/* Temporary: how many of 1,000 draws of each generator have each label form. */
open Language;
module Gen = QCheck.Gen;

let forms = [
  "l=e",
  "l=p",
  "l=t",
  "_=",
  "?=",
  "e.l",
  "e.l ok",
  "T.l",
  "builtin",
  "l param",
  "l arg",
  "f(_)",
  "f(l=_)",
  "...",
  "`l`",
  "no marks&l",
  "result l",
];

let bases = [
  "select_labels",
  "omit_labels",
  "project_labels",
  "omit_all_labels",
];

let entry = (add: string => unit, what, en) =>
  switch (en) {
  | Grammar.Labeled(_, { Annotated.term: Grammar.Label(_), _ }, _) =>
    add(what)
  | Labeled(_, { term: ExplicitNonlabel, _ }, _) => add("_=")
  | Labeled(_, _, _) => add("?=")
  | Unlabeled(_) => ()
  };
let is_named = en =>
  switch (en) {
  | Grammar.Labeled(_, { Annotated.term: Grammar.Label(_), _ }, _) => true
  | _ => false
  };

let of_exp = (~run: bool, e: Exp.t): Hash_set.t(string) => {
  let found = Hash_set.create((module String));
  let add = Hash_set.add(found);
  let entry = (what, en) => entry(add, what, en);
  let map =
    lazy(
      try(
        Some(Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), e))
      ) {
      | _ => None
      }
    );
  let rec pat_named = (p: Pat.t) =>
    switch (p.term) {
    | Tuple(es) => List.exists(es, ~f=is_named)
    | Parens(p)
    | Projector(_, p) => pat_named(p)
    | Asc(p, t) => pat_named(p) || typ_named(t)
    | _ => false
    }
  and typ_named = (t: Typ.t) =>
    switch (t.term) {
    | Prod(es) => List.exists(es, ~f=is_named)
    | Parens(t) => typ_named(t)
    | _ => false
    };
  let rec arg_named = (e: Exp.t) =>
    switch (e.term) {
    | Tuple(es) => List.exists(es, ~f=is_named)
    | Parens(e) => arg_named(e)
    | _ => false
    };
  let f_exp = (continue, e: Exp.t) => {
    switch (e.term) {
    | Tuple(es) => List.iter(es, ~f=entry("l=e"))
    | LabelLit(_) => add("`l`")
    | TupleExtension(_) => add("...")
    | Dot(_, { term: Label(_), _ }) =>
      add("e.l");
      switch (run ? Lazy.force(map) : None) {
      | Some((m, _)) =>
        switch (Statics.Map.lookup(Exp.rep_id(e), m)) {
        | Some(info) when List.is_empty(Info.marks_of(info)) =>
          add("e.l ok")
        | _ => ()
        }
      | None => ()
      };
    | Fun(p, _, _, _) when pat_named(p) => add("l param")
    | Ap(_, f, a) =>
      if (arg_named(a)) {
        add("l arg");
      };
      switch (f.term) {
      | Var(x) when List.mem(bases, x, ~equal=String.equal) => add("builtin")
      | _ => ()
      };
    | DeferredAp(_, es) =>
      add("f(_)");
      List.iter(es, ~f=en =>
        switch (en) {
        | Grammar.Labeled(
            _,
            { term: Label(_), _ },
            { term: Deferral(_), _ },
          ) =>
          add("f(l=_)")
        | _ => ()
        }
      );
      List.iter(es, ~f=entry("l=e"));
    | _ => ()
    };
    continue(e);
  };
  let f_pat = (continue, p: Pat.t) => {
    switch (p.term) {
    | Tuple(es) => List.iter(es, ~f=entry("l=p"))
    | LabelLit(_) => add("`l`")
    | _ => ()
    };
    continue(p);
  };
  let f_typ = (continue, t: Typ.t) => {
    switch (t.term) {
    | Prod(es) => List.iter(es, ~f=entry("l=t"))
    | ProdProjection(_) => add("T.l")
    | _ => ()
    };
    continue(t);
  };
  ignore(Exp.map_term(~f_exp, ~f_pat, ~f_typ, e): Exp.t);
  if (run) {
    switch (Lazy.force(map)) {
    | None => ()
    | Some((m, elab)) =>
      let has =
        List.exists(
          ["l=e", "l=p", "l=t", "_=", "?="],
          ~f=Hash_set.mem(found),
        );
      if (has && List.is_empty(Statics.Map.error_ids(m))) {
        add("no marks&l");
      };
      switch (
        Evaluator.evaluate_and_limit(
          ~env=Builtins.env_init,
          ~step_limit=2000,
          elab,
        )
      ) {
      | LimitedCompleted((r, _)) =>
        switch (DHExp.strip_ascriptions(r).term) {
        | Tuple(es) when List.exists(es, ~f=is_named) => add("result l")
        | _ => ()
        }
      | StepLimitExceeded => ()
      | exception _ => ()
      };
    };
  };
  found;
};

let of_typ = t =>
  of_exp(~run=false, IdTagged.FreshGrammar.Exp.(asc(empty_hole(), t)));
let of_text = (~run=true, s) =>
  switch (Haz3lcore.Parser.to_term(s, ~root=Exp)) {
  | Some(e) => of_exp(~run, e)
  | None => Hash_set.create((module String))
  };
let of_zipper = z =>
  of_exp(~run=false, Haz3lcore.MakeTerm.from_zip_for_sem(z, ~root=Exp).term);

let row = (name, n, gen: Gen.t(Hash_set.t(string))) => {
  let st = Stdlib.Random.State.make([|42|]);
  let counts = Hashtbl.create((module String));
  let failed = ref(0);
  for (_ in 1 to n) {
    switch (gen(st)) {
    | found => Hash_set.iter(found, ~f=Hashtbl.incr(counts))
    | exception _ => Int.incr(failed)
    };
  };
  Printf.printf(
    "ROW|%s|%d|%s%s\n%!",
    name,
    n,
    String.concat(
      ~sep="|",
      List.map(forms, ~f=f =>
        Int.to_string(
          Option.value(Hashtbl.find(counts, f), ~default=0) * 1000 / n,
        )
      ),
    ),
    failed^ > 0 ? "|raised " ++ Int.to_string(failed^) : "",
  );
};

let exp = (n, mi) => QCheck_Util.arb_exp(~minimal_idents=mi, n).gen;
let typ = (n, mi) => QCheck_Util.arb_typ(~minimal_idents=mi, n).gen;
let rows: list((string, unit => unit)) = [
  (
    "arb_exp 50",
    () =>
      row("arb_exp 50", 1000, Gen.map(of_exp(~run=true), exp(50, true))),
  ),
  (
    "arb_exp 40",
    () =>
      row("arb_exp 40", 1000, Gen.map(of_exp(~run=true), exp(40, true))),
  ),
  (
    "arb_exp 30",
    () =>
      row("arb_exp 30", 1000, Gen.map(of_exp(~run=true), exp(30, true))),
  ),
  (
    "arb_exp 12",
    () =>
      row("arb_exp 12", 1000, Gen.map(of_exp(~run=true), exp(12, true))),
  ),
  (
    "arb_exp 10",
    () =>
      row("arb_exp 10", 1000, Gen.map(of_exp(~run=true), exp(10, true))),
  ),
  (
    "arb_exp 5-7",
    () => {
      row(
        "arb_exp 7 (names a-z)",
        1000,
        Gen.map(of_exp(~run=true), exp(7, false)),
      );
      row("arb_exp 5", 1000, Gen.map(of_exp(~run=true), exp(5, true)));
    },
  ),
  (
    "full",
    () =>
      row(
        "arb_exp_full",
        1000,
        Gen.map(of_exp(~run=true), QCheck_Util.arb_exp_full().gen),
      ),
  ),
  (
    "full5",
    () =>
      row(
        "arb_exp_full 5",
        1000,
        Gen.map(
          of_exp(~run=true),
          QCheck_Util.arb_exp_full(~size=5, ()).gen,
        ),
      ),
  ),
  (
    "typ",
    () => {
      row("arb_typ 5", 1000, Gen.map(of_typ, typ(5, true)));
      row("arb_typ 7", 1000, Gen.map(of_typ, typ(7, true)));
      row("arb_typ 10", 1000, Gen.map(of_typ, typ(10, true)));
      row("arb_typ 12", 1000, Gen.map(of_typ, typ(12, false)));
      row("arb_typ 20", 1000, Gen.map(of_typ, typ(20, false)));
      row(
        "Test_Typ.gen_shadowing",
        1000,
        Gen.map(of_typ, Test_Typ.gen_shadowing),
      );
      row(
        "CoverageLaws types",
        1000,
        Gen.map(
          t => of_typ(Test_CoverageLaws.to_typ(t)),
          Test_CoverageLaws.gen_type,
        ),
      );
    },
  ),
  (
    "alpha",
    () =>
      row(
        "AlphaRenaming",
        1000,
        Gen.map(
          e => of_exp(~run=true, Test_Statics_AlphaRenaming.(term(Left, e))),
          Test_Statics_AlphaRenaming.program,
        ),
      ),
  ),
  (
    "lets",
    () =>
      row(
        "Let: recursive lets",
        1000,
        Gen.map(
          s => of_text("let z = 1 in " ++ s),
          Gen.(
            int_range(1, 4)
            >>= Test_Statics_Let.gen_recursive_lets(
                  ~fns=["string_of_int"],
                  ~vars=["z"],
                )
          ),
        ),
      ),
  ),
  (
    "sugar",
    () =>
      row(
        "FunctionSugar",
        1000,
        Gen.map(
          ((s, _)) => of_text(s),
          Gen.(
            int_range(1, 3) >>= Test_Statics_FunctionSugar.gen_sugar_and_fun
          ),
        ),
      ),
  ),
  (
    "aliased",
    () =>
      row(
        "Properties: cast to alias",
        1000,
        Gen.map(
          ({ aliases, typ, value, _ }: Test_Evaluator_Properties.aliased) =>
            of_text(
              aliases ++ "let u : ? = " ++ value ++ " in (u : " ++ typ ++ ")",
            ),
          Test_Evaluator_Properties.gen_aliased(~path="", 3),
        ),
      ),
  ),
  (
    "printed",
    () =>
      row(
        "Printed: texts",
        1000,
        Gen.map(
          c => of_text(~run=false, fst(Test_Printed.Law.texts(c))),
          Test_Printed.Law.gen,
        ),
      ),
  ),
  (
    "tokens",
    () =>
      row(
        "ParserPieces tokens",
        1000,
        Gen.map(
          t => of_text(~run=false, Test_ParserPieces.tokens_text(t)),
          Test_ParserPieces.arb_tokens.gen,
        ),
      ),
  ),
  (
    "fuzz",
    () =>
      row(
        "RoundtripFuzz/Tab actions (end states)",
        100,
        Gen.map(
          ns =>
            of_zipper(
              List.fold_left(
                ~f=(z, n) => Test_RoundtripFuzz.(apply(z, action_of(n))),
                ~init=Haz3lcore.Zipper.init(),
                ns,
              ),
            ),
          Gen.(list_size(int_range(10, 60), int_bound(1000000))),
        ),
      ),
  ),
  (
    "editforms",
    () =>
      row(
        "Editing: unfinished forms",
        1000,
        Gen.map(
          ((f, _)) => of_text(~run=false, f),
          Gen.oneof_list(Test_Editing.unfinished_forms),
        ),
      ),
  ),
  (
    "soundness",
    () =>
      row(
        "LabelSoundness program",
        1000,
        Gen.map(s => of_text(s), Test_LabelSoundness.program),
      ),
  ),
  (
    "labeledliteral",
    () =>
      row(
        "LabeledLiteral",
        1000,
        Gen.map(
          l => of_text(Test_LabeledLiteral.print(l)),
          Test_LabeledLiteral.literal,
        ),
      ),
  ),
];

switch (Array.to_list(Sys.get_argv())) {
| [_, _, "header"]
| [_, "header"] =>
  print_endline("ROW|generator|draws|" ++ String.concat(~sep="|", forms))
| args =>
  let want = List.last_exn(args);
  List.iter(rows, ~f=((n, f)) => String.equal(n, want) ? f() : ());
};
