open Alcotest;
open Haz3lcore;
open Language;
open Test_Evaluator_Prelude;
module G = IdTagged.FreshGrammar;
open G.Exp;

let exp_to_segment =
  ExpToSegment.(
    exp_to_segment(
      ~ctx=in_scope_everywhere,
      ~settings=Settings.of_core(~inline=true, CoreSettings.on),
    )
  );
/* Hazel currently supplies livelits through Ctx. Give ^slider an expansion
   that reads its model as an expression, then change the definition alone.
   The variable slider matters here because the model actually reads it. */
let changed_expansion = () => {
  let ctx = Builtins.ctx_init(Some(Int));
  let slider = Ctx.lookup_livelit(ctx, "slider") |> Option.value_exn;
  let definition = expand =>
    Ctx.extend(
      ctx,
      LivelitEntry({
        ...slider,
        id: Id.mk(),
        expand,
      }),
    );
  let run = (~prev=IncrEval.empty, ctx, exp) => {
    let (map, elab) = Statics.mk(CoreSettings.on, ctx, exp);
    Evaluator.evaluate(
      ~prev,
      ~eval_info=StandaloneProgram.eval_info(map),
      ~env=Builtins.env_init,
      elab,
    );
  };
  let exp = parse_exp("let slider = 2 in let l = ^slider(slider) in l + 1");
  let model =
    definition((e: Language.Exp.t) => Some(Language.Exp.fresh(e.term)));
  let (_, before) = run(model, exp);
  let edited =
    Test_Evaluator_Incremental.replace_int_lit(~from=2, ~to_=5, exp);
  let (result, after) = run(~prev=before.incr_eval, model, edited);
  check(
    dhexp_typ,
    "the model reads the new binding",
    parse_exp("6"),
    result,
  );
  let constant = definition(_ => Some(parse_exp("9")));
  let (result, _) = run(~prev=after.incr_eval, constant, edited);
  check(
    dhexp_typ,
    "the new expansion takes effect",
    parse_exp("10"),
    result,
  );
};

/* A probe is on the livelit's id, so the expansion must be evaluated there. */
let probed = () => {
  let exp = parse_exp("let l = ^slider(12) in l + 1");
  let own = ref([]);
  let f_exp = (continue, e: Language.Exp.t) => {
    if (Poly.equal(Language.Exp.cls_of_term(e.term), LivelitAp)) {
      own := [Language.Exp.rep_id(e), ...own^];
    };
    continue(e);
  };
  ignore(Language.Exp.map_term(~f_exp, exp));
  let probes: probes = {
    all: false,
    own: own^,
  };
  let (map, elab) = statics_with_probes(probes, exp);
  let (_, state) =
    Evaluator.evaluate(
      ~eval_info=eval_info_with_probes(probes, exp, map),
      ~env=Builtins.env_init,
      elab,
    );
  let values =
    List.concat_map(own^, ~f=id =>
      Sample.Map.lookup(id, state.probes) |> Option.value(~default=[])
    )
    |> List.map(~f=(sample: Sample.t) => sample.value);
  check(list(dhexp_typ), "the probe's values", [parse_exp("12")], values);
};

/* Moving a livelit's model invalidates its cached result and matches fresh
   evaluation; editing elsewhere reuses what depends on it. */
let edited_slider_model = () => {
  let exp = parse_exp("let l = ^slider(12) in let r = l + 1 in (r, 777)");
  let (_, _, prev) = Test_Evaluator_Incremental.eval_incr(exp);
  let moved =
    Test_Evaluator_Incremental.replace_int_lit(~from=12, ~to_=13, exp);
  Test_Evaluator_Properties.check_incremental_against_fresh(
    ~msg="moving a slider updates the result",
    ~require_comparison=true,
    exp,
    moved,
  );
  let elsewhere =
    Test_Evaluator_Incremental.replace_int_lit(~from=777, ~to_=778, exp);
  let (result, _, incr) =
    Test_Evaluator_Incremental.eval_incr(~prev, elsewhere);
  check(dhexp_typ, "edit elsewhere", parse_exp("(13, 778)"), result);
  let r_rhs = Test_Evaluator_Incremental.nth_top_level_rhs(1, elsewhere);
  check(
    Alcotest.bool,
    "binding depending on the slider is reused",
    true,
    Test_Evaluator_Incremental.directly_reused(
      Language.Exp.rep_id(r_rhs),
      incr,
    ),
  );
};

/* ===== Built-in livelit model-closedness law ===== */

let builtin_ctx = Builtins.ctx_init(Some(Operators.default_mode));

let builtin_livelits: list(LivelitCtx.raw_livelit) =
  builtin_ctx.entries
  |> List.filter_map(
       ~f=
         fun
         | Ctx.LivelitEntry(ll) => Some(ll)
         | VarEntry(_)
         | ConstructorEntry(_)
         | TVarEntry(_)
         | TheoremEntry(_) => None,
     );

/* Whether [exp] or any node inside it carries a static error in [info_map]. */
let has_error_in = (info_map: Statics.Map.t, exp: Language.Exp.t): bool => {
  let found = ref(false);
  Language.Exp.each_tag(
    tag =>
      if (! found^) {
        found :=
          List.exists(tag.ids, ~f=id =>
            Option.exists(Statics.Map.lookup(id, info_map), ~f=Info.is_error)
          );
      },
    exp,
  );
  found^;
};

/* A use of a built-in livelit that carries no static error has a model
   without free variables. */
let error_free_livelit_model_is_closed =
    (info_map: Statics.Map.t, use_exp: Language.Exp.t, model: Language.Exp.t)
    : bool =>
  has_error_in(info_map, use_exp)
  || List.is_empty(Language.Exp.free_vars(model))
  || QCheck.Test.fail_reportf(
       "error_free_livelit_model_is_closed: model has free variables [%s]",
       String.concat(~sep=", ", Language.Exp.free_vars(model)),
     );

/* ---- Generators ---- */

type mutation =
  | Closed
  | Variable
  | Operation
  | Call;

type livelit_case = {
  program: Language.Exp.t,
  use_exp: Language.Exp.t,
  model: Language.Exp.t,
};

let fresh_entry = (v: Language.Exp.t, entry: TupleEntry.t(Typ.t)) =>
  switch (entry) {
  | Grammar.Unlabeled(_) => Grammar.Unlabeled(v)
  | Labeled(_, label, _) =>
    Labeled(
      IdTagged.IdTag.fresh(),
      {
        ...label,
        annotation: IdTagged.IdTag.fresh(),
      },
      v,
    )
  };

/* Generate a closed value fitting [ty] in [builtin_ctx], or None if [ty] has
   no simple literal form (top-level callers fall back to [model_default]). */
let rec gen_closed_value =
        (~fuel=4, ty: Typ.t): QCheck.Gen.t(option(Language.Exp.t)) => {
  open QCheck.Gen;
  let ty = Typ.head(builtin_ctx, ty);
  let some = g => map(Option.some, g);
  switch (ty.term) {
  | Atom(Int) =>
    some(
      oneof_weighted([
        (3, int_range(0, 100) >|= (n => G.Exp.int(n))),
        (
          1,
          int_range(1, 100)
          >|= (n => G.Exp.un_op(Int(Minus), G.Exp.int(n))),
        ),
      ]),
    )
  | Atom(SInt) => some(int_range(-50, 50) >|= (n => G.Exp.sint(n)))
  | Atom(Nat) =>
    some(int_range(0, 100) >|= (n => G.Exp.nat(Bigint.of_int(n))))
  | Atom(Float) =>
    some(oneof_list([0.0, 1.5, 3.14, (-2.5)]) >|= (f => G.Exp.float(f)))
  | Atom(Bool) => some(QCheck.Gen.bool >|= (b => G.Exp.bool(b)))
  | Atom(String) =>
    some(
      oneof_list(["", "0", "1 + 1", "hello", "x"]) >|= (s => G.Exp.string(s)),
    )
  | Label(s) => some(pure() >|= (() => G.Exp.label_lit(s)))
  | Unknown(_) => some(int_range(0, 10) >|= (n => G.Exp.int(n)))
  | Parens(t)
  | Projector(_, t) => gen_closed_value(~fuel, t)
  | Prod(entries) =>
    if (fuel <= 0 && !List.is_empty(entries)) {
      return(None);
    } else {
      let rec go = (
        fun
        | [] => return(Some([]))
        | [entry, ...rest] =>
          gen_closed_value(~fuel=fuel - 1, TupleEntry.value(entry))
          >>= (
            fun
            | None => return(None)
            | Some(v) =>
              go(rest)
              >|= Option.map(~f=vs => [fresh_entry(v, entry), ...vs])
          )
      );
      go(entries) >|= Option.map(~f=es => tuple_entries(es));
    }
  | List(elem_t) =>
    let empty_list =
      some(
        pure() >|= (() => list_lit(~ty=Typ.fresh(Unknown(SynSwitch)), [])),
      );
    if (fuel <= 0) {
      empty_list;
    } else {
      oneof_weighted([
        (1, empty_list),
        (
          2,
          int_range(1, 2)
          >>= (
            n =>
              list_size(return(n), gen_closed_value(~fuel=fuel - 1, elem_t))
              >|= (
                opts =>
                  Option.all(opts)
                  |> Option.map(~f=es =>
                       list_lit(~ty=Typ.fresh(Unknown(SynSwitch)), es)
                     )
              )
          ),
        ),
      ]);
    };
  | Sum(variants) =>
    let choices =
      List.filter_map(
        variants,
        ~f=
          fun
          | ConstructorMap.Variant(ctr, _, payload) => Some((ctr, payload))
          | BadEntry(_) => None,
      );
    let nullary =
      List.filter(choices, ~f=((_, payload)) => Option.is_none(payload));
    let pool = fuel <= 0 && !List.is_empty(nullary) ? nullary : choices;
    switch (pool) {
    | [] => return(None)
    | [_, ..._] =>
      oneof_list(pool)
      >>= (
        fun
        | (ctr, None) => some(return(constructor(ctr, None)))
        | (ctr, Some(arg_t)) =>
          fuel <= 0
            ? return(None)
            : gen_closed_value(~fuel=fuel - 1, arg_t)
              >|= Option.map(~f=arg =>
                    G.Exp.ap(Forward, constructor(ctr, None), arg)
                  )
      )
    };
  | Arrow(t1, t2) =>
    if (fuel <= 0) {
      return(None);
    } else {
      gen_closed_value(~fuel=fuel - 1, t2)
      >|= Option.map(~f=body =>
            fn(
              G.Pat.wild(),
              body,
              Some(Language.Exp.replace_all_ids_typ(t1)),
              None,
            )
          );
    }
  | Rec(tp, body) =>
    fuel <= 0
      ? return(None)
      : gen_closed_value(~fuel=fuel - 1, Typ.subst(ty, tp, body))
  | Poly(tp, body) =>
    fuel <= 0
      ? return(None)
      : gen_closed_value(~fuel=fuel - 1, body)
        >|= Option.map(~f=body =>
              typ_fun(
                Grammar.map_tpat_annotation(_ => IdTagged.IdTag.fresh(), tp),
                body,
                None,
              )
            )
  | Var(_)
  | DrvQuoteTy(_)
  | TypAbs(_)
  | TypParamAp(_)
  | TypTuple(_)
  | Deferral
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_)
  | TypeMember(_)
  | Path(_) => return(None)
  };
};

let typed_var_pat = (name: string, ty: Typ.t): Language.Pat.t =>
  Typ.is_unknown(ty)
    ? G.Pat.var(name)
    : G.Pat.asc(G.Pat.var(name), Language.Exp.replace_all_ids_typ(ty));

let operation_on =
    (ty: Typ.t, operand: Language.Exp.t, fallback: Language.Exp.t)
    : Language.Exp.t => {
  let ty_norm = Typ.head(builtin_ctx, ty);
  switch (ty_norm.term) {
  | Atom(Int) => bin_op(Int(Plus), operand, int(1))
  | Atom(SInt) => bin_op(SInt(Plus), operand, sint(1))
  | Atom(Nat) => bin_op(Nat(Plus), operand, nat(Bigint.one))
  | Atom(Float) => bin_op(Float(Plus), operand, float(1.0))
  | Atom(Bool) => un_op(Bool(Not), operand)
  | Atom(String) => bin_op(String(Concat), operand, string("!"))
  | List(_) =>
    list_concat(
      ~ty=Typ.fresh(Unknown(SynSwitch)),
      operand,
      list_lit(~ty=Typ.fresh(Unknown(SynSwitch)), []),
    )
  | Unknown(_)
  | DrvQuoteTy(_)
  | Var(_)
  | Arrow(_)
  | TypAbs(_)
  | TypParamAp(_)
  | TypTuple(_)
  | Deferral
  | Sum(_)
  | Prod(_)
  | Label(_)
  | Parens(_)
  | Projector(_)
  | Rec(_)
  | Poly(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_)
  | TypeMember(_)
  | Path(_) =>
    if_(bool(true), operand, Language.Exp.replace_all_ids(fallback))
  };
};

/* Replace a single expression [v] of type [ty] by a variable in scope,
   an operation (closed or on an in-scope variable), or a call (to an
   in-scope function or an anonymous lambda), returning the bindings to
   introduce around the livelit use and the replacement expression. */
let replace_node =
    (kind: mutation, ty: Typ.t, v: Language.Exp.t)
    : QCheck.Gen.t(
        (list((Language.Pat.t, Language.Exp.t)), Language.Exp.t),
      ) => {
  open QCheck.Gen;
  let bind_v = () => (
    typed_var_pat("v", ty),
    Language.Exp.replace_all_ids(v),
  );
  let id_fn = () => fn(G.Pat.var("x"), var("x"), None, None);
  switch (kind) {
  | Closed => return(([], v))
  | Variable => return(([bind_v()], var("v")))
  | Operation =>
    QCheck.Gen.bool
    >|= (
      open_operand =>
        if (open_operand) {
          ([bind_v()], operation_on(ty, var("v"), v));
        } else {
          ([], operation_on(ty, v, v));
        }
    )
  | Call =>
    oneof_weighted([
      (
        2,
        QCheck.Gen.bool
        >|= (
          use_var =>
            if (use_var) {
              (
                [(G.Pat.var("f"), id_fn()), bind_v()],
                G.Exp.ap(Forward, var("f"), var("v")),
              );
            } else {
              (
                [(G.Pat.var("f"), id_fn())],
                G.Exp.ap(Forward, var("f"), v),
              );
            }
        ),
      ),
      (1, return(([], G.Exp.ap(Forward, id_fn(), v)))),
    ])
  };
};

/* Replace some part of a closed value [exp] of type [ty] according to [kind]. */
let rec replace_some_part =
        (kind: mutation, ty: Typ.t, exp: Language.Exp.t)
        : QCheck.Gen.t(
            (list((Language.Pat.t, Language.Exp.t)), Language.Exp.t),
          ) => {
  open QCheck.Gen;
  let replace_at_index = (xs, i, f) =>
    List.mapi(xs, ~f=(j, x) => j == i ? f(x) : x);
  let ty_norm = Typ.head(builtin_ctx, ty);
  switch (exp.term, ty_norm.term) {
  | (Tuple(entries), Prod(ty_entries))
      when
        List.length(entries) == List.length(ty_entries)
        && !List.is_empty(entries) =>
    oneof_weighted([
      (1, replace_node(kind, ty, exp)),
      (
        2,
        int_bound(List.length(entries) - 1)
        >>= (
          i => {
            let entry = List.nth_exn(entries, i);
            let ty_entry = List.nth_exn(ty_entries, i);
            replace_some_part(
              kind,
              TupleEntry.value(ty_entry),
              TupleEntry.value(entry),
            )
            >|= (
              ((bindings, sub)) => (
                bindings,
                tuple_entries(
                  replace_at_index(entries, i, TupleEntry.map(_ => sub)),
                ),
              )
            );
          }
        ),
      ),
    ])
  | (ListLit((es, lit_ty)), List(elem_ty)) when !List.is_empty(es) =>
    oneof_weighted([
      (1, replace_node(kind, ty, exp)),
      (
        2,
        int_bound(List.length(es) - 1)
        >>= (
          i =>
            replace_some_part(kind, elem_ty, List.nth_exn(es, i))
            >|= (
              ((bindings, sub)) => (
                bindings,
                list_lit(~ty=lit_ty, replace_at_index(es, i, _ => sub)),
              )
            )
        ),
      ),
    ])
  | (UnOp(Int(Minus), inner), Atom(Int)) =>
    oneof_weighted([
      (2, replace_node(kind, ty, exp)),
      (
        1,
        replace_some_part(kind, ty_norm, inner)
        >|= (((bindings, sub)) => (bindings, un_op(Int(Minus), sub))),
      ),
    ])
  | (Ap(dir, { term: Constructor(ctr, _), _ } as c, arg), Sum(variants)) =>
    let payload_ty =
      List.find_map(
        variants,
        ~f=
          fun
          | ConstructorMap.Variant(name, _, Some(t))
              when String.equal(name, ctr) =>
            Some(t)
          | Variant(_, _, _)
          | BadEntry(_) => None,
      );
    switch (payload_ty) {
    | None => replace_node(kind, ty, exp)
    | Some(arg_ty) =>
      oneof_weighted([
        (1, replace_node(kind, ty, exp)),
        (
          2,
          replace_some_part(kind, arg_ty, arg)
          >|= (((bindings, sub)) => (bindings, G.Exp.ap(dir, c, sub))),
        ),
      ])
    };
  | (Fun(p, body, ann, name), Arrow(_, ret_ty)) =>
    oneof_weighted([
      (1, replace_node(kind, ty, exp)),
      (
        2,
        replace_some_part(kind, ret_ty, body)
        >|= (((bindings, sub)) => (bindings, fn(p, sub, ann, name))),
      ),
    ])
  /* Any other expression/type pair (atoms, empty tuples/lists, nullary
     constructors, or forms added later) is replaced as a whole node. */
  | _ => replace_node(kind, ty, exp)
  };
};

let wrap_lets =
    (bindings: list((Language.Pat.t, Language.Exp.t)), body: Language.Exp.t)
    : Language.Exp.t =>
  List.fold_right(bindings, ~init=body, ~f=((p, def), acc) =>
    let_(p, def, acc)
  );

let gen_livelit_case: QCheck.Gen.t(livelit_case) = {
  open QCheck.Gen;
  let* ll = oneof_list(builtin_livelits);
  let* closed_model =
    oneof_weighted([
      (
        4,
        gen_closed_value(ll.model_t)
        >|= Option.value(
              ~default=Language.Exp.replace_all_ids(ll.model_default),
            ),
      ),
      (1, return(Language.Exp.replace_all_ids(ll.model_default))),
    ]);
  let* kind =
    oneof_list_weighted([
      (2, Closed),
      (2, Variable),
      (1, Operation),
      (1, Call),
    ]);
  let* dir =
    oneof_list_weighted([(4, Operators.Forward), (1, Operators.Reverse)]);
  let* (bindings, model) =
    switch (kind) {
    | Closed =>
      QCheck.Gen.bool
      >|= (
        with_unused =>
          if (with_unused) {
            (
              [
                (
                  typed_var_pat("a", ll.model_t),
                  Language.Exp.replace_all_ids(closed_model),
                ),
              ],
              closed_model,
            );
          } else {
            ([], closed_model);
          }
      )
    | Variable
    | Operation
    | Call => replace_some_part(kind, ll.model_t, closed_model)
    };
  let use_exp = G.Exp.ap(dir, livelit_name(ll.name), model);
  let program = wrap_lets(bindings, use_exp);
  return({
    program,
    use_exp,
    model,
  });
};

let model_closed_law = {
  let without_error = QuickAndSlow.aim(~minimum=100, "without an error");
  let with_error = QuickAndSlow.aim(~minimum=100, "with an error");
  let with_free_vars = QuickAndSlow.aim(~minimum=100, "with free variables");
  let arb =
    QCheck.make(
      ~print=case => QCheck_Util.show_core_exp(case.program),
      gen_livelit_case,
    );
  let cases =
    QuickAndSlow.law(
      ~quick=60,
      ~count=600,
      ~aims=[without_error, with_error, with_free_vars],
      "error_free_livelit_model_is_closed",
      arb,
      ({ program, use_exp, model }) => {
        let (info_map, _) = StandaloneProgram.statics_and_elab(program);
        QuickAndSlow.reach(
          has_error_in(info_map, use_exp) ? with_error : without_error,
        );
        if (!List.is_empty(Language.Exp.free_vars(model))) {
          QuickAndSlow.reach(with_free_vars);
        };
        error_free_livelit_model_is_closed(info_map, use_exp, model);
      },
    );
  /* QuickAndSlow checks aims on the slow suite; on the quick run, also fail
     if any aim was never reached. */
  switch (cases) {
  | [(name, `Quick, run_quick), ...slow] => [
      (
        name,
        `Quick,
        (
          () => {
            without_error.reached = 0;
            with_error.reached = 0;
            with_free_vars.reached = 0;
            run_quick();
            check(
              Alcotest.bool,
              "quick run reached uses without an error",
              true,
              without_error.reached > 0,
            );
            check(
              Alcotest.bool,
              "quick run reached uses with an error",
              true,
              with_error.reached > 0,
            );
            check(
              Alcotest.bool,
              "quick run reached models with free variables",
              true,
              with_free_vars.reached > 0,
            );
          }
        ),
      ),
      ...slow,
    ]
  /* QuickAndSlow.law with quick > 0 puts the `Quick case first; any other
     list shape or external Alcotest speed level must fail rather than
     silently skipping the quick-run aim checks. */
  | _ =>
    invalid_arg(
      "model_closed_law: expected QuickAndSlow.law to start with `Quick",
    )
  };
};

let check_only_bad_livelit_model =
    (label: string, info_map: Statics.Map.t, exp: Language.Exp.t) => {
  let marks =
    Option.value_map(
      Statics.Map.lookup(Language.Exp.rep_id(exp), info_map),
      ~default=[],
      ~f=Info.marks_of,
    );
  check(
    Test_Statics_Prelude.testable_issue,
    label ++ " reports only BadLivelitModel(Int)",
    Test_Statics_Prelude.Marks([
      Mark.BadLivelitModel(Typ.temp(Atom(Int))),
    ]),
    Test_Statics_Prelude.Marks(marks),
  );
  check(
    Alcotest.int,
    label ++ " has only that error node",
    1,
    List.length(Statics.Map.error_ids(info_map)),
  );
};

let tests = (
  "Evaluator.Livelit",
  [
    test_case(
      "Edits to a model dependency and definition",
      `Quick,
      changed_expansion,
    ),
    test_case(
      "Moving a slider vs editing elsewhere",
      `Quick,
      edited_slider_model,
    ),
    test_case("A probe on a livelit shows its value", `Quick, probed),
    test_case("Ensure evaluation of livelit is as expected", `Quick, () => {
      List.iter(
        ~f=
          (livelit: LivelitCtx.raw_livelit) => {
            let model = livelit.model_default;
            let expected_eval =
              switch (livelit.name) {
              | "slider" => sint(50)
              | "emotion" => string("neutral")
              | "js" => string("")
              | _ => Alcotest.fail("Unknown Livelit " ++ livelit.name)
              };

            let model_string =
              switch (model) {
              | { term: Tuple(_), _ } =>
                Printer.of_segment(exp_to_segment(model))
              | _ => "(" ++ Printer.of_segment(exp_to_segment(model)) ++ ")"
              };

            parse_and_evaluate_test(
              Printer.of_segment(exp_to_segment(expected_eval)),
              "^" ++ livelit.name ++ model_string,
            );
          },
        Livelit.livelits,
      )
    }),
    test_case("emotion of a number past the machine integers", `Quick, () =>
      parse_and_evaluate_test({|"happy"|}, "^emotion(12345678901)")
    ),
    test_case(
      "livelits of a negative number",
      `Quick,
      () => {
        parse_and_evaluate_test({|"sad"|}, "^emotion(-5)");
        parse_and_evaluate_test({|"sad"|}, "^emotion(-12345678901)");
        parse_and_evaluate_test("0", "^slider(-5) + 5");
      },
    ),
    test_case(
      "slider model must be a closed value: variable and addition error, literal succeeds",
      `Quick,
      () => {
        let with_var = parse_exp("let a = 4 in ^slider(a)");
        let (var_map, _) = StandaloneProgram.statics_and_elab(with_var);
        let var_use =
          switch (with_var.term) {
          | Let(_, _, body) => body
          /* Only a let expression matches "let a = 4 in ..."; any other
             expression form, including future ones, fails the assertion. */
          | _ => Alcotest.fail("expected a let expression")
          };
        check_only_bad_livelit_model(
          "let a = 4 in ^slider(a)",
          var_map,
          var_use,
        );

        let with_op = parse_exp("^slider(2 + 3)");
        let (op_map, _) = StandaloneProgram.statics_and_elab(with_op);
        check_only_bad_livelit_model("^slider(2 + 3)", op_map, with_op);

        let with_lit = parse_exp("^slider(50)");
        let (lit_map, _) = StandaloneProgram.statics_and_elab(with_lit);
        check(
          Alcotest.int,
          "^slider(50) has no static errors",
          0,
          List.length(Statics.Map.error_ids(lit_map)),
        );
      },
    ),
  ]
  @ model_closed_law,
);
