open Language;
open Test_Statics_Prelude;
open FTemp;
open Typ;

let nested_tests =
    (~well_typed=true, ~speed=`Quick, ~depth=12, what, program: int => Exp.t) => {
  let check = d => {
    let exp = program(d);
    let (s, nodes) = WorkCount.nodes_built(() => statics_unchecked(exp));
    Alcotest.check(
      Alcotest.bool,
      Printf.sprintf("no static errors at depth %d", d),
      well_typed,
      List.is_empty(errors(s)),
    );
    Alcotest.check(
      Alcotest.option(testable_typ),
      Printf.sprintf("type at depth %d", d),
      Some(int()),
      synthesized_type(s, exp),
    );
    nodes;
  };
  [
    Alcotest.test_case(
      Printf.sprintf("nested %s stay within node growth limit", what),
      speed,
      () =>
      WorkCount.check_growth(~n=5, ~what="nodes", check)
    ),
    Alcotest.test_case(
      Printf.sprintf("type and marks for %d nested %s", depth, what),
      speed,
      () =>
      ignore(check(depth))
    ),
  ];
};

/* Nested let-bound functions, each holding the next
   (EditorWork.nested_functions, which the scaling check in bench/scaling
   also counts at several depths). Every let used to analyze its definition up
   to four times, so this took 4^n passes. NAME names the i-th function:
   helpers that all shadow one another (`go`) or a builtin (`length`) must
   avoid exponential blowup too. */
let nested_lets = (~name=Printf.sprintf("f%d"), what) =>
  nested_tests(what, d => AtOnce.exp(EditorWork.nested_functions(~name, d)));

/* LEVEL(i, inner) is the i-th let of DEPTH, holding INNER, and the last holds
   `x`. Parse one level and give each copy fresh ids. A misplaced expression
   or a derivation has to be typed, and typing even one level per function
   took longer than checking the entire program. */
let nested = (~depth, level): Exp.t => {
  /* No type, wherever it stands, as a name in `Int (inner)` would be. But a
     let takes in all that follows it, as the `, 1` of `(inner, 1)`, which would
     be lost with it: only one with no more than its `1` is replaced. */
  let inner = "let inner = 1 in 1";
  /* Level 1 names what it binds f1, g1 or y1. A reference to the outermost
     function f0 must stay f0, even when it is inside another definition. */
  let template = AtOnce.exp(level(1, inner));
  let put = (i, held) => {
    let rename = name =>
      switch (name) {
      | "f1" => "f" ++ Int.to_string(i)
      | "g1" => "g" ++ Int.to_string(i)
      | "y1" => "y" ++ Int.to_string(i)
      | _ => name
      };
    let places = ref(0);
    let exp =
      Language.Exp.map_term(
        ~f_exp=
          (continue, e) =>
            switch (Language.Exp.term_of(e)) {
            | Let({ term: Var("inner"), _ }, _, { term: Atom(_), _ }) =>
              places := places^ + 1;
              held;
            | Var(x) => {
                ...e,
                term: Var(rename(x)),
              }
            /* Any other expression may have it inside. */
            | _ => continue(e)
            },
        ~f_pat=
          (continue, p) =>
            switch (p.term) {
            | Var(x) => {
                ...p,
                term: Var(rename(x)),
              }
            /* Any other pattern may have a variable inside. */
            | _ => continue(p)
            },
        Language.Exp.replace_all_ids(template),
      );
    Alcotest.(check(int, "places for the inner let", 1, places^));
    exp;
  };
  /* A missed name can leave a well-typed chain of shadowing definitions.
     Compare like holes: in Int (x), x would parse as a type. */
  Alcotest.check(
    testable_exp,
    "renaming the template gives level 2",
    AtOnce.exp(level(2, inner)),
    put(2, AtOnce.exp(inner)),
  );
  let body =
    List.range(0, depth - 1)
    |> List.fold_right(~init=AtOnce.exp(level(depth - 1, "x")), ~f=put);
  IdTagged.FreshGrammar.(Exp.let_(Pat.var("x"), Exp.int(1), body));
};

/* The same for functions that call themselves, which took 2^n or 3^n passes.
   Under ~only_type, nested recursive lets take at most quadratic work (<= 4x
   when depth doubles), whereas 2^n multiplies nodes by 2^depth (32x from 5
   to 10). The most expensive shapes to parse are left to the full run. */
let nested_recursive_lets = (~well_typed=?, ~speed=?, ~depth=?, what, level) =>
  nested_tests(~well_typed?, ~speed?, ~depth?, what, d =>
    nested(~depth=d, level)
  );

/* Programs of let-bound functions that call themselves, each other and the
   ones around them: annotated, unannotated and mutually recursive, some of
   them ill typed. FNS and VARS are the names in scope. */
let rec gen_recursive_lets = (~fns, ~vars, size): QCheck.Gen.t(string) => {
  open QCheck.Gen;
  let sp = Printf.sprintf;
  let call = map2(sp("%s(%s - 1)"), oneof_list(fns), oneof_list(vars));
  let leaf =
    oneof_weighted([
      (3, call),
      (3, oneof_list(vars)),
      (1, oneof_list(["1", "true", "?"])),
    ]);
  let smaller = (~fns=fns, ~vars=vars, ()) =>
    gen_recursive_lets(~fns, ~vars, size - 1);
  let one = {
    let* f = oneof_list(["f", "g", "h"]);
    let fns = [f, ...fns];
    let* def = smaller(~fns, ~vars=["x", ...vars], ());
    let* body = smaller(~fns, ());
    oneof_list([
      sp("let %s = fun x -> (%s) in %s", f, def, body),
      sp("let %s = fun x : Int -> (%s) + %s(x - 1) in %s", f, def, f, body),
      sp("let %s : Int -> Int = fun x -> (%s) in %s", f, def, body),
      sp("let %s : Int -> Bool = fun x -> (%s) in %s", f, def, body),
      sp("let %s : Int = fun x -> (%s) in %s", f, def, body),
      sp("let %s(x: Int): Int = (%s) in %s", f, def, body),
    ]);
  };
  let two = {
    let fns = ["even", "odd", ...fns];
    let* pat =
      oneof_list([
        "even, odd",
        "even : Int -> Int, odd : Int -> Int",
        "even, odd : Int -> Int",
      ]);
    let* def1 = smaller(~fns, ~vars=["x", ...vars], ());
    let* def2 = smaller(~fns, ~vars=["y", ...vars], ());
    let+ body = smaller(~fns, ());
    sp("let (%s) = (fun x -> %s, fun y -> %s) in %s", pat, def1, def2, body);
  };
  size <= 0
    ? leaf
    : oneof_weighted([
        (1, leaf),
        (1, map2(sp("%s + (%s)"), leaf, smaller())),
        (
          1,
          map3(
            sp("if %s < 1 then %s else %s"),
            oneof_list(vars),
            leaf,
            smaller(),
          ),
        ),
        (4, one),
        (1, two),
      ]);
};

/* A let's early passes see its binders at other types than its final one (?
   when unannotated), and may skip what is inside a definition, so an info
   kept from one of them, or missing, shows here. */
let uses_see_binder_types =
  QuickAndSlow.law(
    ~quick=30,
    ~count=100,
    "every use of a variable has the type its binder records",
    QCheck.make(
      ~print=Fn.id,
      QCheck.Gen.(
        int_range(1, 4)
        >>= gen_recursive_lets(~fns=["string_of_int"], ~vars=["z"])
        >|= Printf.sprintf("let z = 1 in %s")
      ),
    ),
    code => {
      let exp = AtOnce.exp(code);
      let s = statics(exp);
      let agrees = (use: Info.exp, x) =>
        switch (Ctx.lookup_var(use.ctx, x)) {
        | None => true
        | Some({ id, typ, _ }) =>
          Language.Typ.fast_equal(use.syn_ty, typ)
          && (
            switch (Statics.Map.lookup_pat(id, s)) {
            | Some(binder) => Language.Typ.fast_equal(typ, binder.ty)
            /* a builtin */
            | None => true
            }
          )
        };
      let all_agree = ref(true);
      let check_use = (continue, e: Exp.t) => {
        switch (e.term) {
        | Var(x) =>
          all_agree :=
            all_agree^
            && Statics.Map.lookup_exp(Language.Exp.rep_id(e), s)
            |> Option.exists(~f=use => agrees(use, x))
        /* Only a variable is a use of one, whatever forms there are. */
        | _ => ()
        };
        continue(e);
      };
      ignore(Language.Exp.map_term(~f_exp=check_use, exp));
      all_agree^;
    },
  );

/* --- The type-only pass --- */

/* The expressions in EXP to which a pass for the type alone gives another type
   than the full pass, each where it stands: with the ctx it has there, and
   both with what is expected of it there and on its own. */
let type_only_disagreements = (exp: Exp.t): list(string) => {
  let s = statics(exp);
  let found = ref([]);
  let check = (e: Exp.t, ~ctx, ~ana) => {
    let types = (~only_type) => {
      let (info: Info.exp, _, _) =
        Statics.uexp_to_info_map(
          ~ctx,
          ~ana,
          ~only_type,
          ~ancestors=[],
          e,
          Statics.Map.empty,
        );
      (info.elab_syn_ty, info.syn_ty);
    };
    let (elab, syn) = types(~only_type=false);
    let (elab', syn') = types(~only_type=true);
    if (!(
          Language.Typ.fast_equal(elab, elab')
          && Language.Typ.fast_equal(syn, syn')
        )) {
      let show = QCheck_Util.show_core_typ;
      found :=
        [
          Printf.sprintf(
            "%s: %s and %s, but %s and %s for the type alone",
            QCheck_Util.show_core_exp(e),
            show(elab),
            show(syn),
            show(elab'),
            show(syn'),
          ),
          ...found^,
        ];
    };
  };
  let f_exp = (continue, e: Exp.t) => {
    switch (Statics.Map.lookup_exp(Language.Exp.rep_id(e), s)) {
    | Some({ ctx, ana, _ }) =>
      check(e, ~ctx, ~ana);
      check(e, ~ctx, ~ana=Unknown(SynSwitch) |> Language.Typ.temp);
    /* in a type */
    | None => ()
    };
    continue(e);
  };
  ignore(Language.Exp.map_term(~f_exp, exp));
  found^;
};

let type_only_agrees = (what, code) =>
  Alcotest.test_case(
    "a pass for the type alone gives the full pass's type: " ++ what,
    `Quick,
    () =>
    Alcotest.(check(list(string)))(
      code,
      [],
      type_only_disagreements(parse_exp(code)),
    )
  );

/* Programs of the forms a type-only pass leaves parts out of, and of those
   beside them that it must not: lets whose variables are ascribed, in all, in
   part or not at all, also with types that are partly unknown; labeled tuples
   and fields; calls, some with a `_`; label builtins; modules with a
   signature; cases, type functions, types named inside and functions that call
   each other. Many are ill typed. */
let gen_labeled = (size: int): QCheck.Gen.t(string) => {
  open QCheck.Gen;
  let sp = Printf.sprintf;
  let name = oneof_list(["x", "y", "f", "g"]);
  let ty =
    oneof_list([
      "Int",
      "?",
      "(a=Int)",
      "(a=?)",
      "(a=Int, b=Bool)",
      "(a=Int, b=?)",
      "(?, Int)",
      "Int -> (a=Int)",
      "Int -> ?",
      "(a=Int) -> Int",
      "(a=Int, b=Int) -> (a=Int)",
      "[(a=Int)]",
      "T",
      "A",
      "A -> (a=A)",
      "poly A -> A -> (a=A)",
    ]);
  let leaf =
    oneof_weighted([
      (4, name),
      (3, oneof_list(["1", "true", "?", "(a=1)", "(b=true, a=1)"])),
    ]);
  let rec go = size => size <= 0 ? leaf : compound(size)
  and compound = size => {
    let e = go(size - 1);
    let small = go(size / 2);
    let let_ = {
      let* x = name;
      let* y = name;
      let* t = ty;
      let* u = ty;
      let* pat =
        oneof_list([
          x,
          sp("%s : %s", x, t),
          sp("(%s : %s)", x, t),
          sp("(%s : %s, %s : %s)", x, t, y, u),
          sp("(%s : %s, %s)", x, t, y),
          sp("(0, %s)", y),
          sp("(Some(%s), %s)", x, y),
          sp("((b=%s, _), %s)", x, y),
          sp("(a=%s : %s, b=%s : %s)", x, t, y, u),
          sp("(%s, %s) : (%s, %s)", x, y, t, u),
          sp("[%s : %s]", x, t),
          sp("%s(%s : %s)", x, y, t),
          sp("%s(%s : %s) : %s", x, y, t, u),
          "_",
        ]);
      map2(sp("(let %s = %s in %s)", pat), e, e);
    };
    let call =
      oneof([
        map2(sp("%s(%s)"), small, e),
        map2(sp("%s(a=%s)"), name, e),
        map2(sp("%s(_, %s)"), name, e),
        map2(sp("%s(b=_, a=%s)"), name, e),
        map2(sp("%s(%s, _)"), small, e),
      ]);
    /* Mostly with labels to take, as without them all of these are ill typed. */
    let labels =
      oneof_weighted([(1, e), (3, map(sp("(a=%s, b=true)"), e))]);
    let builtin =
      oneof([
        map(sp("project_labels(%s, `a`)"), labels),
        map(sp("project_labels(%s, `b`, `a`)"), labels),
        map(sp("select_labels(%s, `a`)"), labels),
        map(sp("omit_labels(%s, `a`)"), labels),
        map(sp("omit_all_labels(%s)"), labels),
        map(sp("to_lvs(%s)"), labels),
        map2(
          sp({|from_lvs([(label="a", value=%s), (label="%s", value=true)])|}),
          e,
          oneof_list(["a", "b"]),
        ),
        map(sp("select_labels(%s, _)"), labels),
      ]);
    let module_ = {
      let* x = name;
      let* t = ty;
      let* u = ty;
      let* member =
        oneof_list([x, sp("%s : %s", x, t), sp("%s(z : %s)", x, t)]);
      let* m =
        oneof_list([
          "module M",
          sp("module M : { let %s : %s }", x, u),
          sp("let M : { let %s : %s }", x, u),
        ]);
      map2(sp("(%s = { let %s = %s } in %s)", m, member), e, e);
    };
    let mutual = {
      let* t = ty;
      let* u = ty;
      let* pat =
        oneof_list([
          "(f, g)",
          sp("(f : %s, g : %s)", t, u),
          sp("(f : %s, g)", t),
          sp("(f, g) : (%s, %s)", t, u),
        ]);
      let* body = oneof_list(["f(1)", "g(1).a", "(f, g)"]);
      map2(
        (f, g) =>
          sp("(let %s = (fun x -> %s, fun y -> %s) in %s)", pat, f, g, body),
        small,
        small,
      );
    };
    let other =
      oneof([
        map2(sp("(%s : %s)"), e, ty),
        map(sp("(a=%s)"), e),
        map2(sp("(a=%s, b=%s)"), small, e),
        map(sp("%s.a"), e),
        map3(sp("(fun %s : %s -> %s)"), name, ty, e),
        map2(sp("(fun %s -> %s)"), name, e),
        map3(sp("(if %s then %s else %s)"), small, small, e),
        map2(sp("[%s, %s]"), small, e),
        map(sp("M.%s"), name),
        map3(sp("(case %s | (x : %s) => %s | y => y end)"), small, ty, e),
        map2(sp("(case %s | (x, y) => %s | _ => x end)"), small, e),
        map2(sp("(type T = %s in %s)"), ty, e),
        map2(sp("(typfun A -> %s)@<%s>"), e, ty),
        map(sp("(typfun A -> %s)"), e),
        mutual,
      ]);
    oneof_weighted([
      (1, leaf),
      (4, let_),
      (3, call),
      (2, builtin),
      (1, module_),
      (3, other),
    ]);
  };
  go(size) >|= sp("type T = (a=?) in %s");
};

/* Each subexpression is checked on its own in both passes. Keep the
   larger programs for the full run. */
let type_only_law =
  QuickAndSlow.law(
    ~quick=3,
    ~count=100,
    "a pass for the type alone gives the full pass's type",
    {
      let largest = QuickAndSlow.is_quick_run ? 2 : 5;
      QCheck.make(
        ~print=Fn.id,
        QCheck.Gen.(int_range(1, largest) >>= gen_labeled),
      );
    },
    code =>
    switch (type_only_disagreements(AtOnce.exp(code))) {
    | [] => true
    | [_, ..._] as found =>
      QCheck.Test.fail_report(String.concat(~sep="\n", found))
    }
  );

/* `f(true)`, where f takes an Int, is an error wherever it is written, and
   whether or not another function is around f. USE holds it where the co_ctx
   does not record it. */
let recursive_use_is_checked = (what, use) =>
  Alcotest.test_case(
    "a recursive use is checked " ++ what,
    `Quick,
    () => {
      let f = Printf.sprintf("let f = fun x : Int -> (%s) in f(1)", use);
      let nested = Printf.sprintf("let k = fun y : Int -> (%s) in k(1)", f);
      let error_count = code =>
        List.length(errors(statics(parse_exp(code))));
      Alcotest.check(Alcotest.int, "on its own", 1, error_count(f));
      Alcotest.check(
        Alcotest.int,
        "in another function",
        1,
        error_count(nested),
      );
    },
  );

/* An ascribed definition's own type says whether its let is recursive: only
   then is F in scope in it. The definition is `fun x -> f(x)`, ascribed TY,
   and WRITE puts wrappers around that. */
let ascription_decides = (~write=Fn.id, ty, ~recursive) => {
  let def = write(Printf.sprintf("((fun x -> f(x)) : %s)", ty));
  Alcotest.test_case(
    Printf.sprintf(
      "%s is %s",
      def,
      recursive ? "recursive" : "not recursive",
    ),
    `Quick,
    () => {
      let has_free_f = code =>
        List.exists(errors(statics(parse_exp(code))), ~f=((_, marks)) =>
          List.mem(marks, Language.Mark.Free("f"), ~equal=Poly.equal)
        );
      let code =
        Printf.sprintf(
          "type F = Int -> Int in type N = Int in let f = %s in 1",
          def,
        );
      Alcotest.check(
        Alcotest.bool,
        "f is free",
        !recursive,
        has_free_f(code),
      );
      /* A let in a definition is also analyzed for its type alone. */
      Alcotest.check(
        Alcotest.bool,
        "f is free, in another function",
        !recursive,
        has_free_f(
          Printf.sprintf("let g = fun y -> (%s) + g(y) in 1", code),
        ),
      );
    },
  );
};

/* A derivation quotes the function around it, `$f`, which has a function's
   type and not an ALFA expression's: an error, and one the co_ctx knows
   nothing of. The early passes over an unannotated `$f` have it at `?`, where
   it is none. */
let quote_is_checked = (what, code) =>
  Alcotest.test_case(
    "a derivation's quote of the function around it is checked: " ++ what,
    `Quick,
    () =>
    Alcotest.check(
      Alcotest.int,
      "errors",
      1,
      List.length(Statics.Map.error_ids(statics(parse_exp(code)))),
    )
  );

/* A submodule can call itself too, by a name written as a constructor. */
let submodule_use_is_checked = (what, use) =>
  Alcotest.test_case(
    "a submodule's recursive use is checked " ++ what,
    `Quick,
    () => {
      let code =
        Printf.sprintf(
          "let m = {module F = fun x : Int -> (%s); let v = F(1)} in m.v",
          use,
        );
      Alcotest.check(
        Alcotest.int,
        "errors",
        1,
        List.length(errors(statics(parse_exp(code)))),
      );
    },
  );

/* The entry for NAME in the ctx at the one empty hole in CODE. */
let entry_at_hole = (code, name): option(Ctx.var_entry) => {
  let s = statics(parse_exp(code));
  let ctxs =
    Id.Map.fold(s, ~init=[], ~f=(~key as _, ~data as info: Info.t, acc) =>
      switch (info) {
      | InfoExp({ user_term: { term: EmptyHole, _ }, ctx, _ }) => [
          ctx,
          ...acc,
        ]
      | _ => acc
      }
    );
  switch (ctxs) {
  | [ctx, ..._] => Ctx.lookup_var(ctx, name)
  | [] => Alcotest.fail("no hole in " ++ code)
  };
};

/* Inside its own definition, a let-bound function's name has the
   definition's synthesized type when the let is recursive (any function
   is, structurally), and is not in scope when it is not, whether or not
   the definition mentions it and whatever the name shadows. */
let binder_inside = (~var="foo", name, code, expected: option(string)) =>
  Alcotest.test_case(name, `Quick, () =>
    Alcotest.check(
      Alcotest.option(Alcotest.string),
      code,
      expected,
      entry_at_hole(code, var)
      |> Option.map(~f=(v: Ctx.var_entry) =>
           Language.Typ.pretty_print(v.typ)
         ),
    )
  );

let builtin_length_inside = (name, code) =>
  Alcotest.test_case(
    name,
    `Quick,
    () => {
      let builtin =
        Ctx.lookup_var(Builtins.ctx_init(Some(Int)), "length")
        |> Option.map(~f=(v: Ctx.var_entry) => v.id);
      Alcotest.check(
        Alcotest.bool,
        code,
        true,
        Option.is_some(builtin)
        && Option.equal(
             Id.equal,
             builtin,
             entry_at_hole(code, "length")
             |> Option.map(~f=(v: Ctx.var_entry) => v.id),
           ),
      );
    },
  );

/* Every info inside a reused definition, and every pre-labeled info a
   label inference keeps, has its ctx repaired: the binder has its
   synthesized type at each of them, whatever kind of info it is. The
   definition binds x, so an info is inside it exactly when x is in its
   ctx. KINDS pins which kinds of info the program reaches. An expression
   cannot reach the others: statics records InfoMod only for misplaced
   module parts, a `module M = ...` overwrites its InfoMPat with the
   pattern of the let it expands to, and Secondary infos are never in
   the map. */
let binder_repaired_everywhere_inside = (name, code, kinds) =>
  Alcotest.test_case(
    name,
    `Quick,
    () => {
      let rec infos = (info: Info.t) =>
        switch (info) {
        | InfoExp({
            label_inference:
              Some(SingletonLabelInference({ pre_labeled_info, _ })),
            _,
          }) => [
            (info, "exp"),
            ...infos(InfoExp(pre_labeled_info))
               |> List.map(~f=((i, _)) => (i, "pre_labeled_info")),
          ]
        | InfoPat({
            label_inference:
              Some(SingletonLabelInference({ pre_labeled_info, _ })),
            _,
          }) => [
            (info, "pat"),
            ...infos(InfoPat(pre_labeled_info))
               |> List.map(~f=((i, _)) => (i, "pre_labeled_info")),
          ]
        | InfoExp({
            label_inference: Some(MultiLabelInference(_)) | None,
            _,
          }) => [
            (info, "exp"),
          ]
        | InfoPat({
            label_inference: Some(MultiLabelInference(_)) | None,
            _,
          }) => [
            (info, "pat"),
          ]
        | InfoTyp(_) => [(info, "typ")]
        | InfoTPat(_) => [(info, "tpat")]
        | InfoMod(_) => [(info, "mod")]
        | InfoSig(_) => [(info, "sig")]
        | InfoMPat(_) => [(info, "mpat")]
        | InfoLabel(_) => [(info, "label")]
        | InfoHyp(_) => [(info, "hyp")]
        | Secondary(_) => [(info, "secondary")]
        | InfoDrv(_) => []
        };
      let inside =
        statics(parse_exp(code))
        |> Id.Map.data
        |> List.concat_map(~f=infos)
        |> List.filter(~f=((info, _)) =>
             Option.is_some(Ctx.lookup_var(Info.ctx_of(info), "x"))
           );
      let foo_types =
        List.map(inside, ~f=((info, _)) =>
          Ctx.lookup_var(Info.ctx_of(info), "foo")
          |> Option.map(~f=(v: Ctx.var_entry) =>
               Language.Typ.pretty_print(v.typ)
             )
        )
        |> List.dedup_and_sort(~compare=Option.compare(String.compare));
      Alcotest.check(
        Alcotest.list(Alcotest.option(Alcotest.string)),
        "foo's type at every info inside",
        [Some("Int -> Int")],
        foo_types,
      );
      Alcotest.check(
        Alcotest.list(Alcotest.string),
        "kinds of info inside",
        kinds,
        List.map(inside, ~f=snd)
        |> List.dedup_and_sort(~compare=String.compare),
      );
    },
  );

let fact = {|let fact = fun n -> if n == 0 then 1 else n * fact(n - 1) in fact(5)|};

let nested_cases =
  [
    nested_lets("let-bound functions"),
    nested_lets(~name=_ => "go", "helpers all named go"),
    nested_lets(~name=_ => "length", "helpers all named length, a builtin"),
    nested_recursive_lets("recursive functions", (i, inner) =>
      Printf.sprintf(
        "let f%d = fun x : Int -> if x < 1 then 1 else (%s) + f%d(x - 1) in f%d(1)",
        i,
        inner,
        i,
        i,
      )
    ),
    nested_recursive_lets("annotated recursive functions", (i, inner) =>
      Printf.sprintf(
        "let f%d : Int -> Int = fun x -> (%s) + f%d(x - 1) in f%d(1)",
        i,
        inner,
        i,
        i,
      )
    ),
    nested_recursive_lets(
      "recursive functions that return a labeled tuple", (i, inner) =>
      Printf.sprintf(
        "let f%d = fun x : Int -> (a=if x < 1 then 1 else (%s) + f%d(x - 1).a) in f%d(1).a",
        i,
        inner,
        i,
        i,
      )
    ),
    nested_recursive_lets(
      "recursive functions with a labeled parameter", (i, inner) =>
      Printf.sprintf(
        "let f%d = fun (a=x : Int) -> if x < 1 then 1 else (%s) + f%d(a=x - 1) in f%d(1)",
        i,
        inner,
        i,
        i,
      )
    ),
    nested_recursive_lets(
      ~speed=`Slow,
      "recursive functions in a label builtin's tuple",
      (i, inner) =>
      Printf.sprintf(
        "let f%d = fun x : Int -> let (y, _) = project_labels((a=(%s), b=2), `a`, `b`) in y + f%d(x - 1) in f%d(1) + 1",
        i,
        inner,
        i,
        i,
      )
    ),
    nested_recursive_lets(
      ~well_typed=false,
      ~speed=`Slow,
      "recursive functions in the type of a list pattern's element",
      (i, inner) =>
      Printf.sprintf(
        "let f%d = fun x : Int -> let [p : test (%s) == 1 end] = [?] in f%d(x - 1) in f%d(1) + 1",
        i,
        inner,
        i,
        i,
      )
    ),
    /* Where a type with one labeled field is expected, the type of what is
       there is asked for first. */
  ]
  @ List.map(
      ~f=((what, level)) => nested_recursive_lets(~depth=20, what, level),
      [
        (
          "functions annotated to return a labeled tuple",
          (i, inner) =>
            Printf.sprintf(
              "let f%d : Int -> (a=Int) = fun x -> (%s) in f%d(1).a",
              i,
              inner,
              i,
            ),
        ),
        (
          "functions with a labeled tuple as return type",
          (i, inner) =>
            Printf.sprintf(
              "let f%d(x : Int) : (a=Int) = (%s) in f%d(1).a",
              i,
              inner,
              i,
            ),
        ),
        (
          "lets annotated with a labeled tuple that is unknown in part",
          (i, inner) =>
            Printf.sprintf(
              "let y%d : (a=(Int, ?)) = ((%s), 1) in let (y, _) = y%d.a in y",
              i,
              inner,
              i,
            ),
        ),
        (
          "lets annotated with a labeled tuple",
          (i, inner) =>
            Printf.sprintf("let y%d : (a=Int) = (%s) in y%d.a", i, inner, i),
        ),
        (
          "arguments for a labeled parameter",
          (_, inner) => Printf.sprintf("(? : (a=Int) -> Int)(%s)", inner),
        ),
        (
          "ascriptions to a labeled tuple",
          (_, inner) => Printf.sprintf("((%s) : (a=Int)).a", inner),
        ),
      ],
    )
  @ [
    nested_recursive_lets("pairs of mutually recursive functions", (i, inner) =>
      Printf.sprintf(
        "let (f%d, g%d) = (fun x -> g%d(x) + (%s), fun x -> f%d(x) + 1) in f%d(1) + 1",
        i,
        i,
        i,
        inner,
        i,
        i,
      )
    ),
    nested_recursive_lets(
      "recursive functions that call the outermost", (i, inner) =>
      Printf.sprintf(
        "let f%d = fun x -> (%s) + f%d(x) + f0(x) in f%d(1) + 1",
        i,
        inner,
        i,
        i,
      )
    ),
    nested_recursive_lets(
      ~well_typed=false, "ill-typed recursive functions", (i, inner) =>
      Printf.sprintf(
        "let f%d = fun x : Int -> (%s) + f%d(true) in f%d(1)",
        i,
        inner,
        i,
        i,
      )
    ),
    nested_recursive_lets(
      /* 2^n passes, not 3^n */
      ~depth=16,
      "recursive functions whose name is also a helper's parameter",
      (i, inner) =>
      Printf.sprintf(
        "let f%d = fun x : Int -> let g(f%d) = 1 in (%s) + f%d(x - 1) in f%d(1)",
        i,
        i,
        inner,
        i,
        i,
      )
    ),
    /* Inside an ascription or a type argument of the one around it. */
  ]
  @ List.map(
      [
        (
          "a theorem in an ascription",
          "(theorem t = (",
          ") == 1 in 1 : Int)",
          true,
          `Quick,
        ),
        (
          "a misplaced expression in a type argument",
          "(typfun a -> 1)@<test (",
          ") == 1 end>",
          false,
          `Slow,
        ),
        ("a hole in a type", "(? : Int (", "))", false, `Quick),
      ],
      ~f=((what, before, after, well_typed, speed)) =>
      nested_recursive_lets(
        ~well_typed, ~speed, "recursive functions in " ++ what, (i, inner) =>
        Printf.sprintf(
          "let f%d = fun x : Int -> let _ = %s%s%s in f%d(x - 1) in f%d(1) + 1",
          i,
          before,
          inner,
          after,
          i,
          i,
        )
      )
    )
  @ [
    nested_recursive_lets(
      "recursive functions in a theorem statement", (i, inner) =>
      Printf.sprintf(
        "let f%d = fun x : Int -> theorem t = (%s) == 1 in f%d(x - 1) in f%d(1) + 1",
        i,
        inner,
        i,
        i,
      )
    ),
    nested_recursive_lets(
      /* 2^n passes, not 3^n */
      ~depth=16,
      ~speed=`Slow,
      "recursive functions in a theorem under unary negation",
      (i, inner) =>
      Printf.sprintf(
        "let f%d = fun x : Int -> let _ = -(theorem t = (%s) == 1 in 1) in f%d(x - 1) in f%d(1) + 1",
        i,
        inner,
        i,
        i,
      )
    ),
    nested_recursive_lets(
      ~well_typed=false,
      /* 2^n passes, not 3^n */
      ~depth=20,
      "functions annotated with a type that is not a function's",
      (i, inner) =>
      Printf.sprintf(
        "let f%d : Int = fun x -> (%s) + f%d(x) in f%d + 1",
        i,
        inner,
        i,
        i,
      )
    ),
    nested_recursive_lets(
      ~well_typed=false,
      ~depth=20,
      "functions ascribed a type that is not a function's",
      (i, inner) =>
      Printf.sprintf(
        "let f%d = ((fun x -> (%s) + f%d(x)) : Int) in f%d + 1",
        i,
        inner,
        i,
        i,
      )
    ),
    nested_recursive_lets(
      ~depth=20,
      ~well_typed=false,
      "functions with a derivation, annotated with a type that is not a function's",
      (_, inner) =>
      Printf.sprintf(
        "let f : Int = fun x -> let d = of_alfa_exp 1 end in (%s) in 1",
        inner,
      )
    ),
    nested_recursive_lets(
      ~depth=20, ~speed=`Slow, "functions with a derivation", (_, inner) =>
      Printf.sprintf(
        "let f = fun x : Int -> let d = of_alfa_exp 1 end in (%s) in f(1)",
        inner,
      )
    ),
  ];

/* Nest a partly annotated pattern inside pairs and singleton lists. */
let sibling_program = {
  open QCheck.Gen;
  let* layers = list_size(int_range(0, 4), int_range(0, 2));
  let* inner = bool;
  let+ shape = int_range(0, 5);
  let pair =
    switch (shape) {
    | 0 => ("(? : T)", "(a : String, b)")
    | 1 => ("(y=1, x=true)", "(x=a : String, y=b)")
    | 2 => ("(true, 1)", "(a : String, ?=b)")
    | 3 => ("(true, ?=(1, 2))", "(a : String, (b, _))")
    | 4 => ("(true, ?=[1])", "(a : String, [b])")
    | _ =>
      inner
        ? ("(true, [1])", "(a : String, [b])")
        : ("(true, 1)", "(a : String, b)")
    };
  let (value, pat) =
    List.fold(
      layers,
      ~init=pair,
      ~f=((v, p), layer) => {
        let wrap = (s, other) =>
          switch (layer) {
          | 0 => "[" ++ s ++ "]"
          | 1 => "(" ++ s ++ ", " ++ other ++ ")"
          | _ => "(" ++ other ++ ", " ++ s ++ ")"
          };
        (wrap(v, "1"), wrap(p, "_"));
      },
    );
  Printf.sprintf(
    "type T = (Bool, Int) in let t = %s in let %s = t in (a,b)",
    value,
    pat,
  );
};

/* A mismatch keeps the annotation on a and the corresponding inferred type on b. */
let sibling_keeps_type = code => {
  let e = AtOnce.exp(code);
  let s = statics(e);
  Option.exists(
    synthesized_type(s, e),
    ~f=Language.Typ.fast_equal(prod([string(), int()])),
  );
};

let sibling_law =
  QuickAndSlow.law(
    ~quick=4,
    ~count=80,
    "an unannotated sibling keeps its type on mismatch (#2742)",
    QCheck.make(~print=Fn.id, sibling_program),
    sibling_keeps_type,
  );

/* A positional tuple pattern in a let misses exactly when a value escapes
   it. Omitted labels do not give the definition a type error. */
let let_takes_labels = ((src, misses)) => {
  let marks = errors(statics(parse_exp(src))) |> List.concat_map(~f=snd);
  switch (marks) {
  | [] => !misses
  | [InexhaustiveMatch([], Pat(_))] => misses
  | _ => QCheck.Test.fail_report(show_issue(Marks(marks)))
  };
};

let labeled_lets = {
  open Test_CoverageLaws;
  let draw = rs => {
    let inner = Tuple([(Named("a"), Int), (Named("b"), Bool)]);
    let outer =
      Tuple([(Named("a"), pair_type(Int, Bool)), (Named("b"), Int)]);
    let ty =
      QCheck.Gen.oneof_list(
        [inner, pair_type(inner, Bool), List(inner), outer],
        rs,
      );
    let pat = gen_own_pat(~clean=true, ty, rs);
    let (plain, _) = render(~note=ignore, ~wrap=(_, t) => t, rs, true, ty);
    let src =
      Printf.sprintf(
        "fun x : (%s) -> let %s = x in 0",
        K.Print.typ(plain),
        source(pat),
      );
    let misses =
      List.exists(values(ty), ~f=v => !matches(~holes=false, pat, v));
    (src, misses);
  };
  QuickAndSlow.law(
    ~quick=8,
    ~count=100,
    "A let takes missing labels from the value it matches",
    QCheck.make(~print=fst, draw),
    let_takes_labels,
  );
};

/* A positional tuple pattern takes omitted labels from a labeled tuple
   literal definition and evaluates without a label cast failure (#3929). */
let deferred_labeled_let = (~inexhaustive, what, src, expected) =>
  Alcotest.test_case(
    what,
    `Quick,
    () => {
      let exp = parse_exp(src);
      let (map, elab) =
        Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), exp);
      let marks = errors(map) |> List.concat_map(~f=snd);
      switch (marks) {
      | [] when !inexhaustive => ()
      | [InexhaustiveMatch([], Pat(_))] when inexhaustive => ()
      | _ =>
        Alcotest.failf(
          "Unexpected marks in %s: [%s]",
          src,
          String.concat(~sep=", ", messages(map)),
        )
      };
      Test_Evaluator_Prelude.evaluation_test(
        what,
        parse_exp(expected),
        elab,
      );
    },
  );

/* A field constrained by the pattern still rejects a labeled definition. */
let constrained_field = (what, src) =>
  Alcotest.test_case(
    what,
    `Quick,
    () => {
      let map = statics(parse_exp(src));
      switch (marked(map)) {
      | [
          InfoExp({
            user_term: { term: Var("x"), _ },
            marks: [ExpectationMismatch(_)],
            _,
          }),
        ] =>
        ()
      | _ =>
        Alcotest.failf(
          "Expected one type mismatch on x in %s, got [%s]",
          src,
          String.concat(~sep=", ", messages(map)),
        )
      };
    },
  );

let tests = (
  "Statics.Let",
  labeled_lets
  @ sibling_law
  @ [
    deferred_labeled_let(
      ~inexhaustive=true,
      "A literal tuple pattern takes labels from a labeled literal (#3929)",
      "let (0, x) = (a=0, b=1) in x",
      "1",
    ),
    deferred_labeled_let(
      ~inexhaustive=true,
      "Nested literal tuple patterns take labels from nested labeled literals",
      "let (0, (1, x)) = (a=0, b=(c=1, d=2)) in x",
      "2",
    ),
    deferred_labeled_let(
      ~inexhaustive=false,
      "A nested positional tuple pattern takes labels from a labeled literal",
      "let ((a, b), x) = (p=(c=1, d=2), q=3) in a",
      "1",
    ),
    constrained_field(
      "A written field type constrains the definition",
      "fun x : (a=Int, Int) -> let (y : Int, _) = x in y",
    ),
    constrained_field(
      "A constructor constrains the definition",
      "type T = + C in fun x : (a=T, Int) -> let (C, _) = x in 0",
    ),
    constrained_field(
      "A nested label constrains the definition",
      "fun x : (a=(b=Int, Int), Int) -> let ((b=y, _), _) = x in y",
    ),
    Alcotest.test_case(
      "a written poly with an open tuple entry keeps its body",
      `Quick,
      () => {
        let written = parse_typ("poly c -> (?, Int)");
        let inferred = parse_typ("poly b -> Bool");
        Alcotest.check(
          testable_typ,
          "written poly",
          written,
          Language.Typ.match_synswitch(written, inferred),
        );
      },
    ),
    Alcotest.test_case(
      "a wrapped synthesis request takes the inferred poly",
      `Quick,
      () => {
        let request = poly(TPat.var("c"), parens(unknown(SynSwitch)));
        let inferred = parse_typ("poly b -> Bool");
        Alcotest.check(
          testable_typ,
          "inferred poly",
          inferred,
          Language.Typ.match_synswitch(request, inferred),
        );
      },
    ),
    Alcotest.test_case(
      "the definition and the use of b both mismatch (#2742)",
      `Quick,
      () => {
        let s =
          statics(
            AtOnce.exp(
              "let t = (true, 1) in let (a : Int, b) = t in (b : String)",
            ),
          );
        let mismatches =
          marked(s)
          |> List.map(
               ~f=
                 fun
                 | Language.Info.InfoExp({
                     user_term: { term: Var(name), _ },
                     marks: [ExpectationMismatch(_) as m],
                     _,
                   }) => {
                     if (String.equal(name, "b")) {
                       Alcotest.(
                         check(
                           bool,
                           "b is Int against String",
                           true,
                           Test_Statics_Modules.is_atom_vs(String, Int, m),
                         )
                       );
                     };
                     name;
                   }
                 | _ => Alcotest.fail("unexpected mark"),
             );
        Alcotest.(
          check(
            list(string),
            "mismatches",
            ["b", "t"],
            List.sort(mismatches, ~compare=String.compare),
          )
        );
      },
    ),
    reports_errors(
      2,
      "a label hole keeps the type of an unlabeled sibling",
      "let t=(true,1) in let (a:String,?=b)=t in b&&true",
    ),
    reports_errors(
      2,
      "a label hole in the value keeps the types of nested siblings",
      "let t = (true, ?=(1, 2)) in let (a:String, (b, c)) = t in b && true",
    ),
    reports_errors(
      1,
      "an unrelated label gives no type to b",
      "let t=(x=1,z=true) in let (x=a:Int,y=b)=t in b+1",
    ),
    reports_errors(
      1,
      "a reordered label does not give b the type of x",
      "let t=(y=1,x=true) in let (x=a:Bool,y=b)=t in b+1",
    ),
    reports_errors(
      2,
      "the inferred component is visible through a type alias",
      "type T=(Bool,Int) in let (a:Int,b)=(?:T) in b&&true",
    ),
    synthesizes(
      "inexhaustive let synthesizes its body type (#1671)",
      {|let [x] = [1] in 1|},
      Some(int()),
    ),
    fully_consistent_typecheck(
      "exhaustive let synthesizes its body type",
      {|let x = [1] in 1|},
      Some(int()),
    ),
    synthesizes(
      "a recursive binding is bound at the type its definition has with the pattern at its own type",
      {|let f = fun x -> f in f|},
      Some(arrow(unknown(Internal), unknown(Internal))),
    ),
    fully_consistent_typecheck(
      "a recursive binding checks against an annotation its unrolling would not",
      {|let f = fun x -> f in let y : Int -> Int = f in y|},
      Some(arrow(int(), int())),
    ),
    fully_consistent_typecheck(
      "a let-bound function",
      {|let f = fun x -> x + 1 in f(2)|},
      Some(int()),
    ),
    Alcotest.test_case(
      "a let-bound function that calls itself is still recursive",
      `Quick,
      () => {
        let exp = parse_exp(fact);
        let (s, elab) =
          Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), exp);
        Alcotest.check(
          Alcotest.int,
          "no static errors",
          0,
          List.length(errors(s)),
        );
        Alcotest.check(
          Alcotest.option(testable_typ),
          "type",
          Some(int()),
          synthesized_type(s, exp),
        );
        Alcotest.check(
          Alcotest.bool,
          "elaborates to a fixpoint",
          true,
          String.is_substring(Language.Exp.show(elab), ~substring="FixF"),
        );
        Test_Evaluator_Prelude.evaluation_test(
          "fact(5)",
          parse_exp("120"),
          elab,
        );
      },
    ),
    fully_consistent_typecheck(
      "a let-bound function shadowing an earlier one",
      {|let f = fun x -> x in let f = fun y -> y + 1 in f(2)|},
      Some(int()),
    ),
  ]
  @ List.concat(nested_cases)
  @ [
    ascription_decides("Int", ~recursive=false),
    ascription_decides("N", ~recursive=false),
    ascription_decides("(F, F)", ~recursive=false),
    ascription_decides("[?]", ~recursive=false),
    ascription_decides("Int -> Int", ~recursive=true),
    ascription_decides("Bool -> Int", ~recursive=true),
    ascription_decides("F", ~recursive=true),
    ascription_decides("?", ~recursive=true),
    ascription_decides("? -> ?", ~recursive=true),
    ascription_decides("Unbound", ~recursive=true),
    ascription_decides(
      ~write=Printf.sprintf("(^^fold(%s))"),
      "Int",
      ~recursive=false,
    ),
    ascription_decides(
      ~write=Printf.sprintf("(^^fold(%s))"),
      "F",
      ~recursive=true,
    ),
    ascription_decides(
      ~write=Printf.sprintf("(%s : Int)"),
      "F",
      ~recursive=false,
    ),
    ascription_decides(
      ~write=Printf.sprintf("(%s : F)"),
      "Int",
      ~recursive=true,
    ),
  ]
  @ List.map(
      ~f=((what, code)) => type_only_agrees(what, code),
      [
        /* The definition says the type. */
        ("a let that is not ascribed", "let y = (a=1) in y"),
        ("a let ascribed in part", "let (x : Int, y) = (1, (a=1)) in y"),
        (
          "a let ascribed in part, by a list",
          "let (x : Int) :: y = [1, 2] in y",
        ),
        (
          "a constructor's argument that is not ascribed",
          "type S(b) = + C + D(b) in let d : S(Int) = D(1) in let D(x) = d in x",
        ),
        /* It does not. */
        (
          "a let with one name twice",
          "let d : (b=?, ?) = ? in let (x : ?, b=x : Bool) = d in x",
        ),
        ("an annotated let", "let y : (a=Int) = 1 in y"),
        ("an annotation of ?", "let y : ? = (a=1) in y"),
        (
          "a constructor's argument, ascribed",
          "type S = + C + D((a=?)) in let D(x : ?) = D(1) in x",
        ),
        ("a constructor", "type S = + C + D(Int) in let C = C in (a=1)"),
        ("a literal", "let (1, y : (a=?)) = (1, 1) in y"),
        ("a hole as a pattern", "let (?, y : (a=?)) = (1, 1) in y"),
        ("a partly unknown annotation", "let y : (a=?) = 1 in y"),
        (
          "a partly unknown annotation in an alias",
          "type T = (a=?) in let y : T = 1 in y.a",
        ),
        (
          "a partly unknown function type",
          "let f : Int -> ? = fun x -> (a=x) in f(1)",
        ),
        ("ascribed parts", "let (x : ?, y : (a=?)) = (true, 1) in (y, x)"),
        /* A module exports the types of its binders. */
        ("a member with a partly unknown type", "{ let y : (a=?) = 1 }"),
        (
          "a member with a signature",
          "let M : { let y : (a=?) } = { let y = 1 } in M.y",
        ),
        (
          "a function member with a partly unknown signature",
          "({ let f(x : Int) = (a=x) } : { let f : Int -> ? })",
        ),
        (
          "a module with a signature",
          "module M : { let y : (a=?) } = { let y = 1 } in M.y",
        ),
        ("a call", "let f : (a=Int) -> (b=Int) = ? in f(1)"),
        ("a call of ?", "let f = ? in f(1)"),
        (
          "a call that takes one of two",
          "let f : (a=Int, b=Bool) -> Int = ? in f(_, true)",
        ),
        (
          "a call that takes one by its label",
          "let f : (a=Int, b=Bool) -> Int = ? in f(b=_, a=1)",
        ),
        ("an ascription", "((a=1) : (a=?))"),
        ("a fact only", "theorem t = true in t"),
        (
          "a fact and a variable of the same name",
          "let t = (a=1) in theorem t = t.a == 1 in t",
        ),
        (
          "a misplaced fact name and an ill-typed statement",
          "type T = Int in theorem _ : T = 1 in (a=true)",
        ),
        ("project_labels", "project_labels((a=1, b=true), `b`, `a`)"),
        ("select_labels", "select_labels((a=1, b=true), `a`)"),
        ("omit_labels", "omit_labels((a=1, b=true), `a`)"),
        ("omit_all_labels", "omit_all_labels((a=1, b=true))"),
        ("to_lvs", "to_lvs((a=1, b=2))"),
        ("group_by_label", {|group_by_label([(a="x", b=1)], `a`)|}),
        ("a partial project_labels", "project_labels((a=1, b=true), _)"),
        /* Forms that leave nothing out, each around one that does. */
        ("a case", "case ((a=1) : (a=?)) | z => z end"),
        ("a sequence", "((1 : ?); ((a=1) : (a=?)))"),
        ("a cons", "((a=1) : (a=?)) :: []"),
        ("a concatenation", "[((a=1) : (a=?))] @ []"),
        ("an extension", "((a=1) : (a=?)) ... (b=2)"),
        ("a negation", "-(1 : ?)"),
        ("a test", "test (true : ?) end"),
        ("a use", "use Float in ((a=1) : (a=?))"),
        (
          "a type function, applied",
          "(typfun A -> fun (x : A) -> ((a=x) : (a=?)))@<Int>(1)",
        ),
        ("a fixpoint", "(fix f : Int -> (a=?) -> fun x -> (a=x))(1)"),
      ],
    )
  @ type_only_law
  @ [
    /* The argument that is given is looked at twice, once for its type alone. */
    Test_TypWalk.at_once(
      ~count=IdTagged.built, ~n=5, "nested calls with a `_`", n =>
      List.init(n, ~f=Fn.id)
      |> List.fold(~init="1", ~f=(inner, _) =>
           Printf.sprintf("f(%s, _)(1)", inner)
         )
      |> Printf.sprintf("let f : ((a=Int), Int) -> Int = ? in %s")
      |> AtOnce.exp
      |> statics_unchecked
      |> ignore
    ),
  ]
  @ [
    quote_is_checked(
      "unannotated",
      "let $f = fun x : Int -> (let d = of_alfa_exp $f end in 1) in $f(1)",
    ),
    quote_is_checked(
      "annotated and recursive",
      "let $f : Int -> Int = fun x -> (let d = of_alfa_exp $f end in $f(x)) in $f(1)",
    ),
    recursive_use_is_checked(
      "in a theorem statement",
      "theorem p = f(true) == 1 in 1",
    ),
    recursive_use_is_checked(
      "in the body of a theorem of the same name",
      "theorem f = true in f(true)",
    ),
    /* The parameters of function sugar are not in scope in its body. */
  ]
  @ List.map(["g(f)", "g(a)(f)", "g(a, f)", "g(f : Int) : Int"], ~f=binder =>
      recursive_use_is_checked(
        "after a function whose parameter has its name: " ++ binder,
        Printf.sprintf("let %s = 1 in theorem p = f(true) == 1 in 1", binder),
      )
    )
  @ [
    submodule_use_is_checked(
      "in a theorem statement",
      "theorem p = F(true) == 1 in 1",
    ),
    submodule_use_is_checked(
      "in the body of a theorem",
      "theorem f = true in F(true)",
    ),
    binder_inside(
      "inside its definition, a function has its synthesized type",
      "let foo = fun (x : Int) -> x + ? in foo(1)",
      Some("Int -> Int"),
    ),
    binder_inside(
      "inside its definition, an unannotated function has its synthesized type",
      "let foo = fun x -> 1 + ? in foo(1)",
      Some("? -> Int"),
    ),
    binder_inside(
      "inside its definition, a function shadowing another has its own type",
      "let foo = fun (b : Bool) -> b in let foo = fun (x : Int) -> x + ? in foo(1)",
      Some("Int -> Int"),
    ),
    binder_inside(
      ~var="length",
      "inside its definition, a function shadowing a builtin has its own type",
      "let length = fun (xs : [Int]) -> 1 + ? in length([1])",
      Some("[Int] -> Int"),
    ),
    binder_inside(
      "inside its definition, a non-recursive let's name is not in scope",
      "let foo : Int = fun x -> ? in 1",
      None,
    ),
    binder_inside(
      "inside its definition, a non-recursive let's name is the outer one",
      "let foo = fun (b : Bool) -> b in let foo : Int = fun x -> ? in 1",
      Some("Bool -> Bool"),
    ),
    builtin_length_inside(
      "a non-recursive let shadowing a builtin sees the builtin inside",
      "let length : Int = fun x -> ? in 1",
    ),
    binder_inside(
      "inside a nested recursive function, the outer one has its synthesized type",
      "let foo = fun (x : Int) -> let go = fun (y : Int) -> go(y) + foo(?) in go(x) + 1 in foo(1)",
      Some("Int -> Int"),
    ),
    binder_inside(
      ~var="go",
      "inside a nested recursive function, it has its synthesized type",
      "let foo = fun (x : Int) -> let go = fun (y : Int) -> go(y) + foo(?) in go(x) + 1 in foo(1)",
      Some("Int -> Int"),
    ),
    binder_repaired_everywhere_inside(
      "inside its definition, every kind of info sees the function's type",
      {|let foo = fun (x : Int) ->
          let id = typfun A -> fun (y : A) -> y in
          module M = { type T = Int; let z : T = x } in
          let s : { let z : Int } = { let z = x } in
          let a = (a = x) in
          case (a = x) | 0 => id@<Int>(M.z) | _ => s.z + a end
        in foo(1)|},
      /* module items record their own infos (InfoMod) here */
      [
        "exp",
        "label",
        "mod",
        "pat",
        "pre_labeled_info",
        "sig",
        "tpat",
        "typ",
      ],
    ),
  ]
  @ uses_see_binder_types,
);
