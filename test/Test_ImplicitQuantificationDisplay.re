/* Display, result, stepper, and probe tests for implicit quantification (#1270):
   - CursorInspector and the context panel show an outermost implicit `poly`
     only with the "Implicit quantifiers" setting on, in errors too, and say what
     to write where it is the reason for the error.
   - EvalResult and StepperView hide inserted `typfun`s and `@<...>` type
     instantiations when the setting is off, and show them dimmed
     (`.implicit-quantifier`) when on, while keeping explicit ones normal.
   - ProbeText.format_value and ProjectorInfo.utility_hidden strip implicit
     `typfun`s and `@<...>` instantiations (while utility_shown keeps them).
   - CachedSyntax.calculate refreshes shapes when ~show_implicit_quantifiers
     toggles. */

open Alcotest;
open Haz3lcore;
open Language;
open Test_Statics_Prelude;

/* As in Test_Statics_Prelude, but read at once: the tests are of what is
   shown of a program. */
let parse_exp = AtOnce.exp;
module H = Virtual_dom_test_helpers.Node_helpers;

let mk_globals =
    (
      ~show_fn_bodies=false,
      ~enable_proof=?,
      ~show_implicit_quantifiers: bool,
      (),
    )
    : Web.Globals.t => {
  let settings = Web.Settings.Model.init;
  Web.Globals.Model.init(
    ~settings={
      ...settings,
      core: {
        ...settings.core,
        show_implicit_quantifiers,
        evaluation: {
          ...settings.core.evaluation,
          show_fn_bodies,
          enable_proof:
            Option.value(
              enable_proof,
              ~default=settings.core.evaluation.enable_proof,
            ),
        },
      },
    },
    (),
  );
};

let inspect_exp =
    (~show_implicit_quantifiers: bool, ~show_type_colon=?, info: Info.exp)
    : H.t => {
  let globals = mk_globals(~show_implicit_quantifiers, ());
  Web.CursorInspector.exp_view(~globals, ~show_type_colon?, info)
  |> H.unsafe_convert_exn;
};

/* The words that [node] shows. */
let words = (node: H.t): string =>
  H.inner_text(node)
  /* The code view ends a line with a zero-width space. */
  |> String.substr_replace_all(~pattern="\u{200B}", ~with_="")
  |> String.split(~on=' ')
  |> List.filter(~f=word => !String.is_empty(word))
  |> String.concat(~sep=" ");

let rec implicit_quantifier_texts = (node: H.t): list(string) =>
  switch (node) {
  | Text(_)
  | Widget => []
  | Element({ children, _ }) =>
    let here =
      H.has_class(node, ~cls="implicit-quantifier")
        ? [String.strip(H.inner_text(node))] : [];
    here @ List.concat_map(children, ~f=implicit_quantifier_texts);
  };

let exp_infos_of_map = (info_map: Statics.Map.t): list(Info.exp) =>
  Id.Map.fold(info_map, ~init=[], ~f=(~key as id, ~data as info, acc) =>
    switch (info) {
    | Info.InfoExp(e) when Id.equal(id, Info.id_of(info)) => [e, ...acc]
    | InfoExp(_)
    | InfoPat(_)
    | InfoTyp(_)
    | InfoTPat(_)
    | InfoMod(_)
    | InfoSig(_)
    | InfoLabel(_)
    | InfoHyp(_)
    | InfoMPat(_)
    | InfoDrv(_)
    | Secondary(_) => acc
    }
  );

let exp_infos = (code: string): list(Info.exp) =>
  exp_infos_of_map(statics(parse_exp(code)));

let is_var = (name: string, info: Info.exp): bool =>
  Poly.equal(info.user_term.term, Grammar.Var(name));

let find_exp_info = (code: string, ~f: Info.exp => bool): Info.exp =>
  switch (List.filter(exp_infos(code), ~f)) {
  | [info] => info
  | found =>
    failf("expected one matching InfoExp, found %d", List.length(found))
  };

let probe_text_value = (code: string): string => {
  let z =
    switch (Parser.to_zipper(~root=Exp, code)) {
    | Some(z) => z
    | None => failf("did not parse: %s", code)
    };
  let MakeTerm.{ term, _ } = MakeTerm.from_zip_for_sem(z, ~root=Exp);
  let probe_ids =
    Id.Map.merge_skewed(
      Id.Map.map(Id.Map.of_list(z.refractors.manuals), ~f=_ => ()),
      Id.Map.map(z.refractors.multis.ephemerals, ~f=_ => ()),
      ~combine=(~key as _, (), ()) =>
      ()
    );
  let (info_map, elaborated) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
  let targets: Sample.targets =
    Id.Map.fold(
      probe_ids, ~init=Id.Map.empty, ~f=(~key as id, ~data as (), acc) =>
      Id.Map.set(
        acc,
        ~key=id,
        ~data=Sample.{ refs: Statics.Map.refs_in(info_map, id) },
      )
    );
  let (_, state) =
    Evaluator.evaluate(
      ~eval_info=EvalInfo.of_targets(targets),
      ~env=Builtins.env_init,
      elaborated,
    );
  let probe_map = EvaluatorState.get_probes(state);
  let rendered = ProbeText.of_zipper(~info_map, ~probe_map, z);
  switch (String.substr_index(rendered, ~pattern=" ≡ ")) {
  | Some(i) => String.drop_prefix(rendered, i + String.length(" ≡ "))
  | None => failf("expected probe value divider in: %s", rendered)
  };
};

let eval_value = (code: string): Exp.t => {
  let (_, elaborated) =
    Statics.mk(
      CoreSettings.on,
      Builtins.ctx_init(Some(Int)),
      parse_exp(code),
    );
  let (value, _) = Evaluator.evaluate(~env=Builtins.env_init, elaborated);
  value;
};

let render_with_utility = (u: ProjectorBase.utility, value: Exp.t): string =>
  u.exp_to_seg(~inline=true, value |> DHExp.strip_ascriptions)
  |> u.seg_to_string;

let cached_statics_of = (code: string): CachedStatics.t => {
  CachedStatics.init(
    ~settings=CoreSettings.on,
    ~stitch=Fun.id,
    ~is_dynamic_term=false,
    ~root=Exp,
    AtOnce.zipper(code),
  );
};

let render_eval_result =
    (~show_fn_bodies=false, ~show_implicit_quantifiers: bool, code: string)
    : H.t => {
  let globals = mk_globals(~show_fn_bodies, ~show_implicit_quantifiers, ());
  let st = cached_statics_of(code);
  let model =
    Web.EvalResult.Update.calculate(
      ~settings=globals.settings.core,
      ~queue_worker=None,
      ~is_edited=true,
      st,
      Web.EvalResult.Model.init,
    );
  let (nodes, _) =
    Web.EvalResult.View.view(
      ~globals,
      ~signal=_ => Virtual_dom.Vdom.Effect.Ignore,
      ~inject=_ => Virtual_dom.Vdom.Effect.Ignore,
      ~selected=None,
      ~locked=false,
      model,
    );
  Virtual_dom.Vdom.Node.div(nodes) |> H.unsafe_convert_exn;
};

let stepper_of =
    (~show_implicit_quantifiers: bool, code: string)
    : (Web.Globals.t, SemanticCtx.t, Web.StepperView.Model.t) => {
  let globals = mk_globals(~show_implicit_quantifiers, ());
  let st = cached_statics_of(code);
  let ctx =
    SemanticCtx.of_ctx_and_env(Builtins.ctx_init(None), Builtins.env_init);
  let stepper =
    Web.StepperView.Update.calculate(
      ~settings=Util.Calc.NewValue(globals.settings.core),
      ~ctx=Util.Calc.OldValue(ctx),
      Util.Calc.NewValue(st.elaborated),
      Web.StepperView.Model.init,
    );
  (globals, ctx, stepper);
};

let render_stepper_model =
    (~globals: Web.Globals.t, stepper: Web.StepperView.Model.t): H.t => {
  let nodes =
    Web.StepperView.View.view(
      ~globals,
      ~signal=_ => Virtual_dom.Vdom.Effect.Ignore,
      ~inject=_ => Virtual_dom.Vdom.Effect.Ignore,
      ~selected=None,
      stepper,
    );
  Virtual_dom.Vdom.Node.div(nodes) |> H.unsafe_convert_exn;
};

let render_stepper = (~show_implicit_quantifiers: bool, code: string): H.t => {
  let (globals, _, stepper) = stepper_of(~show_implicit_quantifiers, code);
  render_stepper_model(~globals, stepper);
};

let rec find_with_handler = (event_name: string, node: H.t): option(H.t) =>
  switch (node) {
  | Text(_)
  | Widget => None
  | Element({ handlers, children, _ }) =>
    if (List.exists(handlers, ~f=((name, _)) =>
          String.equal(name, event_name)
        )) {
      Some(node);
    } else {
      List.find_map(children, ~f=find_with_handler(event_name));
    }
  };

/* The pull request's examples. */
let design = {|let id : a -> a = fun x -> x in
let swap = fun (p : (a, b)) -> case p | (x, y) => (y, x) end in
let k(x : a)(y : b) : a = x in
let g : poly a -> a -> a = fun x -> x in
(id@<Int>(1), swap@<Int, Bool>((1, true)), k@<Int, Bool>(1)(true), g@<String>("s"))|};
let map = {|let map : (a -> b, [a]) -> [b] = fun (f, xs) ->
case xs | [] => [] | x :: t => f(x) :: map@<a, b>(f, t) end in
map@<Int, String>(string_of_int, [1, 2, 3])|};

let tests = (
  "ImplicitQuantification.Display",
  [
    test_case(
      "inspector hides outermost implicit poly on a term's own type when setting off",
      `Quick,
      () => {
        let src = {|let id : a -> a = fun x -> x in id|};
        let id_info = find_exp_info(src, ~f=is_var("id"));
        let node_off = inspect_exp(~show_implicit_quantifiers=false, id_info);
        check(
          list(string),
          "hidden when setting off",
          [],
          implicit_quantifier_texts(node_off),
        );
        let node_on = inspect_exp(~show_implicit_quantifiers=true, id_info);
        check(
          list(string),
          "shown when setting on",
          ["poly a ->"],
          implicit_quantifier_texts(node_on),
        );
      },
    ),
    test_case(
      "inspector says how to name a type variable that has no name here",
      `Quick,
      () => {
        let said = src => {
          let globals = mk_globals(~show_implicit_quantifiers=false, ());
          Id.Map.fold(
            statics(parse_exp(src)),
            ~init=[],
            ~f=(~key as id, ~data as info: Info.t, acc) =>
            switch (info) {
            | InfoTyp({ marks: [_, ..._], _ } as typ)
                when Id.equal(id, Info.id_of(info)) => [
                Web.CursorInspector.typ_view(~globals, typ)
                |> H.unsafe_convert_exn
                |> H.inner_text
                |> String.filter(~f=c =>
                     Char.is_print(c) && !Char.is_whitespace(c)
                   ),
                ...acc,
              ]
            /* only the types with an error are asked for */
            | _ => acc
            }
          );
        };
        check(
          list(string),
          "the definition calls it otherwise",
          ["aiscalledbinthisdefinition"],
          said(
            "let f : poly a -> a -> a = typfun b -> fun (x : a) -> x in f",
          ),
        );
        check(
          list(string),
          "and an outer type has that name",
          ["aiscalledbinthisdefinition"],
          said(
            "type b = Int in let f : poly a -> a -> a = typfun b -> fun (x : a) -> x in f",
          ),
        );
        check(
          list(string),
          "its typfun is left out",
          ["anotfound;writetypfuna->...tobindit"],
          said(
            "let f : Int -> (poly a -> a -> a) = fun n -> fun x -> (x : a) in f",
          ),
        );
        check(
          list(string),
          "nothing is left out",
          ["anotfound"],
          said("fun (x : a) -> x"),
        );
      },
    ),
    test_case(
      "the inspector tells a type variable from a type",
      `Quick,
      () => {
        let globals = mk_globals(~show_implicit_quantifiers=false, ());
        /* What is said of each use of the type [name], once each. */
        let said = (name, src) =>
          Id.Map.fold(
            statics(parse_exp(src)), ~init=[], ~f=(~key as _, ~data, acc) =>
            switch (data) {
            | InfoTyp({ user_term, _ } as typ)
                when String.equal(Typ.pretty_print(user_term), name) => [
                Web.CursorInspector.typ_view(~globals, typ)
                |> H.unsafe_convert_exn
                |> words,
                ...acc,
              ]
            /* Only the uses of that type are asked for. */
            | _ => acc
            }
          )
          |> List.dedup_and_sort(~compare=String.compare);
        List.iter(
          [
            ("a", "let f : a -> a = fun x -> x in f", "is a type variable"),
            (
              "a",
              "let f : poly a -> a -> a = typfun a -> fun x -> x in f",
              "is a type variable",
            ),
            ("a", "type P(a) = (a, a) in 1", "is a type variable"),
            (
              "L",
              "type L = + Nope + More(Int, L) in 1",
              "is equal to rec L -> ( + Nope + More ( Int , L ) )",
            ),
            ("Int", "let x : [Int] = [1] in x", "is a type"),
          ],
          ~f=((name, src, kind)) =>
          check(list(string), src, [name ++ " " ++ kind], said(name, src))
        );
      },
    ),
    test_case(
      "a constructor reads as declared where nothing says its type arguments",
      `Quick,
      () => {
        let res = "type Res(err, ok) = + Bad(err) + Good(ok) in ";
        let shown = src =>
          inspect_exp(
            ~show_implicit_quantifiers=false,
            find_exp_info(src, ~f=info =>
              switch (info.user_term.term) {
              | Constructor(_) => true
              /* Only the constructor is asked for. */
              | _ => false
              }
            ),
          )
          |> words;
        List.iter(
          [
            ("Bad", ": err -> Res ( err , ok )"),
            ("Good(3)", ": ok -> Res ( err , ok )"),
            (
              "(Bad : Int -> Res(Int, Bool))",
              ": Int -> Res ( Int , Bool ) equals expected type",
            ),
            ("module Good = { let x = 1 } in Good", ": { let x : Int }"),
          ],
          ~f=((src, text)) =>
          check(string, src, text, shown(res ++ src))
        );
        /* In a pattern as in an expression. */
        let shown_in_pattern = src =>
          Id.Map.fold(
            statics(parse_exp(src)), ~init=[], ~f=(~key as _, ~data, acc) =>
            switch (data) {
            | InfoPat({ cls: Pat(Constructor), _ } as pat) => [
                Web.CursorInspector.pat_view(
                  ~globals=mk_globals(~show_implicit_quantifiers=false, ()),
                  pat,
                )
                |> H.unsafe_convert_exn
                |> words,
                ...acc,
              ]
            /* Only constructors are asked for. */
            | _ => acc
            }
          );
        check(
          list(string),
          "in a pattern, nothing said",
          [": err -> Res ( err , ok )"],
          shown_in_pattern(res ++ "fun x -> case x | Bad(e) => 1 end"),
        );
        check(
          list(string),
          "in a pattern, said",
          [": Int -> Res ( Int , Bool )"],
          shown_in_pattern(
            res ++ "fun (x : Res(Int, Bool)) -> case x | Bad(e) => 1 end",
          ),
        );
      },
    ),
    test_case(
      "an error between types that would read the same shows their polys, dimmed",
      `Quick,
      () => {
        let shown = (show_implicit_quantifiers, src) =>
          words(
            inspect_exp(
              ~show_implicit_quantifiers,
              find_exp_info(src, ~f=info => !List.is_empty(info.marks)),
            ),
          );
        let swapped = "let f = (type Swap(x, y) = (y, x) in let g : Swap(a, b) -> (a, b) = ? in g) in let h : (b, a) -> (a, b) = f in h";
        let orders = ": poly a, b -> ( b , a ) -> ( a , b ) inconsistent with expected type poly b, a -> ( b , a ) -> ( a , b )";
        let dropped = "let f = (type Const(x, y) = x in let g : Const(Int, a) -> Int = ? in g) in ";
        let numbers = " have inconsistent types: poly a -> Int -> Int , Int -> Int";
        List.iter(
          [
            (swapped, orders),
            /* One that is written shows as it is. */
            (
              "let f : poly a, b -> (b, a) -> (a, b) = fun (x, y) -> (y, x) in let h : (b, a) -> (a, b) = f in h",
              ": poly a , b -> ( b , a ) -> ( a , b ) inconsistent with expected type poly b, a -> ( b , a ) -> ( a , b )",
            ),
            (dropped ++ "[f, fun (x : Int) -> x]", "Elements" ++ numbers),
            (
              dropped ++ "case 1 | 1 => f | _ => fun (x : Int) -> x end",
              "Branches" ++ numbers,
            ),
            (
              "module M : { let f : a -> a } = { let f(x : a, y : b) = x } in M",
              ": ( a , b ) -> a inconsistent with expected type a -> a",
            ),
            (
              "module M : { let f : poly a, b -> a -> a } = { let f = fun (x : a) -> x } in M",
              ": poly a -> a -> a inconsistent with expected type poly a , b -> a -> a",
            ),
          ],
          ~f=((src, expected)) =>
          check(string, src, expected, shown(false, src))
        );
        check(
          string,
          "as with the setting on",
          orders,
          shown(true, swapped),
        );
      },
    ),
    test_case(
      "the derivation inspector shows the type of a quoted variable without its poly",
      `Quick,
      () =>
      List.iter(
        [("", "a -> a"), ("type a = Int in ", "a ' -> a '")],
        ~f=((alias, ty)) => {
          let src =
            "let $id : a -> a = fun x -> x in "
            ++ alias
            ++ "of_alfa_exp $id end";
          let map = statics(parse_exp(src));
          let shown =
            Id.Map.data(map)
            |> List.filter_map(~f=info =>
                 switch (info) {
                 | Info.InfoDrv(info) when DrvInfo.is_error(info) =>
                   Web.DrvCursorInspector.drv_view(
                     ~globals=
                       mk_globals(~show_implicit_quantifiers=false, ()),
                     info,
                   )
                   |> H.unsafe_convert_exn
                   |> words
                   |> Option.some
                 /* Only the quotation is of interest. */
                 | _ => None
                 }
               );
          check(
            list(string),
            src,
            ["Expected a variable of sort ALFAExp, got " ++ ty],
            shown,
          );
          check(
            bool,
            "the message as text: " ++ src,
            true,
            List.exists(ErrorPrint.all(map), ~f=message =>
              String.is_suffix(
                message,
                ~suffix=
                  " "
                  ++ String.substr_replace_all(ty, ~pattern=" '", ~with_="'"),
              )
            ),
          );
        },
      )
    ),
    test_case(
      "a type without a context, as in the debug sidebar, shows its poly",
      `Quick,
      () => {
        let id =
          find_exp_info(
            "let id : a -> a = fun x -> x in id",
            ~f=is_var("id"),
          );
        check(
          string,
          "the type of id",
          "poly a -> a -> a",
          Web.CodeViewable.view_typ(
            ~globals=mk_globals(~show_implicit_quantifiers=false, ()),
            ~settings=
              ExpToSegment.Settings.of_core(~inline=true, CoreSettings.off),
            id.syn_ty,
          )
          |> H.unsafe_convert_exn
          |> words,
        );
      },
    ),
    test_case(
      "a primed variable of a poly that is left out has a tooltip",
      `Quick,
      () => {
        let rec titles = (node: H.t): list(string) =>
          switch (node) {
          | Text(_)
          | Widget => []
          | Element({ attributes, children, _ }) =>
            List.filter_map(attributes, ~f=((name, value)) =>
              Option.some_if(String.equal(name, "title"), value)
            )
            @ List.concat_map(children, ~f=titles)
          };
        let said = src =>
          inspect_exp(
            ~show_implicit_quantifiers=false,
            List.hd_exn(List.filter(exp_infos(src), ~f=is_var("id"))),
          )
          |> titles;
        let id = "let id : a -> a = fun x -> x in ";
        let any = "any type; nothing binds a' here";
        check(
          list(string),
          "below a type of that name",
          [any, any],
          said(id ++ "type a = Int in id"),
        );
        check(
          list(string),
          "in its own definition",
          [any, any],
          said("let id : a -> a = fun x -> let g = id in x in 1"),
        );
        check(list(string), "where the name is free", [], said(id ++ "id"));
        check(
          list(string),
          "not one that something binds, shadowed",
          [],
          said(
            "let f : a -> a = fun id -> type a = Int in let g = id in id in 1",
          ),
        );
      },
    ),
    test_case(
      "inspector shows the type that a `_` argument expects", `Quick, () =>
      check(
        string,
        "of a function applied to types",
        "Expecting type Int",
        inspect_exp(
          ~show_implicit_quantifiers=false,
          find_exp_info(
            "let f(x : a, y : b) = x in f@<Int, Bool>(_, true)", ~f=info =>
            Exp.is_deferral(info.user_term)
          ),
        )
        |> H.inner_text
        /* The code view ends a line with a zero-width space. */
        |> String.substr_replace_all(~pattern="\u{200B}", ~with_="")
        |> String.strip,
      )
    ),
    test_case(
      "a type equal to the expected one shows no implicit poly",
      `Quick,
      () => {
        let shown = src => {
          let node =
            inspect_exp(
              ~show_implicit_quantifiers=false,
              find_exp_info(src, ~f=is_var("id")),
            );
          check(
            bool,
            src,
            true,
            String.is_substring(
              H.inner_text(node),
              ~substring="equals expected type",
            ),
          );
          implicit_quantifier_texts(node);
        };
        check(
          list(string),
          "both implicit",
          [],
          shown({|let id : a -> a = fun x -> x in let k : a -> a = id in k|}),
        );
        check(
          list(string),
          "one written",
          [],
          shown(
            {|let id : a -> a = fun x -> x in let k : poly a -> a -> a = id in k|},
          ),
        );
      },
    ),
    test_case(
      "the inspector says what is expected only if the program says it",
      `Quick,
      () => {
        let shown = (~of_, src) =>
          inspect_exp(
            ~show_implicit_quantifiers=false,
            find_exp_info(src, ~f=is_var(of_)),
          )
          |> H.inner_text
          /* The code view ends a line with a zero-width space. */
          |> String.substr_replace_all(~pattern="\u{200B}", ~with_="")
          |> String.split(~on=' ')
          |> List.filter(~f=word => !String.is_empty(word))
          |> String.concat(~sep=" ")
          |> text_without_tag_ids;
        List.iter(
          [
            (
              "f",
              "let f : a -> b -> a = fun x -> fun y -> x in f@<Int, Bool>(1)",
              ": a -> b -> a",
            ),
            (
              "f",
              "let f : poly a -> a -> a = typfun a -> fun x -> x in f@<Int>(1)",
              ": poly a -> a -> a",
            ),
            ("f", "let f : Int -> Int = fun x -> x in f(3)", ": Int -> Int"),
            (
              "f",
              "let f : Int -> Int = fun x -> x in 3 |> f",
              ": Int -> Int",
            ),
            (
              "id",
              "let id : a -> a = fun x -> x in let g : b -> b = id in g",
              ": a -> a equals expected type",
            ),
            (
              "y",
              "let f : [?] -> Int = fun x -> 1 in let y = [1] in f(y)",
              ": [ Int ] consistent with expected type [ ? ]",
            ),
            /* A name that means another binding there is tagged (a tag is text
               of its own): one that the type binds, by primes, and one from
               outside, by the place where it is written. */
            (
              "id",
              "let id : a -> a = fun x -> x in type a = Int in id",
              ": a ' -> a '",
            ),
            (
              "g",
              "let f(x : a) : Int = let g = f in g@<a>(x) in 1",
              ": a ' -> Int",
            ),
            (
              "p",
              "let f : (b, b') -> Int = fun p -> let g : poly b -> b -> Int = typfun b -> fun z -> let w = p in 1 in 1 in f",
              ": ( b ~ , b' )",
            ),
            /* The holes of `? -> ?` are drawn, and have no text. */
            (
              "n",
              "let n = 3 in n(3)",
              ": Int inconsistent with expected type ->",
            ),
          ],
          ~f=((of_, src, expected)) =>
          check(string, src, expected, shown(~of_, src))
        );
      },
    ),
    test_case(
      "an implicit poly does not show",
      `Quick,
      () => {
        let shown = (of_, src) =>
          words(
            inspect_exp(
              ~show_implicit_quantifiers=false,
              find_exp_info(src, ~f=is_var(of_)),
            ),
          );
        List.iter(
          [
            (
              "compared with the names in another order",
              "f",
              {|let f : a -> b -> a = fun x -> fun y -> x in
let g : b -> a -> ? = f in g|},
              ": a -> b -> a consistent with expected type b -> a -> ?",
            ),
            (
              "under a type of that name",
              "id",
              {|let id : a -> a = fun x -> x in type a = Int in id|},
              ": a ' -> a '",
            ),
            (
              "under a type of another name",
              "id",
              {|let id : a -> a = fun x -> x in type b = Int in id|},
              ": a -> a",
            ),
            (
              "before a written poly",
              "f",
              {|let f : poly a -> a -> b -> a = fun x -> fun y -> x in f|},
              ": poly a -> a -> b -> a",
            ),
            (
              "a variable dropped by a module's alias",
              "g",
              {|module M = { type Const(x, y) = x; let f : Const(Int, a) -> Int = fun x -> x } in let g = M.f in g|},
              ": M . Const ( Int , a ) -> Int",
            ),
            (
              "a variable dropped by a signature's alias",
              "g",
              {|module M : { type Const(x, y) = x; let f : Const(Int, a) -> Int } = { type Const(x, y) = x; let f = fun x -> x } in let g = M.f in g|},
              ": M . Const ( Int , a ) -> Int",
            ),
            (
              "a variable dropped by a local alias",
              "f",
              {|let f = (type Const(x, y) = x in let g : Const(Int, a) -> Int = fun x -> x in g) in f|},
              ": Int -> Int",
            ),
            (
              "a variable left only in a signature by a local alias",
              "f",
              {|let f = (type K(a) = Int in let g : { let x : a } -> K(a) = fun m -> 1 in g) in f|},
              ": poly a -> { let x : a } -> Int",
            ),
            (
              "variables reordered by a module's alias",
              "g",
              {|module M = { type Swap(x, y) = (y, x); let f : Swap(a, b) -> (a, b) = fun (y, x) -> (x, y) } in let g = M.f in g|},
              ": M . Swap ( a , b ) -> ( a , b )",
            ),
            (
              "with a variable in it that has no name there",
              "g",
              {|let f : Int -> (poly a -> a -> a) = fun _ -> fun x -> let g(y : b) = x in let h = g in x in 1|},
              ": b -> a",
            ),
            (
              "of a recursive function, in its definition",
              "f",
              {|let f(x : a) : Int = let g = f in g@<a>(x) in 1|},
              ": a ' -> Int",
            ),
            (
              "in the definition of another function with that name",
              "id",
              {|let id : a -> a = fun x -> x in let g : a -> a = fun x -> let k = id in x in 1|},
              ": a ' -> a '",
            ),
          ],
          ~f=((msg, of_, src, expected)) =>
          check(string, msg, expected, shown(of_, src))
        );
        /* Error messages also choose names before hiding an implicit `poly`. */
        let joined = {|type S(a) = { let x : a } in type K(a) = Int in let g1 : S(a) -> Int = fun m -> 1 in let g2 : { let x : a } -> K(a) = fun m -> 1 in let h = if true then g1 else g2 in (h : Int)|};
        check(
          string,
          "in-scope aliases recovered at a join hide the outer poly in the inspector",
          ": S ( a ) -> K ( a ) inconsistent with expected type Int",
          shown("h", joined),
        );
        check(
          bool,
          "and in error messages",
          true,
          List.exists(
            ErrorPrint.all(statics(parse_exp(joined))),
            ~f=String.is_suffix(_, ~suffix="inconsistent type S(a) -> K(a)"),
          ),
        );
        /* Copy/read-back keeps an outer implicit `poly` beside a nameless
           variable that appears only inside a signature. */
        let nameless_in_sig = {|module M : { let p : { let item : c } -> c -> Int } = { let p = fun x -> fun _ -> let f = fun (y : a) -> x in let g = f in 1 } in M|};
        let f_info = find_exp_info(nameless_in_sig, ~f=is_var("f"));
        let copied =
          TypToSegment.typ_to_segment(
            ~settings=
              ProjectorInfo.seg_settings(
                ~inline=true,
                ~show_implicit_quantifiers=false,
              ),
            ~ctx=f_info.typ_ctx,
            f_info.syn_ty,
          )
          |> Printer.of_segment(~holes="?");
        check(
          string,
          "keeps poly beside nameless variable inside a signature",
          "poly a -> a -> { let item:c }",
          copied,
        );
        /* The context panel, of `id` where the program names it */
        let panel = src => {
          let ctx = find_exp_info(src, ~f=is_var("id")).ctx;
          let ids =
            /* Without the builtins, which are the outermost. */
            List.take(
              ctx.entries,
              List.length(ctx.entries)
              - List.length(Builtins.ctx_init(Some(Int)).entries),
            )
            |> List.filter(~f=(entry: Language.Ctx.entry) =>
                 switch (entry) {
                 | VarEntry({ name, _ }) =>
                   String.equal(TyVar.written(name), "id")
                 | TVarEntry(_) => true
                 | ConstructorEntry(_)
                 | TheoremEntry(_)
                 | LivelitEntry(_) => false
                 }
               );
          Web.ContextInspector.ctx_view(
            ~globals=mk_globals(~show_implicit_quantifiers=false, ()),
            Language.Ctx.of_entries(~use_mode=ctx.use_mode, ids),
          )
          |> H.unsafe_convert_exn
          |> words;
        };
        List.iter(
          [
            (
              {|let id : a -> a = fun x -> x in type a = Int in id|},
              "id : a ' -> a ' type a = Int",
            ),
            (
              {|let id = fun (x : a) -> id@<a>(x) in 1|},
              "id : a ' -> a :: Type",
            ),
            ({|let id : a -> a = fun x -> x in id|}, "id : a -> a"),
          ],
          ~f=((src, expected)) =>
          check(string, "context panel: " ++ src, expected, panel(src))
        );
      },
    ),
    test_case(
      "names are given where the types are shown, and not under one's poly",
      `Quick,
      () => {
        let shown = (~show_implicit_quantifiers, src, f) =>
          words(
            inspect_exp(~show_implicit_quantifiers, find_exp_info(src, ~f)),
          )
          |> text_without_tag_ids;
        check(
          string,
          "a dimmed poly among other types",
          "Elements have inconsistent types: a , a ~ , poly a -> a -> ( a , a ~ )",
          shown(
            ~show_implicit_quantifiers=true,
            "let mk = typfun u -> (let h : a -> (a, u) = ? in h) in let f : a -> Int = fun x -> let p = mk@<a> in let g : poly a -> a -> Int = fun y -> let _ = [y, x, p] in 1 in 1 in f",
            info =>
            Poly.equal(info.cls, Cls.Exp(ListLit))
          ),
        );
        check(
          string,
          "a constructor as declared, beside the expected type",
          ": a ' -> Option ( a ' ) consistent with expected type ( a ~ -> Option ( ? ) )",
          shown(
            ~show_implicit_quantifiers=false,
            "let f : ((a -> Option(?)) -> Int) -> a -> Int = fun k -> fun x -> type a = Bool in k(Some) in f",
            info =>
            Poly.equal(info.cls, Cls.Exp(Constructor))
          ),
        );
        check(
          string,
          "a type that is consistent with the expected one",
          ": ( a '' , Int ) consistent with expected type ( a' , ? )",
          shown(
            ~show_implicit_quantifiers=false,
            "let f : (a, Int) = ? in typfun a -> let g : (a', ?) = f in g",
            is_var("f"),
          ),
        );
      },
    ),
    test_case(
      "a message on type arguments is one line, and keeps what is said of labels",
      `Quick,
      () => {
        /* Of the uses in the program: a lifted value has a copy that no cursor
           is on, and which of the two comes first is chance. */
        let message = (~show_type_colon=?, src, f) => {
          let e = parse_exp(src);
          let written = ref(Id.Set.empty);
          let _ =
            Exp.map_term(
              ~f_exp=
                (continue, e) => {
                  written := Id.Set.add(written^, Exp.rep_id(e));
                  continue(e);
                },
              e,
            );
          inspect_exp(
            ~show_implicit_quantifiers=false,
            ~show_type_colon?,
            List.find_exn(exp_infos_of_map(statics(e)), ~f=info =>
              Id.Set.mem(written^, Info.id_of(InfoExp(info))) && f(info)
            ),
          );
        };
        /* The `div`s in the pieces of a line, each of which would break it. */
        let rec blocks = (~inside, node: H.t): int =>
          switch (node) {
          | Text(_)
          | Widget => 0
          | Element({ tag_name, children, _ }) =>
            (inside && String.equal(tag_name, "div") ? 1 : 0)
            + List.sum(
                (module Int),
                children,
                ~f=blocks(~inside=inside || String.equal(tag_name, "span")),
              )
          };
        let id = "let id : a -> a = fun x -> x in ";
        List.iter(
          [
            (
              id ++ "id(1)",
              is_var("id"),
              ": a -> a ; needs a type argument, e.g. id@<Int>",
            ),
            (
              "let swap : (a, b) -> (b, a) = fun (x, y) -> (y, x) in swap((1, 2))",
              is_var("swap"),
              ": ( a , b ) -> ( b , a ) ; needs type arguments, e.g. swap@<Int, Int>",
            ),
            (
              "let id : poly a -> a -> a = fun x -> x in id(1)",
              is_var("id"),
              ": poly a -> a -> a ; needs a type argument, e.g. id@<Int>",
            ),
            (
              id ++ "type a = Int in id(1)",
              is_var("id"),
              ": a ' -> a ' ; needs a type argument, e.g. id@<Int>",
            ),
            (
              "(typfun a -> fun (x : a) -> x)(1)",
              (info: Info.exp) =>
                switch (info.user_term.term) {
                | TypFun(_) => true
                /* only the function, as it is written */
                | _ => false
                },
              ": poly a -> a -> a ; needs a type argument, e.g. e@<Int>",
            ),
            (
              id ++ "let t : (f=Int -> Int, n=Int) = (id, 1) in t",
              is_var("id"),
              ": a -> a ; needs a type argument, e.g. id@<Int> for label f",
            ),
          ],
          ~f=((src, f, expected)) => {
            let node = message(src, f);
            check(string, src, expected, words(node));
            let note = H.select_first_exn(node, ~selector=".ci-note");
            switch (note) {
            | Element({ attributes, _ }) =>
              check(
                option(string),
                "the full suggestion on hover",
                Some(words(note)),
                List.Assoc.find(attributes, "title", ~equal=String.equal),
              )
            | Text(_)
            | Widget => fail("expected a suggestion")
            };
            check(
              int,
              "blocks in the line: " ++ src,
              0,
              blocks(~inside=false, node),
            );
          },
        );
        check(
          string,
          "a row of the problems sidebar",
          "id has type a -> a ; it needs a type argument, e.g. id@<Int> for label f",
          words(
            message(
              ~show_type_colon=false,
              id ++ "let t : (f=Int -> Int, n=Int) = (id, 1) in t",
              is_var("id"),
            ),
          ),
        );
        /* The variables of the two types are told apart. */
        check(
          string,
          "beside the type it is lifted to",
          ": a ' -> a ' ; needs a type argument, e.g. id@<a> lifted to ( f = a -> a ) after automatically added label f",
          words(
            message(
              id
              ++ "let g : a -> Int = fun x -> let t : (f=a -> a) = id in 1 in g",
              is_var("id"),
            ),
          ),
        );
        check(
          string,
          "beside the type it is lifted to, which binds a name of its own",
          ": a '' -> ? ; needs a type argument, e.g. k@<Int> lifted to ( f = Int -> ( poly a' -> a' ) ) after automatically added label f",
          words(
            message(
              "let k : a -> ? = ? in type a = Int in let t : (f=Int -> (poly a' -> a')) = k in t",
              is_var("k"),
            ),
          ),
        );
        let is_lifted = (info: Info.exp) =>
          switch (info.label_inference) {
          | Some(SingletonLabelInference(_)) => true
          | Some(MultiLabelInference(_))
          | None => false
          };
        List.iter(
          [
            (
              id ++ "let t : (f=Int -> Int) = id in t",
              is_var("id"),
              ": a -> a ; needs a type argument, e.g. id@<Int> lifted to ( f = Int -> Int )",
            ),
            (
              "let g : (f=a -> a) = 1 in g",
              is_lifted,
              ": Int inconsistent with expected type a -> a lifted to ( f = a -> a )",
            ),
            (
              "let y : (f=(Int, Int)) = (1, true) in y",
              is_lifted,
              ": ( Int , Bool ) inconsistent with expected type ( Int , Int ) lifted to ( f = ( Int , Int ) )",
            ),
            (
              "let p : (Int, Int, Int) = ? in let y : (f=(Int, Int)) = p in y",
              is_lifted,
              "Expecting a tuple of 2 elements but got 3 elements lifted to ( f = ( Int , Int ) )",
            ),
          ],
          ~f=((src, f, expected)) =>
          check(
            string,
            "a value lifted into a tuple: " ++ src,
            expected ++ " after automatically added label f",
            words(message(src, f)),
          )
        );
      },
    ),
    test_case(
      "each copy of an implicit poly in a type is dimmed (2955/F13)",
      `Quick,
      () => {
        let node =
          inspect_exp(
            ~show_implicit_quantifiers=true,
            find_exp_info(
              {|let id : a -> a = fun x -> x in let p = (id, id) in p|},
              ~f=is_var("p"),
            ),
          );
        check(
          list(string),
          "both dimmed",
          ["poly a ->", "poly a ->"],
          implicit_quantifier_texts(node),
        );
      },
    ),
    test_case(
      "the poly of an unannotated function is dimmed inside a type (2955/F13)",
      `Quick,
      () => {
        let node = show_implicit_quantifiers =>
          inspect_exp(
            ~show_implicit_quantifiers,
            find_exp_info(
              {|let id = fun (x : a) -> x in let p = (id, 1) in p|},
              ~f=is_var("p"),
            ),
          );
        check(
          list(string),
          "on",
          ["poly a ->"],
          implicit_quantifier_texts(node(true)),
        );
        /* With the setting off it is shown as any other `poly` is. */
        check(
          list(string),
          "off",
          [],
          implicit_quantifier_texts(node(false)),
        );
        check(
          bool,
          "off, as text",
          true,
          String.is_substring(
            H.inner_text(node(false)),
            ~substring="poly a",
          ),
        );
      },
    ),
    test_case(
      "a value cut to a width has its typfun only with the setting on (2955/F13)",
      `Quick,
      () => {
        let value = eval_value({|let l : [poly a -> [a]] = [[]] in l|});
        let shown = (utility: ProjectorBase.utility) =>
          ProbeUtil.abbreviated_seg_of(utility, 80, value)
          |> fst
          |> utility.seg_to_string;
        check(string, "off", "[[]]", shown(ProjectorInfo.utility_hidden));
        check(
          string,
          "on",
          "[typfun a -> []]",
          shown(ProjectorInfo.utility_shown),
        );
      },
    ),
    test_case(
      "ProbeText strips implicit typfuns and keeps explicit ones",
      `Quick,
      () => {
        let implicit_str =
          probe_text_value({|let id : a -> a = fun x -> x in ^^probe(id)|});
        check(
          bool,
          "implicit typfun stripped",
          false,
          String.is_substring(implicit_str, ~substring="typfun"),
        );
        check(
          bool,
          "implicit body preserved",
          true,
          String.is_substring(implicit_str, ~substring="fun x -> x"),
        );

        let tuple_str =
          probe_text_value(
            {|let id : a -> a = fun x -> x in ^^probe((id, 1))|},
          );
        check(
          bool,
          "nested implicit typfun stripped",
          false,
          String.is_substring(tuple_str, ~substring="typfun"),
        );

        let explicit_str =
          probe_text_value(
            {|let id = typfun a -> fun (x : a) -> x in ^^probe(id)|},
          );
        check(
          bool,
          "explicit typfun kept",
          true,
          String.is_substring(explicit_str, ~substring="typfun a ->"),
        );
      },
    ),
    test_case(
      "ProjectorInfo.utility_hidden strips implicit typfuns vs utility_shown",
      `Quick,
      () => {
        let implicit_val = eval_value({|let id : a -> a = fun x -> x in id|});
        let hidden =
          render_with_utility(ProjectorInfo.utility_hidden, implicit_val);
        let shown =
          render_with_utility(ProjectorInfo.utility_shown, implicit_val);
        check(
          bool,
          "utility_hidden strips implicit typfun",
          false,
          String.is_substring(hidden, ~substring="typfun"),
        );
        check(
          bool,
          "utility_shown keeps implicit typfun",
          true,
          String.is_substring(shown, ~substring="typfun a ->"),
        );

        let explicit_val =
          eval_value({|let id = typfun a -> fun (x : a) -> x in id|});
        check(
          bool,
          "utility_hidden keeps explicit typfun",
          true,
          String.is_substring(
            render_with_utility(ProjectorInfo.utility_hidden, explicit_val),
            ~substring="typfun a ->",
          ),
        );

        /* mk_info selects utility_hidden vs utility_shown via the flag. */
        let dummy_proj: Piece.projector = {
          id: Id.mk(),
          kind: Probe,
          model: "",
          syntax:
            Secondary({
              id: Id.invalid,
              content: Whitespace(""),
            }),
        };
        let mk = show_implicit_quantifiers =>
          ProjectorInfo.mk_info(
            ~show_implicit_quantifiers,
            dummy_proj,
            ~sample_focus=Sample.Focus.init,
            ~statics=Id.Map.empty,
            ~dynamics=Id.Map.empty,
            ~elaborated=None,
          ).
            utility;
        check(
          bool,
          "mk_info(false) strips implicit typfun",
          false,
          String.is_substring(
            render_with_utility(mk(false), implicit_val),
            ~substring="typfun",
          ),
        );
        check(
          bool,
          "mk_info(true) keeps implicit typfun",
          true,
          String.is_substring(
            render_with_utility(mk(true), implicit_val),
            ~substring="typfun a ->",
          ),
        );
      },
    ),
    test_case(
      "CachedSyntax.calculate refreshes shapes when ~show_implicit_quantifiers toggles",
      `Quick,
      () => {
        /* With 6 implicit type parameters, `fun (a1, b1, c1, d1, e1, f1) -> (a1, b1)`
           fits in one 80-column drawer row when the implicit `typfun` is hidden,
           but wraps onto multiple rows when `typfun alpha, beta, ... ->` is shown. */
        let src = {|let f : (alpha, beta, gamma, delta, epsilon, zeta) -> (alpha, beta) = fun (a1, b1, c1, d1, e1, f1) -> (a1, b1) in f|};
        let z0 =
          switch (Parser.to_zipper(~root=Exp, src)) {
          | Some(z) => z
          | None => fail("failed to parse test program")
          };
        let MakeTerm.{ term, _ } = MakeTerm.from_zip_for_sem(z0, ~root=Exp);
        let (info_map, elaborated) =
          Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
        /* Attach a drawer-mode Probe refractor on the final `f` reference. */
        let probe_id =
          switch (List.filter(exp_infos_of_map(info_map), ~f=is_var("f"))) {
          | [info] => Exp.rep_id(info.user_term)
          | infos =>
            failf("expected one `f` reference, found %d", List.length(infos))
          };
        let drawer_model =
          ProbeProj.sexp_of_probe_model({
            active_renderer: None,
            drawer_mode: true,
            auto_rich: false,
            rich_off: false,
          })
          |> Sexplib.Sexp.to_string;
        let entry = Refractors.mk_entry(~model=drawer_model, Probe);
        let z: Zipper.t = {
          ...z0,
          refractors: {
            ...z0.refractors,
            manuals: [(probe_id, entry)],
          },
        };
        let targets =
          Id.Map.singleton(
            probe_id,
            Sample.{ refs: Statics.Map.refs_in(info_map, probe_id) },
          );
        let (_, eval_state) =
          Evaluator.evaluate(
            ~eval_info=EvalInfo.of_targets(targets),
            ~env=Builtins.env_init,
            elaborated,
          );
        let dyn_map = EvaluatorState.get_probes(eval_state);

        let s_off =
          CachedSyntax.mk(
            ~show_implicit_quantifiers=false,
            ~info_map,
            ~dyn_map,
            z,
          );
        check(
          bool,
          "initial flag is false",
          false,
          s_off.shape_show_implicit_quantifiers,
        );
        let rows_off =
          Option.value_exn(
            Id.Map.find(s_off.refractor_rows, probe_id),
            ~message="expected drawer refractor rows when hidden",
          );
        check(
          int,
          "hidden implicit typfun fits on 1 drawer row",
          1,
          rows_off,
        );

        /* Same setting and identical inputs: calculate reuses cached value. */
        let s_same =
          CachedSyntax.calculate(
            ~show_implicit_quantifiers=false,
            z,
            info_map,
            dyn_map,
            s_off,
          );
        check(
          bool,
          "unchanged setting hits cache",
          true,
          phys_equal(s_same, s_off),
        );

        /* Toggling to true refreshes shapes with the exact same z/info_map/dyn_map. */
        let s_on =
          CachedSyntax.calculate(
            ~show_implicit_quantifiers=true,
            z,
            info_map,
            dyn_map,
            s_off,
          );
        check(
          bool,
          "toggled flag is true",
          true,
          s_on.shape_show_implicit_quantifiers,
        );
        let rows_on =
          Option.value_exn(
            Id.Map.find(s_on.refractor_rows, probe_id),
            ~message="expected drawer refractor rows when shown",
          );
        check(
          bool,
          "shown implicit typfun expands drawer rows",
          true,
          rows_on > rows_off,
        );
        check(
          bool,
          "measured total_rows increases after refresh",
          true,
          Measured.total_rows(s_on.measured)
          > Measured.total_rows(s_off.measured),
        );

        /* Toggling back to false shrinks shapes back to the hidden size. */
        let s_back =
          CachedSyntax.calculate(
            ~show_implicit_quantifiers=false,
            z,
            info_map,
            dyn_map,
            s_on,
          );
        check(
          bool,
          "toggled back flag is false",
          false,
          s_back.shape_show_implicit_quantifiers,
        );
        check(
          option(int),
          "drawer rows shrink back",
          Some(rows_off),
          Id.Map.find(s_back.refractor_rows, probe_id),
        );
        check(
          int,
          "measured total_rows matches hidden state",
          Measured.total_rows(s_off.measured),
          Measured.total_rows(s_back.measured),
        );
      },
    ),
    test_case(
      "a function keeps its name in the result without its inserted typfun",
      `Quick,
      () => {
        let result = (~show_implicit_quantifiers, code) =>
          H.inner_text(render_eval_result(~show_implicit_quantifiers, code));
        List.iter(
          [
            {|let f : a -> a = fun x -> x in f|},
            {|let f(x : a) = x in f|},
            {|let f : poly a -> a -> a = fun x -> x in f|},
            {|let f : a -> a = fun x -> f@<a>(x) in f|},
          ],
          ~f=code =>
          List.iter([false, true], ~f=show_implicit_quantifiers =>
            check(
              bool,
              code,
              true,
              String.is_substring(
                result(~show_implicit_quantifiers, code),
                ~substring="<f",
              ),
            )
          )
        );
      },
    ),
    test_case(
      "a recursive function applied to a type has no + in its name", `Quick, () =>
      List.iter(
        [
          ("f", "f"),
          ("f+", "f"),
          ("f+@<Int>", "f@<Int>"),
          ("f+@<Int>@<+ A + B>", "f@<Int>@<+ A + B>"),
          ("f@<+ A + B>", "f@<+ A + B>"),
        ],
        ~f=((name, shown)) =>
        check(string, name, shown, ExpToSegment.without_fixpoint_mark(name))
      )
    ),
    test_case(
      "EvalResult hides inserted type instantiations and typfuns when off, dims when on",
      `Quick,
      () => {
        /* Stuck branches keep inserted `Some@<Int>` and `None@<Int>` in the
           evaluation result even with default `show_fn_bodies = false`. */
        let branch_src = {|let x : Option(Int) = if ? then Some(1) else None in x|};
        let off =
          render_eval_result(~show_implicit_quantifiers=false, branch_src);
        check(
          bool,
          "setting off hides @<Int> in result",
          false,
          String.is_substring(H.inner_text(off), ~substring="@<"),
        );
        check(
          list(string),
          "setting off has no dimmed spans",
          [],
          implicit_quantifier_texts(off),
        );
        let on =
          render_eval_result(~show_implicit_quantifiers=true, branch_src);
        check(
          list(string),
          "setting on dims both inserted @<Int> instantiations",
          ["@< Int >", "@< Int >"],
          implicit_quantifier_texts(on),
        );

        /* Function body with inserted `Some@<Int>` when `show_fn_bodies = true`. */
        let fn_src = {|let f : Int -> Option(Int) = fun x -> Some(x) in f|};
        let fn_off =
          render_eval_result(
            ~show_fn_bodies=true,
            ~show_implicit_quantifiers=false,
            fn_src,
          );
        check(
          bool,
          "fn result hides inserted @<Int> when off",
          false,
          String.is_substring(H.inner_text(fn_off), ~substring="@<"),
        );
        let fn_on =
          render_eval_result(
            ~show_fn_bodies=true,
            ~show_implicit_quantifiers=true,
            fn_src,
          );
        check(
          list(string),
          "fn result dims inserted @<Int> when on",
          ["@< Int >"],
          implicit_quantifier_texts(fn_on),
        );

        /* Implicit `typfun` in result is hidden when off, dimmed when on. */
        let id_src = {|let id : a -> a = fun x -> x in id|};
        let id_off =
          render_eval_result(
            ~show_fn_bodies=true,
            ~show_implicit_quantifiers=false,
            id_src,
          );
        check(
          bool,
          "result hides implicit typfun when off",
          false,
          String.is_substring(H.inner_text(id_off), ~substring="typfun"),
        );
        let id_on =
          render_eval_result(
            ~show_fn_bodies=true,
            ~show_implicit_quantifiers=true,
            id_src,
          );
        check(
          list(string),
          "result dims implicit typfun when on",
          ["typfun a ->"],
          implicit_quantifier_texts(id_on),
        );

        /* Explicit `Some@<Int>` is never hidden or dimmed; only inserted
           `None@<Int>` is. */
        let mixed_src = {|let x : Option(Int) = if ? then Some@<Int>(1) else None in x|};
        let mixed_off =
          render_eval_result(~show_implicit_quantifiers=false, mixed_src);
        check(
          bool,
          "explicit @<Int> stays visible when off",
          true,
          String.is_substring(
            H.inner_text(mixed_off),
            ~substring="@< Int >",
          ),
        );
        let mixed_on =
          render_eval_result(~show_implicit_quantifiers=true, mixed_src);
        check(
          list(string),
          "only inserted @<Int> is dimmed when on",
          ["@< Int >"],
          implicit_quantifier_texts(mixed_on),
        );

        /* What is inside of one is dimmed with it, and not once more. */
        let nested_on =
          render_eval_result(
            ~show_implicit_quantifiers=true,
            {|let x : Option([Int]) = if ? then Some([1]) else None in x|},
          );
        check(
          list(string),
          "setting on dims each of the inserted @<...> once",
          ["@< [ Int ] >", "@< [ Int ] >"],
          implicit_quantifier_texts(nested_on),
        );

        /* Evaluated constructor `Some(1)` is not dimmed after specialization. */
        let specialized_on =
          render_eval_result(
            ~show_implicit_quantifiers=true,
            {|let x : Option(Int) = Some(1) in x|},
          );
        check(
          list(string),
          "specialized constructor has no dimmed spans",
          [],
          implicit_quantifier_texts(specialized_on),
        );
      },
    ),
    test_case(
      "a folded function has its definition's name, with the setting off and on",
      `Quick,
      () => {
        let define = def => "let id : a -> a = " ++ def ++ " in id";
        List.iter(
          [
            define("fun x -> x"),
            define("(fun x -> x)"),
            "let id = fun (x : a) -> x in id",
            "let id : poly a -> a -> a = typfun a -> fun x -> x in id",
            define("fun x -> id@<a>(x)"),
            "let id : poly a -> a -> a = typfun a -> fun x -> id@<a>(x) in id",
          ],
          ~f=src =>
          List.iter([false, true], ~f=show_implicit_quantifiers =>
            check(
              string,
              src,
              "<id>",
              H.inner_text(
                render_eval_result(~show_implicit_quantifiers, src),
              )
              |> String.filter(~f=Char.is_print)
              |> String.strip
              |> String.prefix(_, 4),
            )
          )
        );
        check(
          bool,
          "in the stepper",
          true,
          String.is_substring(
            H.inner_text(
              render_stepper(
                ~show_implicit_quantifiers=false,
                define("fun x -> x"),
              ),
            ),
            ~substring="<id>",
          ),
        );
      },
    ),
    test_case(
      "the pull request's examples in the stepper",
      `Quick,
      () => {
        let design_off =
          render_stepper(~show_implicit_quantifiers=false, design);
        check(
          list(string),
          "stepper, off",
          [],
          implicit_quantifier_texts(design_off),
        );
        check(
          bool,
          "stepper shows no typfun, off",
          false,
          String.is_substring(H.inner_text(design_off), ~substring="typfun"),
        );
        check(
          list(string),
          "stepper, on",
          [
            "typfun a ->",
            "typfun a , b ->",
            "typfun a , b ->",
            "typfun a ->",
          ],
          implicit_quantifier_texts(
            render_stepper(~show_implicit_quantifiers=true, design),
          ),
        );
      },
    ),
    test_case(
      "the pull request's examples as results and in the inspector",
      `Slow,
      () => {
        check(
          list(string),
          "stepper on map, off",
          [],
          implicit_quantifier_texts(
            render_stepper(~show_implicit_quantifiers=false, map),
          ),
        );
        /* A bare `map` and the one in the recursive `map@<a, b>` */
        let map_itself = {|let map : (a -> b, [a]) -> [b] = fun (f, xs) ->
case xs | [] => [] | x :: t => f(x) :: map@<a, b>(f, t) end in map|};
        let maps = List.filter(exp_infos(map_itself), ~f=is_var("map"));
        /* H.inner_text puts spaces between tokens */
        let unspaced = String.filter(~f=c => !Char.equal(c, ' '));
        List.iter(
          [false, true],
          ~f=show_implicit_quantifiers => {
            let result = src =>
              H.inner_text(
                render_eval_result(~show_implicit_quantifiers, src),
              );
            let shows = (src, substring) =>
              check(
                bool,
                substring,
                true,
                String.is_substring(
                  unspaced(result(src)),
                  ~substring=unspaced(substring),
                ),
              );
            shows(design, {|(1, (true, 1), 1, "s")|});
            shows(map, {|["1", "2", "3"]|});
            check(
              list(list(string)),
              "inspector on map",
              show_implicit_quantifiers
                ? [["poly a, b ->"], ["poly a, b ->"]] : [[], []],
              maps
              |> List.map(~f=info =>
                   implicit_quantifier_texts(
                     inspect_exp(~show_implicit_quantifiers, info),
                   )
                 )
              |> List.sort(~compare=List.compare(String.compare)),
            );
          },
        );
      },
    ),
    test_case(
      "StepperView hides inserted type instantiations and typfuns when off, dims when on",
      `Quick,
      () => {
        let ctor_src = {|let x : Option(Int) = Some(1) in x|};
        let off = render_stepper(~show_implicit_quantifiers=false, ctor_src);
        check(
          bool,
          "stepper hides inserted @<Int> when off",
          false,
          String.is_substring(H.inner_text(off), ~substring="@<"),
        );
        check(
          list(string),
          "stepper has no dimmed spans when off",
          [],
          implicit_quantifier_texts(off),
        );
        let on = render_stepper(~show_implicit_quantifiers=true, ctor_src);
        check(
          list(string),
          "stepper dims inserted @<Int> when on",
          ["@< Int >"],
          implicit_quantifier_texts(on),
        );

        /* Hidden implicit TypAp step is auto-stepped when off, explicit when on. */
        let st = cached_statics_of(ctor_src);
        let off_settings = CoreSettings.on;
        let on_settings = {
          ...CoreSettings.on,
          show_implicit_quantifiers: true,
        };
        let is_auto =
          fun
          | EvaluatorStep.AutoStep(_) => true
          | AvailableSteps(_) => false;
        check(
          bool,
          "implicit TypAp auto-steps when setting off",
          true,
          is_auto(
            EvaluatorStep.get_status(
              ~settings=off_settings,
              st.elaborated,
              Builtins.env_init,
            ),
          ),
        );
        check(
          bool,
          "implicit TypAp is an explicit step when setting on",
          false,
          is_auto(
            EvaluatorStep.get_status(
              ~settings=on_settings,
              st.elaborated,
              Builtins.env_init,
            ),
          ),
        );

        /* Explicit `@<Int>` stays visible and undimmed in the stepper while
           implicit `typfun` is hidden when off and dimmed when on. */
        let id_src = {|let id : a -> a = fun x -> x in id@<Int>(1)|};
        let id_off = render_stepper(~show_implicit_quantifiers=false, id_src);
        check(
          bool,
          "stepper hides implicit typfun when off",
          false,
          String.is_substring(H.inner_text(id_off), ~substring="typfun"),
        );
        check(
          bool,
          "stepper keeps explicit @<Int> when off",
          true,
          String.is_substring(H.inner_text(id_off), ~substring="@< Int >"),
        );
        let id_on = render_stepper(~show_implicit_quantifiers=true, id_src);
        check(
          list(string),
          "stepper dims implicit typfun (and not explicit @<Int>) when on",
          ["typfun a ->"],
          implicit_quantifier_texts(id_on),
        );

        /* Taking a LetBind step preserves the implicit id on `typfun a ->`. */
        let id_ret =
          cached_statics_of({|let id : a -> a = fun x -> x in id|});
        let on_fn_settings = {
          ...on_settings,
          evaluation: {
            ...on_settings.evaluation,
            show_fn_bodies: true,
          },
        };
        let rec step_to_value = (fuel, exp) =>
          if (fuel <= 0) {
            fail("stepper did not finish");
          } else {
            switch (
              EvaluatorStep.get_status(
                ~settings=on_fn_settings,
                exp,
                Builtins.env_init,
              )
            ) {
            | AutoStep(step)
            | AvailableSteps([step, ..._]) =>
              step_to_value(
                fuel - 1,
                Option.value_exn(EvaluatorStep.take_step(step)),
              )
            | AvailableSteps([]) => exp
            };
          };
        let stepped = step_to_value(10, id_ret.elaborated);
        let stepped_node =
          Web.CodeViewable.view_segment(
            ~globals=
              mk_globals(
                ~show_fn_bodies=true,
                ~show_implicit_quantifiers=true,
                (),
              ),
            ExpToSegment.exp_to_segment(
              ~ctx=ExpToSegment.in_scope_everywhere,
              ~settings=
                ExpToSegment.Settings.of_core(~inline=true, on_fn_settings),
              stepped,
            ),
          )
          |> H.unsafe_convert_exn;
        check(
          list(string),
          "stepped implicit typfun stays dimmed",
          ["typfun a ->"],
          implicit_quantifier_texts(stepped_node),
        );
      },
    ),
    test_case(
      "Probes strip inserted type instantiations when off and dim them when on",
      `Quick,
      () => {
        let fn_val =
          eval_value({|let f : Int -> Option(Int) = fun x -> Some(x) in f|});
        let hidden =
          render_with_utility(ProjectorInfo.utility_hidden, fn_val);
        let shown = render_with_utility(ProjectorInfo.utility_shown, fn_val);
        check(
          bool,
          "utility_hidden strips inserted @<Int>",
          false,
          String.is_substring(hidden, ~substring="@<"),
        );
        check(
          bool,
          "utility_shown keeps inserted @<Int>",
          true,
          String.is_substring(shown, ~substring="@< Int >"),
        );
        let probe_str =
          probe_text_value(
            {|let f : Int -> Option(Int) = fun x -> Some(x) in ^^probe(f)|},
          );
        check(
          bool,
          "ProbeText strips inserted @<Int>",
          false,
          String.is_substring(probe_str, ~substring="@<"),
        );
        /* Rendered probe segment via ProjectorView.simple_code dims `@<Int>`. */
        let seg =
          ProjectorInfo.utility_shown.exp_to_seg(
            ~inline=true,
            fn_val |> DHExp.strip_ascriptions,
          );
        let probe_node =
          Web.ProjectorView.simple_code(Web.FontMetrics.init, Sort.Exp, seg)
          |> H.unsafe_convert_exn;
        check(
          list(string),
          "ProjectorView.simple_code dims inserted @<Int>",
          ["@< Int >"],
          implicit_quantifier_texts(probe_node),
        );
      },
    ),
    /* Keep the projector and statics fixed across the toggle. A cached
       linked view must follow the current quantifier setting. */
    test_case(
      "ProjectorView dims implicit poly in TypeProj when setting is on",
      `Quick,
      () => {
        let src = {|let id : a -> a = fun x -> x in ^^statics(id)|};
        let z =
          Parser.to_zipper(~root=Exp, src)
          |> Option.value_exn(~message="parse ^^statics(id)");
        let MakeTerm.{ term, _ } = MakeTerm.from_zip_for_sem(z, ~root=Exp);
        let (info_map, _) =
          Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
        let render_type_proj = (~show_implicit_quantifiers: bool) => {
          let syntax =
            CachedSyntax.mk(
              ~show_implicit_quantifiers,
              z,
              ~info_map,
              ~dyn_map=Dynamics.Map.empty,
            );
          let refractors = Id.Map.of_alist_exn(z.refractors.manuals);
          let data =
            Web.RefractorView.mk_data(
              ~refractors,
              ~syntax,
              ~indicated=None,
              ~statics=info_map,
              ~dynamics=Dynamics.Map.empty,
              ~sample_focus=Sample.Focus.init,
              ~editor_active=true,
              (),
            );
          let pd =
            switch (data) {
            | [pd] => pd
            | []
            | [_, _, ..._] => fail("expected exactly one TypeProj refractor")
            };
          let view =
            Web.ProjectorView.mk_view(
              _ => Ui_effect.Ignore,
              Ui_effect.Ignore,
              ~globals=mk_globals(~show_implicit_quantifiers, ()),
              pd,
              [pd.p.id],
            );
          Option.value_exn(view.offside, ~message="expected TypeProj offside")
          |> H.unsafe_convert_exn;
        };
        let off = render_type_proj(~show_implicit_quantifiers=false);
        check(
          bool,
          "TypeProj hides outermost implicit poly when setting off",
          false,
          String.is_substring(H.inner_text(off), ~substring="poly"),
        );
        check(
          list(string),
          "TypeProj has no dimmed spans when setting off",
          [],
          implicit_quantifier_texts(off),
        );
        let on = render_type_proj(~show_implicit_quantifiers=true);
        check(
          bool,
          "TypeProj shows implicit poly when setting on",
          true,
          String.is_substring(H.inner_text(on), ~substring="poly a ->"),
        );
        check(
          list(string),
          "TypeProj dims implicit poly when setting on",
          ["poly a ->"],
          implicit_quantifier_texts(on),
        );
      },
    ),
    /* Regression (2955/F7): ExpToSegment must keep the TypAp's original id
       (without mutating it to a derived implicit id) so every AvailableSteps
       id resolves in syntax.term_data and info_map, rendering .step-next and
       .step-taken decorations while Code.of_segment still dims implicit
       constructor `@<...>` tiles. */
    test_case(
      "Stepper resolves implicit constructor TypAp step ids and dims without mutating Tile.id (2955/F7)",
      `Quick,
      () => {
        let check_stepper_program =
            (~label: string, ~expected_dimmed: list(string), src: string) => {
          let (globals, ctx, stepper) =
            stepper_of(~show_implicit_quantifiers=true, src);
          let editor =
            stepper.root.editor |> Util.Calc.get_saved_exc(~print="editor");
          let steps =
            switch (stepper.root.step_kind) {
            | Web.StepperBase.MissingStep(m) =>
              switch (m.next_steps |> Util.Calc.get_saved_exc(~print="steps")) {
              | EvaluatorStep.AvailableSteps(steps) => steps
              | EvaluatorStep.AutoStep(_) =>
                failf("%s: expected AvailableSteps, got AutoStep", label)
              }
            | SingleStep(_)
            | InductionStep(_)
            | ForallStep(_)
            | AxiomStep(_)
            | AlgebriteStep(_) =>
              failf("%s: expected MissingStep at root", label)
            };
          check(
            int,
            label ++ ": AvailableSteps count",
            2,
            List.length(steps),
          );
          let step_ids = List.map(steps, ~f=EvaluatorStep.get_step_id);
          check(
            list(bool),
            label ++ ": every AvailableSteps id resolves in syntax.term_data",
            [true, true],
            List.map(step_ids, ~f=id =>
              Option.is_some(
                TermData.root_tile(id, editor.editor.syntax.term_data),
              )
            ),
          );
          check(
            list(bool),
            label ++ ": every AvailableSteps id is present in info_map",
            [true, true],
            List.map(step_ids, ~f=Id.Map.mem(editor.statics.info_map)),
          );
          let node = render_stepper_model(~globals, stepper);
          check(
            int,
            label ++ ": .step-next decoration count",
            2,
            List.length(H.select(node, ~selector=".step-next")),
          );
          check(
            list(string),
            label ++ ": dimmed implicit quantifier texts",
            expected_dimmed,
            implicit_quantifier_texts(node),
          );
          /* Stepping the constructor TypAp (step 0) renders .step-taken. */
          let updated =
            Web.StepperView.Update.update(
              ~settings=globals.settings,
              StepForward(0),
              stepper,
            );
          let stepped =
            Web.StepperView.Update.calculate(
              ~settings=Util.Calc.OldValue(globals.settings.core),
              ~ctx=Util.Calc.OldValue(ctx),
              Util.Calc.OldValue(
                stepper.cached_elab_subst
                |> Util.Calc.get_saved_exc(~print="elab"),
              ),
              updated.model,
            );
          let globals_with_history = {
            ...globals,
            settings: {
              ...globals.settings,
              core: {
                ...globals.settings.core,
                evaluation: {
                  ...globals.settings.core.evaluation,
                  stepper_history: true,
                },
              },
            },
          };
          let stepped_node =
            render_stepper_model(~globals=globals_with_history, stepped);
          check(
            int,
            label ++ ": .step-taken decoration count after StepForward(0)",
            1,
            List.length(H.select(stepped_node, ~selector=".step-taken")),
          );
        };
        check_stepper_program(
          ~label="implicit None",
          ~expected_dimmed=["@< Int >"],
          {|let x : Option(Int) = None in x|},
        );
        check_stepper_program(
          ~label="implicit Some(1)",
          ~expected_dimmed=["@< Int >"],
          {|let x : Option(Int) = Some(1) in x|},
        );
        check_stepper_program(
          ~label="explicit None@<Int>",
          ~expected_dimmed=[],
          {|let x : Option(Int) = None@<Int> in x|},
        );
        check_stepper_program(
          ~label="explicit Some@<Int>(1)",
          ~expected_dimmed=[],
          {|let x : Option(Int) = Some@<Int>(1) in x|},
        );
      },
    ),
    /* Regression (2955/F7): StepperEditor.View.deco must preserve original
       step indices when filtering out ids missing from syntax.term_data, so
       clicking a sibling .step-next tile dispatches its true index. */
    test_case(
      "A primary click steps immediately outside proofs and keeps the step index (2043, 2955/F7)",
      `Quick,
      () => {
        let (_, _, stepper) =
          stepper_of(
            ~show_implicit_quantifiers=true,
            {|let x : Option(Int) = None@<Int> in x|},
          );
        let editor =
          stepper.root.editor |> Util.Calc.get_saved_exc(~print="editor");
        let real_step_id =
          switch (stepper.root.step_kind) {
          | Web.StepperBase.MissingStep(m) =>
            switch (m.next_steps |> Util.Calc.get_saved_exc(~print="steps")) {
            | EvaluatorStep.AvailableSteps([_, second, ..._]) =>
              EvaluatorStep.get_step_id(second)
            | EvaluatorStep.AvailableSteps([] | [_])
            | EvaluatorStep.AutoStep(_) =>
              fail("expected at least two AvailableSteps")
            }
          | SingleStep(_)
          | InductionStep(_)
          | ForallStep(_)
          | AxiomStep(_)
          | AlgebriteStep(_) => fail("expected MissingStep")
          };
        /* Click the only visible tile. Its index must still be 1. */
        let ids = [Id.mk(), real_step_id];
        let clicked = (~proof, ~selected, ~button=0, ~refl=false, ()) => {
          let globals =
            mk_globals(
              ~enable_proof=proof,
              ~show_implicit_quantifiers=true,
              (),
            );
          let events = ref([]);
          let record = ev =>
            Ui_effect.of_sync_fun(() => events := [ev, ...events^], ());
          let root =
            Web.StepperEditor.View.view(
              ~globals,
              ~selected=true,
              ~selected_id=selected ? Some(real_step_id) : None,
              ~inject=action => record(`Edit(action)),
              ~signal=event => record(`Signal(event)),
              Web.StepperEditor.Model.{
                editor,
                taken_steps: [],
                next_steps: refl ? [] : ids,
                refls: refl ? ids : [],
              },
            )
            |> H.unsafe_convert_exn;
          let nodes =
            H.select(root, ~selector=refl ? ".step-refl" : ".step-next");
          check(int, "one visible tile", 1, List.length(nodes));
          let clickable =
            find_with_handler("onmousedown", List.hd_exn(nodes))
            |> Option.value_exn(~message="expected onmousedown handler");
          H.trigger(
            clickable,
            ~event_name="onmousedown",
            ~extra_fields=[
              ("button", Js_of_ocaml.Js.Unsafe.inject(button)),
            ],
          );
          events^;
        };
        open Web.StepperEditor.View;
        open Poly;
        let syntax = editor.editor.syntax;
        let range =
          TermData.extreme_measures(
            real_step_id,
            syntax.term_data,
            syntax.measured,
          )
          |> Option.value_exn(~message="missing step range");
        check(bool, "the step spans text", true, fst(range) != snd(range));
        let select = [
          `Edit(Web.CodeSelectable.Update.Select(PointToPoint(range))),
        ];
        let step = [`Signal(TakeStep(1))];
        let ordinary = clicked(~proof=false);
        let proof = clicked(~proof=true);
        let presses = [
          ("ordinary", ordinary(~selected=false, ()), step),
          ("ordinary selected", ordinary(~selected=true, ()), step),
          ("middle", ordinary(~selected=false, ~button=1, ()), []),
          ("right", ordinary(~selected=false, ~button=2, ()), []),
          ("proof", proof(~selected=false, ()), select),
          ("proof selected", proof(~selected=true, ()), step),
          ("reflexivity", proof(~selected=false, ~refl=true, ()), select),
          (
            "reflexivity selected (2955/F13)",
            proof(~selected=true, ~refl=true, ()),
            [`Signal(Refl(1))],
          ),
        ];
        check(
          list(string),
          "presses that sent the wrong action",
          [],
          List.filter_map(presses, ~f=((name, actual, expected)) =>
            actual == expected ? None : Some(name)
          ),
        );
      },
    ),
  ],
);
