/* Display and probe tests for implicit quantification (#1270):
   - CursorInspector shows outermost implicit `poly` when comparing types
     (including `Ana(InternallyInconsistent(_))`) even when the
     "Implicit quantifiers" setting is off.
   - ProbeText.format_value and ProjectorInfo.utility_hidden strip implicit
     `typfun`s (while utility_shown keeps them).
   - CachedSyntax.calculate refreshes shapes when ~show_implicit_quantifiers
     toggles. */

open Alcotest;
open Haz3lcore;
open Language;
open Test_Statics_Prelude;
module H = Virtual_dom_test_helpers.Node_helpers;

let mk_globals = (~show_implicit_quantifiers: bool): Web.Globals.t => {
  let settings = Web.Settings.Model.init;
  Web.Globals.Model.init(
    ~settings={
      ...settings,
      core: {
        ...settings.core,
        show_implicit_quantifiers,
      },
    },
    (),
  );
};

let inspect_exp =
    (~show_implicit_quantifiers: bool, ~message=?, info: Info.exp): H.t => {
  let globals = mk_globals(~show_implicit_quantifiers);
  let msg = Option.value(message, ~default=info.message);
  Web.CursorInspector.exp_view(~globals, info.cls, msg, info)
  |> H.unsafe_convert_exn;
};

let rec implicit_quantifier_texts = (node: H.t): list(string) =>
  switch (node) {
  | Text(_)
  | Widget => []
  | Element({children, _}) =>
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
  let MakeTerm.{term, _} = MakeTerm.from_zip_for_sem(z, ~root=Exp);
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
        ~data=Sample.{refs: Statics.Map.refs_in(info_map, id)},
      )
    );
  let (_, state) =
    Evaluator.evaluate(
      ~eval_info=EvalInfo.of_targets(targets),
      ~env=Builtins.env_init,
      elaborated,
    );
  let probe_map = EvaluatorState.get_probes(state);
  let rendered = ProbeText.of_zipper(~probe_map, z);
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
  u.term_to_seg(~inline=true, Exp(value |> DHExp.strip_ascriptions))
  |> u.seg_to_string;

let tests = (
  "ImplicitQuantification.Display",
  [
    test_case(
      "inspector shows implicit poly in Ana(InternallyInconsistent) with setting off",
      `Quick,
      () => {
        /* `id` has implicit `poly a -> a -> a` and `fun (x : ?) -> x` has
           `? -> ?`, which have no meet, while `[?]` expects elements
           consistent with `?`. Even with the setting off, the
           `Ana(InternallyInconsistent _)` arm must show `poly a ->` so the
           user can see why the types conflict. */
        let src = {|let id : a -> a = fun x -> x in let xs : [?] = [id, fun (x : ?) -> x] in xs|};
        let list_info =
          find_exp_info(src, ~f=info =>
            Poly.equal(info.cls, Cls.Exp(ListLit))
          );
        let id_ty = find_exp_info(src, ~f=is_var("id")).elab_syn_ty;
        let fn_exp = parse_exp({|fun (x : ?) -> x|});
        let fn_ty =
          Option.value_exn(type_of(~static_map=statics(fn_exp), fn_exp));
        let message =
          Message.Exp(
            Common(
              Ana(
                InternallyInconsistent({
                  ana: list_info.ana,
                  nomeet: [id_ty, fn_ty],
                }),
              ),
            ),
          );
        let node =
          inspect_exp(~show_implicit_quantifiers=false, ~message, list_info);
        check(
          list(string),
          "shows dimmed implicit quantifier",
          ["poly a ->"],
          implicit_quantifier_texts(node),
        );
        check(
          bool,
          "rendered text mentions poly a ->",
          true,
          String.is_substring(H.inner_text(node), ~substring="poly a ->"),
        );
      },
    ),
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
        let MakeTerm.{term, _} = MakeTerm.from_zip_for_sem(z0, ~root=Exp);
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
            ...ProbeProj.init_probe_model,
            drawer_mode: true,
          })
          |> Sexplib.Sexp.to_string;
        let entry: Refractors.entry = {
          kind: Probe,
          model: drawer_model,
        };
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
            Sample.{refs: Statics.Map.refs_in(info_map, probe_id)},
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
  ],
);
