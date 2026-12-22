open Alcotest;
open Haz3lcore;
open Language;

/* The statics at a livelit projector's id describe the Projector node,
   and a text-loaded use adds a Parens layer; the model lookup has to see
   through both, or the livelit renders "No livelit found". The placeholder
   width comes from the livelit's own shape only when the lookup succeeds. */
let infos_of_projectors = (source: string) => {
  let z =
    PersistentZipper.parse_text(~source="livelit test", ~root=Exp, source)
    |> Option.value_exn;
  let statics =
    CachedStatics.init(
      ~settings=CoreSettings.on,
      ~is_dynamic_term=false,
      ~stitch=Fun.id,
      ~root=Exp,
      z,
    );
  let parsed = MakeTerm.from_zip_for_sem(z, ~root=Exp);
  List.map(
    parsed.projector_list,
    ~f=id => {
      let p = Id.Map.find_exn(parsed.projectors, id);
      let info =
        ProjectorInfo.mk_info(
          p,
          ~sample_focus=Sample.Focus.init,
          ~statics=statics.info_map,
          ~dynamics=Dynamics.Map.empty,
          ~elaborated=None,
        );
      (p, info);
    },
  );
};

let info_of_first_projector = (source: string) =>
  switch (infos_of_projectors(source)) {
  | [first, ..._] => first
  | [] => failwith("no projector found in: " ++ source)
  };

let width_of = ((p: Piece.projector, info)): int => {
  let (module P) = ProjectorInit.to_module(p.kind);
  P.placeholder(p.model, info).horizontal;
};

let placeholder_width = (source: string): int =>
  width_of(info_of_first_projector(source));

/* The width a livelit declares for itself, so the tests below do not
   hard-code it. */
let declared_width_at = (info: ProjectorBase.info, llname: string): int =>
  switch (info.statics) {
  | Some(InfoExp(exp)) =>
    switch (Ctx.lookup_livelit(exp.ctx, llname)) {
    | Some(ll) => ll.shape.horizontal
    | None => failwith("livelit not in ctx: " ++ llname)
    }
  | _ => failwith("no expression statics at the projector")
  };

let declared_width = (source: string, llname: string): int =>
  declared_width_at(snd(info_of_first_projector(source)), llname);

/* This branch has no builtin ^slider (it is defined on a slide), so the
   cases that need one in the ctx define it. */
let user_slider = "let ^slider = (0, fun (m, a) -> a, fun m -> 0, fun m -> m) in ";

let int_lit = (n: int): Exp.t => Exp.fresh(Atom(Int(Bigint.of_int(n))));
let livelit_name = (name: string): Exp.t => Exp.fresh(LivelitName(name));
let ap = (dir, name, model): Exp.t =>
  Exp.fresh(Ap(dir, livelit_name(name), model));
let parens = (e: Exp.t): Exp.t => Exp.fresh(Parens(e));

/* The model of the livelit application in an Any, or None if it is not one. */
let model_of = (any: Any.t): option(Exp.t) =>
  switch (any) {
  | Exp({ term, _ }) =>
    switch (LivelitProj.Shape.livelit_app(term)) {
    | Some((_, model)) => Some(model)
    | None => None
    }
  | _ => None
  };

let check_model = (msg: string, expected: Exp.t, any: Any.t) =>
  switch (model_of(any)) {
  | Some(model) => check(bool, msg, true, phys_equal(model, expected))
  | None => fail(msg ++ ": no livelit application")
  };

let tests = (
  "LivelitProj",
  [
    test_case("js livelit finds its definition", `Quick, () =>
      check(
        int,
        "placeholder width",
        declared_width({|^^livelit(^js("1 + 1", ""))|}, "js"),
        placeholder_width({|^^livelit(^js("1 + 1", ""))|}),
      )
    ),
    test_case("slider livelit finds its definition", `Quick, () =>
      check(
        int,
        "placeholder width",
        declared_width(user_slider ++ "^^livelit(^slider(50))", "slider"),
        placeholder_width(user_slider ++ "^^livelit(^slider(50))"),
      )
    ),
    test_case(
      "two livelits in one program both resolve",
      `Quick,
      () => {
        let src =
          user_slider
          ++ {|(^^livelit(^slider(50)), ^^livelit(^js("1 + 1", "")))|};
        switch (infos_of_projectors(src)) {
        | [slider, js] =>
          check(
            int,
            "slider width",
            declared_width_at(snd(slider), "slider"),
            width_of(slider),
          );
          check(
            int,
            "js width",
            declared_width_at(snd(js), "js"),
            width_of(js),
          );
        | ps =>
          fail(
            "expected 2 projectors, got " ++ string_of_int(List.length(ps)),
          )
        };
      },
    ),
    test_case(
      "the projector's statics hold a livelit application",
      `Quick,
      () => {
        let (_, info) = info_of_first_projector("^^livelit(^slider(50))");
        switch (info.statics) {
        | Some(InfoExp({ user_term, _ })) =>
          check(
            bool,
            "livelit_app finds it",
            true,
            Option.is_some(LivelitProj.Shape.livelit_app(user_term.term)),
          )
        | _ => fail("no expression statics at the projector")
        };
      },
    ),
    test_case(
      "livelit_app sees a Reverse application",
      `Quick,
      () => {
        let model = int_lit(1);
        check_model("model", model, Exp(ap(Reverse, "slider", model)));
      },
    ),
    test_case("livelit_app rejects non-livelit terms", `Quick, () =>
      check(
        bool,
        "plain application",
        true,
        Option.is_none(
          LivelitProj.Shape.livelit_app(
            Ap(Forward, Exp.fresh(Var("f")), int_lit(1)),
          ),
        ),
      )
    ),
    test_case(
      "init accepts livelit applications through wrappers",
      `Quick,
      () => {
        let init: Any.t =
          Exp(parens(parens(ap(Forward, "slider", int_lit(1)))));
        check(
          bool,
          "doubly parenthesised",
          true,
          Option.is_some(LivelitProj.M.init(init)),
        );
        check(
          bool,
          "not a livelit",
          true,
          Option.is_none(LivelitProj.M.init(Exp(int_lit(1)))),
        );
      },
    ),
    test_case(
      "replace_model_term: bare application",
      `Quick,
      () => {
        let updated = int_lit(9);
        let start: Any.t = Exp(ap(Forward, "slider", int_lit(1)));
        check_model(
          "updated",
          updated,
          LivelitProj.Shape.replace_model_term(updated, start),
        );
      },
    ),
    test_case(
      "replace_model_term: Reverse direction is kept",
      `Quick,
      () => {
        let updated = int_lit(9);
        let start: Any.t = Exp(ap(Reverse, "slider", int_lit(1)));
        let replaced = LivelitProj.Shape.replace_model_term(updated, start);
        switch (replaced) {
        | Exp({ term: Ap(Reverse, _, _), _ }) => ()
        | _ => fail("direction changed")
        };
        check_model("updated", updated, replaced);
      },
    ),
    test_case(
      "replace_model_term: nested Parens",
      `Quick,
      () => {
        let updated = int_lit(9);
        let start: Any.t =
          Exp(parens(parens(ap(Forward, "slider", int_lit(1)))));
        let replaced = LivelitProj.Shape.replace_model_term(updated, start);
        switch (replaced) {
        | Exp({ term: Parens({ term: Parens({ term: Ap(_), _ }), _ }), _ }) =>
          ()
        | _ => fail("Parens layers not kept")
        };
        check_model("updated", updated, replaced);
      },
    ),
    test_case(
      "replace_model_term: through the real Projector layer",
      `Quick,
      () => {
        let (_, info) = info_of_first_projector("^^livelit(^slider(50))");
        let updated = int_lit(9);
        switch (info.statics) {
        | Some(InfoExp({ user_term, _ })) =>
          let replaced =
            LivelitProj.Shape.replace_model_term(updated, Exp(user_term));
          switch (user_term.term, replaced) {
          | (Projector(_), Exp({ term: Projector(_), _ })) => ()
          | (Projector(_), _) => fail("Projector layer not kept")
          | _ => fail("statics term is not a Projector")
          };
          check_model("updated", updated, replaced);
        | _ => fail("no expression statics at the projector")
        };
      },
    ),
    test_case(
      "replace_model_term: a non-livelit application is unchanged",
      `Quick,
      () => {
        let start: Any.t =
          Exp(Exp.fresh(Ap(Forward, Exp.fresh(Var("f")), int_lit(1))));
        check(
          bool,
          "same term",
          true,
          phys_equal(
            LivelitProj.Shape.replace_model_term(int_lit(9), start),
            start,
          ),
        );
      },
    ),
    test_case(
      "replace_model_term: non-livelit terms are unchanged",
      `Quick,
      () => {
        let start: Any.t = Exp(int_lit(1));
        check(
          bool,
          "same term",
          true,
          phys_equal(
            LivelitProj.Shape.replace_model_term(int_lit(9), start),
            start,
          ),
        );
      },
    ),
  ],
);
