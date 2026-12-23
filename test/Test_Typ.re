open Alcotest;
open Language;

let typ = testable(Fmt.using(Typ.show, Fmt.string), Typ.fast_equal);

let meet_tests = (
  "Typ.meet",
  IdTagged.FreshGrammar.Typ.[
    test_case(
      "Typ meet on polymorphic types",
      `Quick,
      () => {
        let t =
          Typ.meet(
            Builtins.ctx_init(Some(Int)),
            Poly(
              Var(TyVar.of_written("a")) |> TPat.temp,
              Var(TyVar.of_written("a")) |> Typ.temp,
            )
            |> Typ.temp,
            Poly(
              Var(TyVar.of_written("b")) |> TPat.temp,
              Var(TyVar.of_written("b")) |> Typ.temp,
            )
            |> Typ.temp,
          );
        check(
          option(testable(Fmt.using(Typ.show, Fmt.string), Typ.fast_equal)),
          "Type all alpha equivalent",
          Some(
            Poly(
              Var(TyVar.of_written("a")) |> TPat.temp,
              Var(TyVar.of_written("a")) |> Typ.temp,
            )
            |> Typ.temp,
          ),
          t,
        );
      },
    ),
    /* The empty label (written ``) is a label like any other, not a
       wildcard */
    test_case(
      "An empty label meets only itself",
      `Quick,
      () => {
        let labeled_int = l => prod([tup_label(label(l), int())]);
        check(
          option(typ),
          "`` and a",
          None,
          Typ.meet(
            Builtins.ctx_init(None),
            labeled_int(""),
            labeled_int("a"),
          ),
        );
        check(
          Alcotest.bool,
          "`` and ``",
          true,
          Option.is_some(
            Typ.meet(
              Builtins.ctx_init(None),
              labeled_int(""),
              labeled_int(""),
            ),
          ),
        );
      },
    ),
    test_case(
      "Typ meet on product projection with fully known types",
      `Quick,
      () => {
        let t =
          Typ.meet(
            Builtins.ctx_init(None),
            int(),
            prod_projection(
              prod([
                tup_label(label("a"), int()),
                tup_label(label("b"), bool()),
              ]),
              label("a"),
            ),
          );
        check(option(typ), "Meet product projections", Some(int()), t);
      },
    ),
    test_case(
      "Typ meet on product projection with unknown types",
      `Quick,
      () => {
        let t =
          Typ.meet(
            Builtins.ctx_init(None),
            int(),
            prod_projection(unknown(Internal), label("a")),
          );
        check(
          option(typ),
          "Meet product projections with unknown",
          Some(int()),
          t,
        );
      },
    ),
    test_case(
      "Typ meet on product projection with unknown label",
      `Quick,
      () => {
        let t =
          Typ.meet(
            Builtins.ctx_init(None),
            int(),
            prod_projection(
              prod([
                tup_label(label("a"), int()),
                tup_label(label("b"), bool()),
              ]),
              unknown(Internal),
            ),
          );
        check(
          option(typ),
          "Meet product projections with unknown label",
          Some(int()),
          t,
        );
      },
    ),
    test_case(
      "Typ meet on product extension with fully known extension types",
      `Quick,
      () => {
        let t =
          Typ.meet(
            Builtins.ctx_init(None),
            prod_extension(
              prod([
                tup_label(label("a"), int()),
                bool(),
                tup_label(label("b"), float()),
              ]),
              prod([
                tup_label(label("c"), string()),
                tup_label(label("b"), bool()),
                nat(),
              ]),
            ),
            prod([
              tup_label(unknown(Internal), int()),
              unknown(Internal),
              tup_label(label("b"), unknown(Internal)),
              unknown(Internal),
              nat(),
            ]),
          );
        check(
          option(typ),
          "Meet product extensions",
          Some(
            prod([
              tup_label(label("a"), int()),
              bool(),
              tup_label(label("b"), bool()),
              tup_label(label("c"), string()),
              nat(),
            ]),
          ),
          t,
        );
      },
    ),
    test_case(
      "Typ meet on two product extensions with known extension types",
      `Quick,
      () => {
        let t =
          Typ.meet(
            Builtins.ctx_init(None),
            prod_extension(
              prod([
                tup_label(label("a"), int()),
                tup_label(label("b"), bool()),
              ]),
              prod([string(), tup_label(label("b"), float())]),
            ),
            prod_extension(
              prod([tup_label(label("a"), int())]),
              prod([tup_label(label("b"), float()), string()]),
            ),
          );
        check(
          option(typ),
          "Meet product extensions",
          Some(
            prod([
              tup_label(label("a"), int()),
              tup_label(label("b"), float()),
              string(),
            ]),
          ),
          t,
        );
      },
    ),
    /* An unbound type name is made unknown with its name as the token, which
       says what it was written as; meeting it with an unknown statics made
       keeps it. */
    test_case(
      "Typ meet keeps the token of a written unknown",
      `Quick,
      () => {
        let written = Typ.temp(Unknown(Hole(Invalid("T"))): Typ.term);
        List.iter(
          [(Unknown(SynSwitch): Typ.term), Unknown(Internal)],
          ~f=other => {
            let other = Typ.temp(other);
            List.iter(
              [
                Typ.meet(Ctx.empty, written, other),
                Typ.meet(Ctx.empty, other, written),
              ],
              ~f=met =>
              check(
                Alcotest.bool,
                "Unknown(Hole(Invalid(\"T\")))",
                true,
                switch (Option.map(~f=Typ.term_of, met)) {
                | Some(Unknown(Hole(Invalid("T")))) => true
                | _ => false
                },
              )
            );
          },
        );
      },
    ),
  ],
);

let fast_equal_tests = (
  "Typ.fast_equal",
  [
    test_case(
      "Equality alpha equivalent",
      `Quick,
      () => {
        check(
          bool,
          "Poly alpha equivalent",
          true,
          Typ.fast_equal(
            Poly(
              Var(TyVar.of_written("a")) |> TPat.temp,
              Var(TyVar.of_written("a")) |> Typ.temp,
            )
            |> Typ.temp,
            Poly(
              Var(TyVar.of_written("b")) |> TPat.temp,
              Var(TyVar.of_written("b")) |> Typ.temp,
            )
            |> Typ.temp,
          ),
        );
        check(
          bool,
          "Poly non alpha equivalent",
          false,
          Equality.syntactic.typ(
            Poly(
              Var(TyVar.of_written("a")) |> TPat.temp,
              Var(TyVar.of_written("a")) |> Typ.temp,
            )
            |> Typ.temp,
            Poly(
              Var(TyVar.of_written("b")) |> TPat.temp,
              Var(TyVar.of_written("b")) |> Typ.temp,
            )
            |> Typ.temp,
          ),
        );
      },
    ),
  ],
);

/* Signature types: consistency is exact (same member names), normalization
   keeps the Sig constructor, and member projection substitutes the
   signature's own type members. */
let sig_tests = {
  module F = IdTagged.FreshGrammar;
  let sv = (x, ty) => F.Sig.sig_let(F.Pat.asc(F.Pat.var(x), ty));
  let st = (t, ty) => F.Sig.sig_type(F.TPat.var(t), ty);
  let sg = items => F.Typ.sig_(items);
  let ti = F.Typ.int();
  let tb = F.Typ.bool();
  let tu = F.Typ.unknown(Internal);
  let ctx = Builtins.ctx_init(None);
  let opt_typ = option(typ);
  (
    "Typ.Sig",
    [
      test_case("meet of identical signatures", `Quick, () =>
        check(
          opt_typ,
          "same",
          Some(sg([sv("x", ti)])),
          Typ.meet(ctx, sg([sv("x", ti)]), sg([sv("x", ti)])),
        )
      ),
      test_case("meet refines an unknown member", `Quick, () =>
        check(
          opt_typ,
          "refined",
          Some(sg([sv("x", ti)])),
          Typ.meet(ctx, sg([sv("x", ti)]), sg([sv("x", tu)])),
        )
      ),
      test_case("meet is exact: no width", `Quick, () =>
        check(
          opt_typ,
          "width rejected",
          None,
          Typ.meet(
            ctx,
            sg([sv("x", ti)]),
            sg([sv("x", ti), sv("y", tb)]),
          ),
        )
      ),
      test_case("meet rejects different member names", `Quick, () =>
        check(
          opt_typ,
          "names differ",
          None,
          Typ.meet(ctx, sg([sv("x", ti)]), sg([sv("y", ti)])),
        )
      ),
      test_case("meet matches members by name, left order", `Quick, () =>
        check(
          opt_typ,
          "reordered",
          Some(sg([sv("x", ti), sv("y", tb)])),
          Typ.meet(
            ctx,
            sg([sv("x", ti), sv("y", tb)]),
            sg([sv("y", tb), sv("x", ti)]),
          ),
        )
      ),
      test_case("meet of signatures with a type member", `Quick, () =>
        check(
          opt_typ,
          "type member",
          Some(sg([st("T", ti), sv("x", F.Typ.var("T"))])),
          Typ.meet(
            ctx,
            sg([st("T", ti), sv("x", F.Typ.var("T"))]),
            sg([st("T", ti), sv("x", F.Typ.var("T"))]),
          ),
        )
      ),
      test_case("meet rejects different manifest type members", `Quick, () =>
        check(
          opt_typ,
          "manifest differ",
          None,
          Typ.meet(ctx, sg([st("T", ti)]), sg([st("T", tb)])),
        )
      ),
      test_case(
        "signatures and labeled tuples are inconsistent",
        `Quick,
        () => {
          let prod = F.Typ.prod([F.Typ.tup_label(F.Typ.label("x"), ti)]);
          check(
            bool,
            "sig vs prod",
            false,
            Typ.is_consistent(ctx, sg([sv("x", ti)]), prod),
          );
          check(
            bool,
            "prod vs sig",
            false,
            Typ.is_consistent(ctx, prod, sg([sv("x", ti)])),
          );
          check(
            bool,
            "empty sig vs unit",
            false,
            Typ.is_consistent(ctx, sg([]), F.Typ.prod([])),
          );
        },
      ),
      test_case(
        "meet with tu",
        `Quick,
        () => {
          check(
            opt_typ,
            "sig meet ?",
            Some(sg([sv("x", ti)])),
            Typ.meet(ctx, sg([sv("x", ti)]), tu),
          );
          check(
            opt_typ,
            "? meet sig",
            Some(sg([sv("x", ti)])),
            Typ.meet(ctx, tu, sg([sv("x", ti)])),
          );
        },
      ),
      test_case(
        "normalize keeps the Sig and expands aliases",
        `Quick,
        () => {
          let ctx =
            Ctx.extend_alias(ctx, TyVar.of_written("A"), Id.invalid, ti);
          check(
            typ,
            "alias expanded",
            sg([sv("x", ti)]),
            Typ.normalize(ctx, sg([sv("x", F.Typ.var("A"))])),
          );
          check(
            typ,
            "member alias expanded",
            sg([st("T", ti), sv("x", ti)]),
            Typ.normalize(
              ctx,
              sg([st("T", ti), sv("x", F.Typ.var("T"))]),
            ),
          );
        },
      ),
      test_case(
        "free_vars respects type member binders",
        `Quick,
        () => {
          check(
            list(string),
            "member bound",
            [],
            Typ.free_vars(sg([st("T", ti), sv("x", F.Typ.var("T"))]))
            |> List.map(~f=TyVar.written),
          );
          check(
            list(string),
            "outer alias free",
            ["A"],
            Typ.free_vars(sg([sv("x", F.Typ.var("A"))]))
            |> List.map(~f=TyVar.written),
          );
        },
      ),
      test_case(
        "member projection substitutes type members",
        `Quick,
        () => {
          let s = [st("T", ti), sv("x", F.Typ.var("T"))];
          check(
            opt_typ,
            "type member",
            Some(ti),
            Typ.sig_project_type(s, "T"),
          );
          check(
            opt_typ,
            "value member",
            Some(ti),
            Typ.sig_project_value(s, "x"),
          );
          check(opt_typ, "missing", None, Typ.sig_project_value(s, "nope"));
        },
      ),
      test_case("pretty printing", `Quick, () =>
        check(
          string,
          "printed",
          "{ let x : Int; type T = Int }",
          Typ.pretty_print(sg([sv("x", ti), st("T", ti)])),
        )
      ),
    ],
  );
};

/* A signature that names a same-named outer binding,
     let m = { type T = Int } in let m : { type T = m.T } = ... in ... m.T ...
   has no weak head normal form: normalizing `m.T` asks path_sig what `m`
   denotes, finds the inner `m`, whose signature defines `T` as `m.T`, and is
   back where it started. Out of fuel the type has to come back unreduced so
   statics reports a type error, instead of the whole analysis dying on
   Failure("weak_head_normalize exceeded 1000 recursive calls"). */
let cyclic_path_tests = {
  module F = IdTagged.FreshGrammar;
  let m_t = F.Typ.prod_projection(F.Typ.var("m"), F.Typ.label("T"));
  let self_sig = F.Typ.sig_([F.Sig.sig_type(F.TPat.var("T"), m_t)]);
  let ctx =
    Ctx.extend(
      Builtins.ctx_init(None),
      VarEntry({
        name: "m",
        id: Id.invalid,
        typ: self_sig,
        custom_statics: None,
      }),
    );
  (
    "Typ.CyclicPath",
    [
      test_case(
        "a member path through a same-named binding normalizes without raising",
        `Quick,
        () => {
          ignore(Typ.weak_head_normalize(ctx, m_t));
          check(bool, "returned", true, true);
        },
      ),
    ],
  );
};

/* coercion: the meet, or a wider signature sealed to the one it is coerced
   to; nothing else is directional. */
let coercion_tests = {
  module F = IdTagged.FreshGrammar;
  let sv = (x, ty) => F.Sig.sig_let(F.Pat.asc(F.Pat.var(x), ty));
  let st = (t, ty) => F.Sig.sig_type(F.TPat.var(t), ty);
  let sg = items => F.Typ.sig_(items);
  let ti = F.Typ.int();
  let tb = F.Typ.bool();
  let tu = F.Typ.unknown(Internal);
  let ctx = Builtins.ctx_init(None);
  let opt_typ = option(typ);
  let coercion = (to_, from) => Typ.coercion(ctx, ~from, ~to_);
  (
    "Typ.Coercion",
    [
      test_case("wider module fits a narrower signature", `Quick, () =>
        check(
          opt_typ,
          "sealed to ana",
          Some(sg([sv("x", ti)])),
          coercion(sg([sv("x", ti)]), sg([sv("x", ti), sv("y", tb)])),
        )
      ),
      test_case("narrower module does not fit a wider signature", `Quick, () =>
        check(
          opt_typ,
          "missing member",
          None,
          coercion(sg([sv("x", ti), sv("y", tb)]), sg([sv("x", ti)])),
        )
      ),
      test_case("member types must fit", `Quick, () =>
        check(
          opt_typ,
          "wrong member type",
          None,
          coercion(sg([sv("x", ti)]), sg([sv("x", tb)])),
        )
      ),
      test_case("unknown member type refines, extras dropped", `Quick, () =>
        check(
          opt_typ,
          "refined",
          Some(sg([sv("x", tu)])),
          coercion(sg([sv("x", tu)]), sg([sv("x", ti), sv("y", tb)])),
        )
      ),
      test_case(
        "manifest type members must agree",
        `Quick,
        () => {
          check(
            opt_typ,
            "same manifest",
            Some(sg([st("T", ti), sv("x", F.Typ.var("T"))])),
            coercion(
              sg([st("T", ti), sv("x", F.Typ.var("T"))]),
              sg([st("T", ti), sv("x", F.Typ.var("T")), sv("y", tb)]),
            ),
          );
          check(
            opt_typ,
            "different manifest",
            None,
            coercion(sg([st("T", ti)]), sg([st("T", tb), sv("y", tb)])),
          );
        },
      ),
      test_case(
        "signatures never fit labeled tuples",
        `Quick,
        () => {
          let prod = F.Typ.prod([F.Typ.tup_label(F.Typ.label("x"), ti)]);
          check(
            opt_typ,
            "sig vs prod",
            None,
            coercion(sg([sv("x", ti)]), prod),
          );
          check(
            opt_typ,
            "prod vs sig",
            None,
            coercion(prod, sg([sv("x", ti)])),
          );
        },
      ),
      test_case(
        "unknown on either side",
        `Quick,
        () => {
          check(
            opt_typ,
            "? ana",
            Some(sg([sv("x", ti)])),
            coercion(tu, sg([sv("x", ti)])),
          );
          check(
            opt_typ,
            "? syn",
            Some(sg([sv("x", ti)])),
            coercion(sg([sv("x", ti)]), tu),
          );
        },
      ),
      test_case(
        "seals through tuple components",
        `Quick,
        () => {
          let narrow = sg([sv("x", ti)]);
          let wide = sg([sv("x", ti), sv("y", ti)]);
          check(
            opt_typ,
            "componentwise, holes refined",
            Some(F.Typ.prod([ti, narrow])),
            coercion(F.Typ.prod([tu, narrow]), F.Typ.prod([ti, wide])),
          );
          check(
            opt_typ,
            "arity must agree",
            None,
            coercion(F.Typ.prod([narrow]), F.Typ.prod([ti, wide])),
          );
        },
      ),
      test_case(
        "agrees with meet unless the expected type is a signature",
        `Quick,
        () => {
          let narrow = sg([sv("x", ti)]);
          let wide = sg([sv("x", ti), sv("y", ti)]);
          let pairs = [
            (ti, ti),
            (ti, tb),
            (F.Typ.list(ti), F.Typ.list(tu)),
            (F.Typ.arrow(ti, tb), F.Typ.arrow(ti, tb)),
            /* no contravariance: function types match exactly */
            (F.Typ.arrow(wide, ti), F.Typ.arrow(narrow, ti)),
            (F.Typ.arrow(narrow, ti), F.Typ.arrow(wide, ti)),
            /* no depth through lists */
            (F.Typ.list(narrow), F.Typ.list(wide)),
            (
              F.Typ.prod([F.Typ.tup_label(F.Typ.label("x"), ti)]),
              F.Typ.prod([
                F.Typ.tup_label(F.Typ.label("x"), ti),
                F.Typ.tup_label(F.Typ.label("y"), ti),
              ]),
            ),
          ];
          List.iter(pairs, ~f=((a, b)) =>
            check(
              opt_typ,
              "same as meet",
              Typ.meet(ctx, a, b),
              coercion(a, b),
            )
          );
        },
      ),
    ],
  );
};

/* Abstract type members and the paths that name them: `M.T` is a stuck
   normal form equal only to itself, strengthening exposes a module's own
   abstract members as such paths, and sealing at analysis positions realizes
   an abstract member by whatever the module provides. */
let sig_paths_tests = {
  module F = IdTagged.FreshGrammar;
  let sv = (x, ty) => F.Sig.sig_let(F.Pat.asc(F.Pat.var(x), ty));
  let st = (t, ty) => F.Sig.sig_type(F.TPat.var(t), ty);
  let sa = t => F.Sig.sig_type_abstract(F.TPat.var(t));
  let sg = items => F.Typ.sig_(items);
  let ti = F.Typ.int();
  let tu = F.Typ.unknown(Internal);
  let tv = F.Typ.var;
  let path = (m, t) => F.Typ.prod_projection(F.Typ.var(m), F.Typ.label(t));
  let abstract_sig = sg([sa("T"), sv("x", tv("T"))]);
  let manifest_sig = sg([st("T", ti), sv("x", tv("T"))]);
  let var_entry = (name, typ) =>
    Ctx.VarEntry({
      name,
      id: Id.invalid,
      typ,
      custom_statics: None,
    });
  /* M is sealed, N is transparent, S is a signature alias. */
  let ctx =
    Builtins.ctx_init(None)
    |> Ctx.extend(_, var_entry("M", abstract_sig))
    |> Ctx.extend(_, var_entry("N", manifest_sig))
    |> Ctx.extend_alias(_, TyVar.of_written("S"), Id.invalid, abstract_sig);
  let opt_typ = option(typ);
  let meet = (a, b) => Typ.meet(ctx, a, b);
  let coercion = (to_, from) => Typ.coercion(ctx, ~from, ~to_);
  (
    "Typ.SigPaths",
    [
      test_case("abstract members meet exactly", `Quick, () =>
        check(
          opt_typ,
          "same",
          Some(abstract_sig),
          meet(abstract_sig, abstract_sig),
        )
      ),
      test_case(
        "abstract and manifest members do not meet",
        `Quick,
        () => {
          check(
            opt_typ,
            "abstract/manifest",
            None,
            meet(abstract_sig, manifest_sig),
          );
          check(
            opt_typ,
            "manifest/abstract",
            None,
            meet(manifest_sig, abstract_sig),
          );
        },
      ),
      test_case(
        "a path meets itself and unknown only",
        `Quick,
        () => {
          check(
            opt_typ,
            "self",
            Some(path("M", "T")),
            meet(path("M", "T"), path("M", "T")),
          );
          check(
            opt_typ,
            "unknown",
            Some(path("M", "T")),
            meet(path("M", "T"), tu),
          );
          check(opt_typ, "int", None, meet(path("M", "T"), ti));
          check(
            opt_typ,
            "other path",
            None,
            meet(path("M", "T"), path("N", "T")),
          );
          check(
            opt_typ,
            "manifest path reduces",
            Some(ti),
            meet(path("N", "T"), ti),
          );
        },
      ),
      test_case(
        "weak head normalization of paths",
        `Quick,
        () => {
          check(
            typ,
            "abstract member is stuck",
            path("M", "T"),
            Typ.weak_head_normalize(ctx, path("M", "T")),
          );
          check(
            typ,
            "manifest member reduces",
            ti,
            Typ.weak_head_normalize(ctx, path("N", "T")),
          );
          check(
            typ,
            "alias route has no path to name the member",
            tu,
            Typ.weak_head_normalize(ctx, path("S", "T")),
          );
        },
      ),
      test_case(
        "member projection through a path",
        `Quick,
        () => {
          let items = [sa("T"), sv("x", tv("T"))];
          check(
            opt_typ,
            "through M",
            Some(path("M", "T")),
            Typ.sig_project_value(~self=F.Typ.var("M"), items, "x"),
          );
          check(
            opt_typ,
            "no path",
            Some(tu),
            Typ.sig_project_value(items, "x"),
          );
          check(
            opt_typ,
            "local",
            Some(tv("T")),
            Typ.sig_project_value(~keep_local=_ => true, items, "x"),
          );
        },
      ),
      test_case(
        "strengthening",
        `Quick,
        () => {
          let m = F.Typ.var("M");
          let strengthened =
            sg([st("T", path("M", "T")), sv("x", tv("T"))]);
          check(
            typ,
            "exposes abstract members as paths",
            strengthened,
            Typ.strengthen(ctx, abstract_sig, ~path=m),
          );
          check(
            typ,
            "idempotent",
            strengthened,
            Typ.strengthen(
              ctx,
              Typ.strengthen(ctx, abstract_sig, ~path=m),
              ~path=m,
            ),
          );
          check(
            typ,
            "identity without abstract members",
            manifest_sig,
            Typ.strengthen(ctx, manifest_sig, ~path=m),
          );
        },
      ),
      test_case(
        "sealing at analysis positions",
        `Quick,
        () => {
          check(
            opt_typ,
            "manifest fits abstract",
            Some(abstract_sig),
            coercion(abstract_sig, manifest_sig),
          );
          check(
            opt_typ,
            "abstract does not fit manifest",
            None,
            coercion(manifest_sig, abstract_sig),
          );
          check(
            opt_typ,
            "abstract fits abstract",
            Some(abstract_sig),
            coercion(abstract_sig, abstract_sig),
          );
        },
      ),
      test_case("normalize keeps abstract members", `Quick, () =>
        check(
          typ,
          "normalized",
          abstract_sig,
          Typ.normalize(ctx, abstract_sig),
        )
      ),
      test_case(
        "sibling paths survive normalize and meet",
        `Quick,
        () => {
          let inner =
            F.Sig.sig_module(F.MPat.asc(F.MPat.var("Inner"), abstract_sig));
          let s = sg([inner, sv("y", path("Inner", "T"))]);
          check(typ, "normalized", s, Typ.normalize(ctx, s));
          check(opt_typ, "met", Some(s), Typ.meet(ctx, s, s));
          check(
            opt_typ,
            "distinct roots do not meet",
            None,
            Typ.meet(ctx, s, sg([inner, sv("y", path("M", "T"))])),
          );
        },
      ),
      test_case("pretty printing", `Quick, () =>
        check(
          string,
          "printed",
          "{ type T; let x : T }",
          Typ.pretty_print(abstract_sig),
        )
      ),
    ],
  );
};

/* `type A = B in type B = A`: bound raw, B captures A's forward reference
   and the aliases cycle; bound with Typ.extend_alias, A's B stays the
   unbound name it was where A was defined. */
let alias_cycle_tests = {
  /* Which name the cap stops on depends on its parity, so either is
     stuck. */
  let check_stuck = (msg, ty) =>
    switch (Typ.term_of(ty)) {
    | Var(x)
        when List.mem(["A", "B"], TyVar.written(x), ~equal=String.equal) =>
      ()
    | _ => failf("%s: expected A or B unexpanded, got %s", msg, Typ.show(ty))
    };
  /* fast_equal ignores unknowns' provenance, which is what is under test */
  let invalid =
    testable(Fmt.using(Typ.show, Fmt.string), (expected, actual) =>
      switch (Typ.term_of(expected), Typ.term_of(actual)) {
      | (Unknown(Hole(Invalid(n))), Unknown(Hole(Invalid(m)))) =>
        String.equal(n, m)
      | _ => false
      }
    );
  (
    "Typ alias cycles",
    [
      test_case(
        "a raw alias cycle normalizes to a stuck alias rather than throwing",
        `Quick,
        () => {
          let ctx =
            Ctx.extend_alias(
              Ctx.empty,
              TyVar.of_written("A"),
              Id.mk(),
              Var(TyVar.of_written("B")) |> Typ.temp,
            )
            |> Ctx.extend_alias(
                 _,
                 TyVar.of_written("B"),
                 Id.mk(),
                 Var(TyVar.of_written("A")) |> Typ.temp,
               );
          let var_a = Var(TyVar.of_written("A")) |> Typ.temp;
          check_stuck("normalize", Typ.normalize(ctx, var_a));
          check_stuck(
            "weak_head_normalize",
            Typ.weak_head_normalize(ctx, var_a),
          );
        },
      ),
      test_case(
        "Typ.extend_alias keeps an earlier alias's forward reference unbound",
        `Quick,
        () => {
          let ctx =
            Typ.extend_alias(
              Ctx.empty,
              TyVar.of_written("A"),
              Id.mk(),
              Var(TyVar.of_written("B")) |> Typ.temp,
            )
            |> Typ.extend_alias(
                 _,
                 TyVar.of_written("B"),
                 Id.mk(),
                 Var(TyVar.of_written("A")) |> Typ.temp,
               );
          check(
            invalid,
            "A means an invalid type",
            Unknown(Hole(Invalid("B"))) |> Typ.temp,
            Typ.normalize(ctx, Var(TyVar.of_written("A")) |> Typ.temp),
          );
        },
      ),
    ],
  );
};

/* Typ.normalize of a type whose binder is named as something in ctx. */
let normalize_binder_tests = {
  module F = IdTagged.FreshGrammar;
  let alias = (ctx, name, id, ty) =>
    Ctx.extend_alias(ctx, TyVar.of_written(name), id, ty);
  (
    "Typ.normalize under binders",
    [
      test_case(
        "an alias of a binder's name is still its definition under the binder",
        `Quick,
        () => {
          let ctx =
            alias(Ctx.empty, "b", Id.mk(), F.Typ.int())
            |> alias(_, "is_b", Id.mk(), F.Typ.var("b"));
          let over = (wrap, body) =>
            wrap(F.TPat.var("b"), F.Typ.arrow(F.Typ.var("b"), body));
          List.iter([F.Typ.poly, F.Typ.rec_], ~f=wrap =>
            check(
              typ,
              "is_b is Int",
              over(wrap, F.Typ.int()),
              Typ.normalize(ctx, over(wrap, F.Typ.var("is_b"))),
            )
          );
        },
      ),
      test_case(
        "the binder of the recursive type an alias is bound as keeps its name",
        `Quick,
        () => {
          let tpat = F.TPat.var("L");
          let list =
            F.Typ.rec_(tpat, F.Typ.prod([F.Typ.int(), F.Typ.var("L")]));
          check(
            testable(
              Fmt.using(Typ.show, Fmt.string),
              Equality.syntactic.typ,
            ),
            "L",
            list,
            Typ.normalize(
              alias(Ctx.empty, "L", TPat.rep_id(tpat), list),
              F.Typ.var("L"),
            ),
          );
        },
      ),
    ],
  );
};

/* Typ.has_fun_up_to_aliases and Typ.equal_up_to_aliases, which expand
   alias heads where they reach them, under binders that may be named as
   an alias in ctx. */
let up_to_aliases_tests = {
  module F = IdTagged.FreshGrammar;
  let alias = (ctx, name, ty) =>
    Ctx.extend_alias(ctx, TyVar.of_written(name), Id.mk(), ty);
  let int_to_int = F.Typ.arrow(F.Typ.int(), F.Typ.int());
  /* F is a function type; G is F under another name. */
  let ctx =
    alias(Ctx.empty, "F", int_to_int)
    |> alias(_, "G", F.Typ.var("F"))
    |> alias(_, "I", F.Typ.int());
  let has_fun = (name, ty, expected) =>
    test_case(name, `Quick, () =>
      check(bool, name, expected, Typ.has_fun_up_to_aliases(ctx, ty))
    );
  let equal = (name, a, b, expected) =>
    test_case(
      name,
      `Quick,
      () => {
        check(bool, name, expected, Typ.equal_up_to_aliases(ctx, a, b));
        check(
          bool,
          name ++ " (swapped)",
          expected,
          Typ.equal_up_to_aliases(ctx, b, a),
        );
      },
    );
  (
    "Typ.up_to_aliases",
    [
      has_fun("has_fun: a function type", int_to_int, true),
      has_fun("has_fun: an alias of a function type", F.Typ.var("G"), true),
      has_fun("has_fun: an alias of Int", F.Typ.var("I"), false),
      has_fun(
        "has_fun: a function type inside a list and a tuple",
        F.Typ.list(F.Typ.prod([F.Typ.int(), F.Typ.var("F")])),
        true,
      ),
      has_fun(
        "has_fun: an unbound name is not a function",
        F.Typ.var("Nope"),
        false,
      ),
      has_fun(
        "has_fun: a recursive type's binder named as an alias is not the alias",
        F.Typ.rec_(
          F.TPat.var("F"),
          F.Typ.prod([F.Typ.int(), F.Typ.var("F")]),
        ),
        false,
      ),
      has_fun(
        "has_fun: an alias under a binder of its name still means the alias",
        F.Typ.rec_(
          F.TPat.var("F"),
          F.Typ.prod([F.Typ.var("F"), F.Typ.var("G")]),
        ),
        true,
      ),
      equal(
        "equal: an alias and its definition",
        F.Typ.var("I"),
        F.Typ.int(),
        true,
      ),
      equal(
        "equal: an alias of an alias and the definition",
        F.Typ.var("G"),
        int_to_int,
        true,
      ),
      equal(
        "equal: different aliases",
        F.Typ.var("I"),
        F.Typ.var("F"),
        false,
      ),
      equal(
        "equal: aliases inside a structure",
        F.Typ.list(F.Typ.var("G")),
        F.Typ.list(F.Typ.arrow(F.Typ.var("I"), F.Typ.int())),
        true,
      ),
      equal(
        "equal: a binder named as an alias is not the alias",
        F.Typ.poly(F.TPat.var("I"), F.Typ.var("I")),
        F.Typ.poly(F.TPat.var("I"), F.Typ.int()),
        false,
      ),
      equal(
        "equal: an alias under a binder of its name still means the alias",
        F.Typ.poly(
          F.TPat.var("F"),
          F.Typ.arrow(F.Typ.var("F"), F.Typ.var("G")),
        ),
        F.Typ.poly(
          F.TPat.var("F"),
          F.Typ.arrow(F.Typ.var("F"), int_to_int),
        ),
        true,
      ),
      equal(
        "equal: the same under a recursive binder named as an alias",
        F.Typ.rec_(
          F.TPat.var("F"),
          F.Typ.prod([F.Typ.var("F"), F.Typ.var("G")]),
        ),
        F.Typ.rec_(
          F.TPat.var("F"),
          F.Typ.prod([F.Typ.var("F"), int_to_int]),
        ),
        true,
      ),
    ],
  );
};

let testable_id = testable(Fmt.using(Id.show, Fmt.string), Id.equal);

let unshadow_tests = {
  let written = TyVar.of_written;
  let abstract = (~id=Id.mk(), name): Ctx.tvar_entry => {
    name,
    id,
    kind: Abstract,
  };
  let in_scope = names =>
    List.fold(names, ~init=Ctx.empty, ~f=(ctx, name) =>
      Ctx.extend_tvar(ctx, abstract(name))
    );
  let renamed = TyVar_Util.renamed;
  let tyvar = testable(TyVar.pp, TyVar.equal);
  let poly = (x, body) =>
    Poly(Var(x) |> TPat.temp, body(Var(x) |> Typ.temp)) |> Typ.temp;
  let arrow = (t1, t2) => Arrow(t1, t2) |> Typ.temp;
  let var = x => Var(x) |> Typ.temp;
  let t = written("T");
  let var_at = (id, x) => IdTagged.mk_internal([id], Var(x): Typ.term);
  let poly_at = (id, x, body) =>
    Poly(IdTagged.mk_internal([id], Var(x): TPat.term), body) |> Typ.temp;
  /* A binder at [binder] renamed apart from `T`, used at [use] beside `T`:
     two of them in one type are sibling binders of one written name. */
  let sibling = (binder, use) =>
    poly_at(
      binder,
      renamed("T", 1),
      arrow(var_at(use, renamed("T", 1)), var(t)),
    );
  /* `T` bound twice, at sites whose ids start alike, then once more: each
     of the first two is shadowed. */
  let twice_shadowed =
    Ctx.extend_tvar(
      Ctx.empty,
      abstract(~id=Id.v("5b7a0000-0000-4000-8000-000000000000"), t),
    )
    |> Ctx.extend_tvar(
         _,
         abstract(
           ~id=Id.v("5b7c0000-0000-4000-8000-000000000000"),
           renamed("T", 1),
         ),
       )
    |> Ctx.extend_tvar(_, abstract(renamed("T", 2)));
  /* How [ty], shown alone, shows the type variables at [ids]: the name,
     then its tag. */
  let shown_at = (~ctx=?, ids, ty) => {
    let (_, shown) = Typ.show_vars_in(~ctx?, [ty], ty);
    List.map(ids, ~f=id =>
      Id.Map.find(shown, id)
      |> Option.map(~f=({ written, tag, _ }: Typ.shown_var) =>
           written ++ Option.value(tag, ~default="")
         )
    );
  };
  /* Where [ty], shown alone, links the type variables at [ids]. */
  let sites_at = (~ctx=?, ids, ty) => {
    let (_, shown) = Typ.show_vars_in(~ctx?, [ty], ty);
    List.map(ids, ~f=id =>
      Option.bind(Id.Map.find(shown, id), ~f=(var: Typ.shown_var) =>
        var.site
      )
    );
  };
  (
    "Typ.unshadow",
    [
      test_case("a name not in scope binds as written", `Quick, () =>
        check(option(tyvar), "T", None, Typ.unshadow(Ctx.empty, t))
      ),
      test_case(
        "a name in scope is renamed, keeping only its written name",
        `Quick,
        () => {
          let r = Option.value_exn(Typ.unshadow(in_scope([t]), t));
          check(bool, "not the written name", false, TyVar.equal(r, t));
          check(string, "written", "T", TyVar.written(r));
          check(option(string), "as written", None, TyVar.as_written(r));
        },
      ),
      test_case(
        "the renaming is none ctx binds",
        `Quick,
        () => {
          let r1 = Option.value_exn(Typ.unshadow(in_scope([t]), t));
          let r2 = Option.value_exn(Typ.unshadow(in_scope([t, r1]), t));
          check(bool, "not T", false, TyVar.equal(r2, t));
          check(bool, "not the first renaming", false, TyVar.equal(r2, r1));
        },
      ),
      test_case(
        "Typ.subst renames a clashing binder apart from the substituted name",
        `Quick,
        () =>
        check(
          typ,
          "poly U -> U",
          poly(written("U"), u => u),
          Typ.subst(
            var(t),
            Var(renamed("T", 1)) |> TPat.temp,
            poly(t, t => t),
          ),
        )
      ),
      test_case(
        "Typ.unbound_to_unknown makes only the names ctx does not bind unknown",
        `Quick,
        () =>
        check(
          typ,
          "poly U -> U -> S -> ?",
          poly(written("U"), u =>
            arrow(
              u,
              arrow(
                var(written("S")),
                Unknown(Hole(Invalid("T"))) |> Typ.temp,
              ),
            )
          ),
          Typ.unbound_to_unknown(
            in_scope([written("S")]),
            poly(written("U"), u =>
              arrow(u, arrow(var(written("S")), var(t)))
            ),
          ),
        )
      ),
      test_case(
        "Typ.forget_tokens makes an unknown written as a token a plain unknown",
        `Quick,
        () => {
          let token = Typ.temp(Unknown(Hole(Invalid("T"))): Typ.term);
          check(
            Alcotest.bool,
            "T -> [T], with T unbound, is ? -> [?]",
            true,
            switch (
              Typ.term_of(
                Typ.forget_tokens(arrow(token, Typ.temp(List(token)))),
              )
            ) {
            | Arrow(
                { term: Unknown(Internal), _ },
                { term: List({ term: Unknown(Internal), _ }), _ },
              ) =>
              true
            | _ => false
            },
          );
        },
      ),
      test_case(
        "Typ.resolve_vars names the latest binding and renames a shadowing binder",
        `Quick,
        () =>
        check(
          typ,
          "T/1 -> poly T/2 -> T/2",
          arrow(var(renamed("T", 1)), poly(renamed("T", 2), t => t)),
          Typ.resolve_vars(
            in_scope([t, renamed("T", 1)]),
            arrow(var(t), poly(t, t => t)),
          ),
        )
      ),
      test_case(
        "a renamed name is shown as written",
        `Quick,
        () => {
          let (binder, use) = (Id.mk(), Id.mk());
          check(
            list(option(string)),
            "binder, use",
            [Some("T"), Some("T")],
            shown_at(
              [binder, use],
              poly_at(
                binder,
                renamed("T", 1),
                var_at(use, renamed("T", 1)),
              ),
            ),
          );
        },
      ),
      test_case(
        "a name a binder inside the type shadows is tagged, the binder is not",
        `Quick,
        () => {
          let (outer, inner, use) = (Id.mk(), Id.mk(), Id.mk());
          let ty =
            poly_at(
              outer,
              t,
              arrow(
                var(t),
                poly_at(inner, renamed("T", 1), var_at(use, t)),
              ),
            );
          check(
            list(option(string)),
            "T's binder, T/1's binder, T under it",
            [Some("T"), Some("T"), Some("T~" ++ Id.str3(outer))],
            shown_at([outer, inner, use], ty),
          );
        },
      ),
      test_case(
        "a name is tagged only where a binder shadows it",
        `Quick,
        () => {
          let outer = Id.mk();
          let ctx = Ctx.extend_tvar(Ctx.empty, abstract(~id=outer, t));
          let (beside, under) = (Id.mk(), Id.mk());
          let ty =
            Prod([
              var_at(beside, t),
              poly_at(Id.mk(), renamed("T", 1), var_at(under, t)),
            ])
            |> Typ.temp;
          check(
            list(option(string)),
            "T beside the binder, T under it",
            [Some("T"), Some("T~" ++ Id.str3(outer))],
            shown_at(~ctx, [beside, under], ty),
          );
        },
      ),
      test_case(
        "of two bindings with one written name, the one ctx means shows plain",
        `Quick,
        () => {
          let outer = Id.mk();
          let ctx =
            Ctx.extend_tvar(Ctx.empty, abstract(~id=outer, t))
            |> Ctx.extend_tvar(_, abstract(renamed("T", 1)));
          let (use_renamed, use_t) = (Id.mk(), Id.mk());
          let ty =
            Prod([var_at(use_renamed, renamed("T", 1)), var_at(use_t, t)])
            |> Typ.temp;
          check(
            list(option(string)),
            "T/1, T",
            [Some("T"), Some("T~" ++ Id.str3(outer))],
            shown_at(~ctx, [use_renamed, use_t], ty),
          );
        },
      ),
      test_case(
        "a binding its name does not mean in ctx is tagged even shown alone",
        `Quick,
        () => {
          let outer = Id.mk();
          let ctx =
            Ctx.extend_tvar(Ctx.empty, abstract(~id=outer, t))
            |> Ctx.extend_tvar(_, abstract(renamed("T", 1)));
          let use = Id.mk();
          check(
            list(option(string)),
            "T",
            [Some("T~" ++ Id.str3(outer))],
            shown_at(~ctx, [use], var_at(use, t)),
          );
        },
      ),
      test_case(
        "a type variable is linked to its binder in the type, else in ctx",
        `Quick,
        () => {
          let (outer, inner) = (Id.mk(), Id.mk());
          let ctx =
            Ctx.extend_tvar(Ctx.empty, abstract(~id=outer, t))
            |> Ctx.extend_tvar(_, abstract(~id=Id.invalid, written("B")));
          let (use_t, use_b, use_u) = (Id.mk(), Id.mk(), Id.mk());
          let ty =
            Prod([
              var_at(use_t, t),
              var_at(use_b, written("B")),
              poly_at(inner, written("U"), var_at(use_u, written("U"))),
            ])
            |> Typ.temp;
          check(
            list(option(testable_id)),
            "T, B, U, U's binder",
            [Some(outer), None, Some(inner), Some(inner)],
            sites_at(~ctx, [use_t, use_b, use_u, inner], ty),
          );
        },
      ),
      test_case(
        "two bindings of one name are linked apart",
        `Quick,
        () => {
          let (outer, inner) = (Id.mk(), Id.mk());
          let ctx =
            Ctx.extend_tvar(Ctx.empty, abstract(~id=outer, t))
            |> Ctx.extend_tvar(_, abstract(~id=inner, renamed("T", 1)));
          let (use_t, use_renamed) = (Id.mk(), Id.mk());
          let ty =
            Prod([var_at(use_t, t), var_at(use_renamed, renamed("T", 1))])
            |> Typ.temp;
          check(
            list(option(testable_id)),
            "T, T/1",
            [Some(outer), Some(inner)],
            sites_at(~ctx, [use_t, use_renamed], ty),
          );
          check(
            list(option(string)),
            "T, T/1",
            [Some("T~" ++ Id.str3(outer)), Some("T")],
            shown_at(~ctx, [use_t, use_renamed], ty),
          );
        },
      ),
      test_case(
        "sibling binders of one name each link as their own and show as written",
        `Quick,
        () => {
          let outer = Id.mk();
          let ctx = Ctx.extend_tvar(Ctx.empty, abstract(~id=outer, t));
          let (first, second) = (Id.mk(), Id.mk());
          let (use_first, use_second) = (Id.mk(), Id.mk());
          let ty =
            Prod([sibling(first, use_first), sibling(second, use_second)])
            |> Typ.temp;
          check(
            list(option(testable_id)),
            "each use, its own binder",
            [Some(first), Some(second)],
            sites_at(~ctx, [use_first, use_second], ty),
          );
          check(
            list(option(string)),
            "each use, as written",
            [Some("T"), Some("T")],
            shown_at(~ctx, [use_first, use_second], ty),
          );
        },
      ),
      test_case(
        "tags of one name show as much of their sites' ids as tells them apart",
        `Quick,
        () => {
          let (use_first, use_second) = (Id.mk(), Id.mk());
          check(
            list(option(string)),
            "each use, a tag of its own",
            [Some("T~5b7a"), Some("T~5b7c")],
            shown_at(
              ~ctx=twice_shadowed,
              [use_first, use_second],
              Prod([
                var_at(use_first, t),
                var_at(use_second, renamed("T", 1)),
              ])
              |> Typ.temp,
            ),
          );
        },
      ),
      test_case(
        "types shown together tag their sites apart from each other's",
        `Quick,
        () => {
          let ctx = twice_shadowed;
          let (use_first, use_second) = (Id.mk(), Id.mk());
          let (ty1, ty2) = (
            var_at(use_first, t),
            var_at(use_second, renamed("T", 1)),
          );
          let shown = (ty, use) => {
            let (_, shown) = Typ.show_vars_in(~ctx, [ty1, ty2], ty);
            Option.bind(Id.Map.find(shown, use), ~f=(var: Typ.shown_var) =>
              var.tag
            );
          };
          check(
            list(option(string)),
            "each type's use, a tag of its own",
            [Some("~5b7a"), Some("~5b7c")],
            [shown(ty1, use_first), shown(ty2, use_second)],
          );
        },
      ),
      test_case(
        "Typ.subst keeps the id of a binder it renames apart",
        `Quick,
        () => {
          let binder = Id.mk();
          let renamed =
            Typ.subst(
              var(written("B")),
              Var(written("A")) |> TPat.temp,
              poly_at(binder, written("B"), var(written("A"))),
            );
          switch (Typ.term_of(renamed)) {
          | Poly(tp, _) =>
            check(testable_id, "binder id", binder, TPat.rep_id(tp));
            check(
              bool,
              "renamed",
              false,
              Option.equal(
                TyVar.equal,
                TPat.tyvar_of_utpat(tp),
                Some(written("B")),
              ),
            );
          | Unknown(_)
          | Atom(_)
          | DrvQuoteTy(_)
          | ExplicitNonlabel
          | Label(_)
          | ProofOf(_)
          | Var(_)
          | Rec(_)
          | Parens(_)
          | Projector(_)
          | List(_)
          | TupLabel(_)
          | ProdProjection(_)
          | ProdExtension(_)
          | Arrow(_)
          | Sum(_)
          | Prod(_)
          | Sig(_)
          | Splice(_) => fail("expected a poly type")
          };
        },
      ),
      test_case(
        "a shadowed name whose binder the program does not hold has no site and is tagged with primes",
        `Quick,
        () => {
          /* The binder's id was lost, as Typ.all_ids_temp loses it */
          let (first, second) = (Id.mk(), Id.mk());
          let lost = use =>
            Poly(
              Var(t) |> TPat.temp,
              poly_at(Id.mk(), renamed("T", 1), var_at(use, t)),
            )
            |> Typ.temp;
          let ty = Prod([lost(first), lost(second)]) |> Typ.temp;
          check(
            list(option(testable_id)),
            "no sites",
            [None, None],
            sites_at([first, second], ty),
          );
          check(
            list(option(string)),
            "a prime more for each",
            [Some("T'"), Some("T''")],
            shown_at([first, second], ty),
          );
        },
      ),
      test_case(
        "a builtin shadowed in ctx is tagged with a prime, not an id",
        `Quick,
        () => {
          let ctx =
            Ctx.extend_tvar(
              Ctx.empty,
              abstract(~id=Id.invalid, written("HTML")),
            )
            |> Ctx.extend_tvar(_, abstract(renamed("HTML", 1)));
          let use = Id.mk();
          check(
            list(option(string)),
            "HTML",
            [Some("HTML'")],
            shown_at(~ctx, [use], var_at(use, written("HTML"))),
          );
        },
      ),
      test_case(
        "a builtin recursive type's binder and its uses have no site",
        `Quick,
        () =>
        List.iter(
          [BuiltinsADT.JSON.t, BuiltinsADT.Color.typ],
          ~f=ty => {
            let (_, shown) = Typ.show_vars_in([ty], ty);
            check(
              list(testable_id),
              "sites",
              [],
              Id.Map.to_alist(shown)
              |> List.filter_map(~f=((_, var: Typ.shown_var)) => var.site),
            );
          },
        )
      ),
      test_case(
        "Typ.pretty_print tells a renaming from the name it shadows",
        `Quick,
        () => {
          check(
            string,
            "captures: apart",
            "poly T1 -> T",
            Typ.pretty_print(poly(renamed("T", 1), _ => var(t))),
          );
          check(
            string,
            "nothing to capture: as written",
            "poly T -> T",
            Typ.pretty_print(poly(renamed("T", 1), x => x)),
          );
        },
      ),
    ],
  );
};

/* Type variables that share written names. */
let shadowing_pool =
  TyVar.[
    of_written("T"),
    TyVar_Util.renamed("T", 1),
    TyVar_Util.renamed("T", 2),
    of_written("T1"),
    of_written("U"),
    TyVar_Util.renamed("U", 1),
  ];

/* Types over shadowing_pool: arrows and binders, any of which may shadow. */
let gen_shadowing: QCheck.Gen.t(Typ.t) =
  QCheck.Gen.(
    sized_size(
      int_range(0, 7),
      fix((self, n) => {
        let var = map(x => Var(x) |> Typ.temp, oneof_list(shadowing_pool));
        let binder = (mk, n) =>
          map2(
            (x, body) => mk(Var(x) |> TPat.temp, body) |> Typ.temp,
            oneof_list(shadowing_pool),
            self(n - 1),
          );
        n <= 0
          ? var
          : oneof_weighted([
              (2, var),
              (
                3,
                map2(
                  (t1, t2) => Arrow(t1, t2) |> Typ.temp,
                  self(n / 2),
                  self(n / 2),
                ),
              ),
              (4, binder((tp, body): Typ.term => Poly(tp, body), n)),
              (1, binder((tp, body): Typ.term => Rec(tp, body), n)),
            ]);
      }),
    )
  );

/* A variable where it occurs in a type. */
type reference = {
  id: Id.t,
  var: TyVar.t,
  /* The binder of the type it refers to, the nth, if one binds it. */
  binder: option(int),
  /* The binder its written name refers to, read there. */
  read: option(int),
};

/* The variables of a type gen_shadowing gives, in order. */
let references = (ty: Typ.t): list(reference) => {
  let binders = ref(0);
  let rec go = (bound: list((TyVar.t, int)), ty: Typ.t): list(reference) => {
    let under = (tp: TPat.t, body) => {
      binders := binders^ + 1;
      go(
        Option.to_list(TPat.tyvar_of_utpat(tp))
        |> List.map(~f=x => (x, binders^))
        |> List.append(_, bound),
        body,
      );
    };
    switch (IdTagged.term_of(ty)) {
    | Var(var) => [
        {
          id: Typ.rep_id(ty),
          var,
          binder: List.Assoc.find(bound, var, ~equal=TyVar.equal),
          read:
            List.Assoc.find(bound, var, ~equal=(x, y) =>
              String.equal(TyVar.written(x), TyVar.written(y))
            ),
        },
      ]
    | Arrow(t1, t2) =>
      let left = go(bound, t1);
      left @ go(bound, t2);
    | Poly(tp, body)
    | Rec(tp, body) => under(tp, body)
    | Unknown(
        Hole(Invalid(_) | EmptyHole | MultiHole(_)) | SynSwitch | Internal,
      )
    | Atom(_)
    | DrvQuoteTy(_)
    | ExplicitNonlabel
    | Label(_)
    | ProofOf(_)
    | Parens(_)
    | Projector(_)
    | List(_)
    | TupLabel(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | Sum(_)
    | Prod(_)
    | Sig(_)
    | Splice(_) => fail("not generated: " ++ Typ.show(ty))
    };
  };
  go([], ty);
};

/* Typ.written_apart renames for printing only, so read by name the printed
   type must bind as the type did: each variable has the binder it had, or
   none, and a variable no binder in the type binds keeps its written name,
   since what is in scope where the type is read is not known. */
let written_apart_tests = {
  /* What each variable in [ty] refers to, in order: `#n` for the nth
     binder of [ty], or its written name where no binder binds it. */
  let refers_to = (ty: Typ.t): list(string) =>
    List.map(references(ty), ~f=({ var, binder, _ }) =>
      switch (binder) {
      | Some(n) => "#" ++ Int.to_string(n)
      | None => TyVar.written(var)
      }
    );
  (
    "Typ.written_apart",
    [
      QCheck_alcotest.to_alcotest(
        QCheck.Test.make(
          ~name=
            "printed apart, every name refers to what it did, and one bound outside keeps its name",
          ~count=5000,
          QCheck.make(~print=Typ.show, gen_shadowing),
          ty =>
          List.equal(
            String.equal,
            refers_to(ty),
            refers_to(Typ.written_apart(ty)),
          )
        ),
      ),
    ],
  );
};

let show_vars_in_tests = {
  let same_written = (x, y) =>
    String.equal(TyVar.written(x), TyVar.written(y));
  /* Every name of the pool bound, in its order: a written name means the
     last of the pool written so. */
  let ctx =
    List.fold(shadowing_pool, ~init=Ctx.empty, ~f=(ctx, name) =>
      Ctx.extend_tvar(
        ctx,
        {
          name,
          id: Id.mk(),
          kind: Abstract,
        },
      )
    );
  let means_in_ctx = (x: TyVar.t): bool =>
    Option.equal(
      TyVar.equal,
      List.find(List.rev(shadowing_pool), ~f=same_written(x)),
      Some(x),
    );
  /* Whether a variable's written name, read where it is, refers to what
     the variable does. */
  let reads_as_itself = ({ var, binder, read, _ }) =>
    switch (binder, read) {
    | (Some(n), Some(m)) => n == m
    | (None, None) => means_in_ctx(var)
    | (Some(_), None)
    | (None, Some(_)) => false
    };
  let same_binding = (a, b) =>
    Option.equal(Int.equal, a.binder, b.binder)
    && (Option.is_some(a.binder) || TyVar.equal(a.var, b.var));
  /* Each variable of [ty], shown where ctx is in scope, with its tag.
     None if one is not shown. */
  let tags = (ty: Typ.t): option(list((reference, option(string)))) => {
    let (ty, shown) = Typ.show_vars_in(~ctx, [ty], ty);
    List.map(references(ty), ~f=var =>
      Id.Map.find(shown, var.id)
      |> Option.map(~f=(shown: Typ.shown_var) => (var, shown.tag))
    )
    |> Option.all;
  };
  let property = (name, gen, holds) =>
    QCheck_alcotest.to_alcotest(
      QCheck.Test.make(
        ~name, ~count=2000, QCheck.make(~print=Typ.show, gen), ty =>
        switch (tags(ty)) {
        | Some(tags) => holds(tags)
        | None => false
        }
      ),
    );
  (
    "Typ.show_vars_in",
    [
      property(
        "a name is tagged exactly where, read as written, it would mean another binding",
        gen_shadowing,
        List.for_all(~f=((var, tag)) =>
          Bool.equal(Option.is_none(tag), reads_as_itself(var))
        ),
      ),
      /* Beside a copy of itself, each binder of a type has a twin of its
         name. */
      property(
        "beside a copy of the type, names tagged alike under one written name are one binding",
        QCheck.Gen.map(ty => Arrow(ty, ty) |> Typ.temp, gen_shadowing),
        tags => {
          let tagged =
            List.filter_map(tags, ~f=((var, tag)) =>
              Option.map(tag, ~f=tag => (var, tag))
            );
          List.for_all(tagged, ~f=((a, tag_a)) =>
            List.for_all(tagged, ~f=((b, tag_b)) =>
              !same_written(a.var, b.var)
              || Bool.equal(String.equal(tag_a, tag_b), same_binding(a, b))
            )
          );
        },
      ),
    ],
  );
};

let diff_tests = (
  "Typ.diff",
  [
    QCheck_alcotest.to_alcotest(
      QCheck.Test.make(
        ~name="diff identity",
        ~count=1000,
        QCheck_Util.arb_typ(~minimal_idents=true, 7),
        typ =>
        List.is_empty(Typ.diff(typ, typ))
      ),
    ),
    test_case(
      "diff root different atom types",
      `Quick,
      () => {
        let int_typ = Typ.fresh(Atom(Atom.Int));
        let float_typ = Typ.fresh(Atom(Atom.Float));
        let expected = [Typ.rep_id(float_typ)];
        check(
          list(testable_id),
          "diff on different atom types",
          expected,
          Typ.diff(int_typ, float_typ),
        );
      },
    ),
    test_case(
      "diff Unknown on the dynamic side",
      `Quick,
      () => {
        /* Runtime can know less than statics -- a closure's domain reads as
           `?` -- and what it did not supply is not marked. */
        let int_typ = Typ.fresh(Atom(Atom.Int));
        let unknown = Typ.fresh(Unknown(Internal));
        check(
          list(testable_id),
          "`?` against a concrete type marks nothing",
          [],
          Typ.diff(int_typ, unknown),
        );
        check(
          list(testable_id),
          "and nothing inside an arrow either",
          [],
          Typ.diff(
            Typ.fresh(Arrow(int_typ, int_typ)),
            Typ.fresh(Arrow(unknown, int_typ)),
          ),
        );
      },
    ),
    test_case(
      "diff arrow different codomain",
      `Quick,
      () => {
        let int_typ = Typ.fresh(Atom(Atom.Int));
        let float_typ = Typ.fresh(Atom(Atom.Float));
        let arrow1 = Typ.fresh(Arrow(int_typ, int_typ));
        let arrow2 = Typ.fresh(Arrow(int_typ, float_typ));
        let expected = [Typ.rep_id(float_typ)];
        check(
          list(testable_id),
          "diff on arrows with different codomains",
          expected,
          Typ.diff(arrow1, arrow2),
        );
      },
    ),
    test_case(
      "diff list different element",
      `Quick,
      () => {
        let int_typ = Typ.fresh(Atom(Atom.Int));
        let float_typ = Typ.fresh(Atom(Atom.Float));
        let list1 = Typ.fresh(List(int_typ));
        let list2 = Typ.fresh(List(float_typ));
        let expected = [Typ.rep_id(float_typ)];
        check(
          list(testable_id),
          "diff on lists with different elements",
          expected,
          Typ.diff(list1, list2),
        );
      },
    ),
    test_case(
      "diff arrow different domain",
      `Quick,
      () => {
        let int_typ = Typ.fresh(Atom(Atom.Int));
        let float_typ = Typ.fresh(Atom(Atom.Float));
        let string_typ = Typ.fresh(Atom(Atom.String));
        let arrow1 = Typ.fresh(Arrow(int_typ, string_typ));
        let arrow2 = Typ.fresh(Arrow(float_typ, string_typ));
        let expected = [Typ.rep_id(float_typ)];
        check(
          list(testable_id),
          "diff on arrows with different domains",
          expected,
          Typ.diff(arrow1, arrow2),
        );
      },
    ),
    test_case(
      "(Int, a) ~ (Int, String)",
      `Quick,
      () => {
        let int_typ = Typ.fresh(Atom(Atom.Int));
        let string_typ = Typ.fresh(Atom(Atom.String));
        let var_a = Typ.fresh(Var(TyVar.of_written("a")));
        let expected = [Typ.rep_id(string_typ)];
        check(
          list(testable_id),
          "diff on (Int, a) ~ (Int, String)",
          expected,
          Typ.diff(
            Typ.fresh(Prod([int_typ, var_a])),
            Typ.fresh(Prod([int_typ, string_typ])),
          ),
        );
      },
    ),
    test_case(
      "diff var different names",
      `Quick,
      () => {
        let var1 = Typ.fresh(Var(TyVar.of_written("x")));
        let var2 = Typ.fresh(Var(TyVar.of_written("y")));
        let expected = [Typ.rep_id(var2)];
        check(
          list(testable_id),
          "diff on vars with different names",
          expected,
          Typ.diff(var1, var2),
        );
      },
    ),
    test_case(
      "Recursive types with same tpat and type",
      `Quick,
      () => {
        let tpat_x = TPat.fresh(Var(TyVar.of_written("x")));
        let var_x = Typ.fresh(Var(TyVar.of_written("x")));
        let rec1 = Typ.fresh(Rec(tpat_x, var_x));
        let rec2 = Typ.fresh(Rec(tpat_x, var_x));
        let expected = [];
        check(
          list(testable_id),
          "diff on recursive types with same tpats",
          expected,
          Typ.diff(rec1, rec2),
        );
      },
    ),
    test_case(
      "Recursive types with different tpats",
      `Quick,
      () => {
        let rec1 =
          Typ.fresh(
            Rec(
              TPat.fresh(Var(TyVar.of_written("x"))),
              Typ.fresh(Var(TyVar.of_written("x"))),
            ),
          );
        let tpat_y = TPat.fresh(Var(TyVar.of_written("y")));
        let var_y = Typ.fresh(Var(TyVar.of_written("y")));
        let rec2 = Typ.fresh(Rec(tpat_y, var_y));

        let expected = [
          TPat.rep_id(tpat_y),
          Typ.rep_id(var_y),
          Typ.rep_id(rec2),
        ];
        check(
          list(testable_id),
          "diff on recursive types with different tpats",
          expected,
          Typ.diff(rec1, rec2),
        );
      },
    ),
    test_case(
      "diff Var alias expanded on right side",
      `Quick,
      () => {
        let ctx =
          Ctx.extend_tvar(
            Ctx.empty,
            {
              name: TyVar.of_written("MyList"),
              id: Id.mk(),
              kind: Singleton(Typ.fresh(List(Typ.fresh(Atom(Atom.Int))))),
            },
          );
        let static_typ = Typ.fresh(List(Typ.fresh(Atom(Atom.Int))));
        let dynamic_typ = Typ.fresh(Var(TyVar.of_written("MyList")));
        check(
          list(testable_id),
          "alias on right expands to same type",
          [],
          Typ.diff(~ctx, static_typ, dynamic_typ),
        );
      },
    ),
    test_case(
      "diff Var alias on right with partial diff",
      `Quick,
      () => {
        let ctx =
          Ctx.extend_tvar(
            Ctx.empty,
            {
              name: TyVar.of_written("Pair"),
              id: Id.mk(),
              kind:
                Singleton(
                  Typ.fresh(
                    Prod([
                      Typ.fresh(Atom(Atom.Int)),
                      Typ.fresh(Atom(Atom.Bool)),
                    ]),
                  ),
                ),
            },
          );
        let string_typ = Typ.fresh(Atom(Atom.String));
        let static_typ =
          Typ.fresh(Prod([Typ.fresh(Atom(Atom.Int)), string_typ]));
        let dynamic_typ = Typ.fresh(Var(TyVar.of_written("Pair")));
        /* The Bool in Pair's expansion differs from String, so the alias
           differs -- but it prints as the single token `Pair`, so the ids
           are that node's, not the expansion's, which appear nowhere. */
        check(
          list(testable_id),
          "a differing alias marks its own token",
          [Typ.rep_id(dynamic_typ)],
          Typ.diff(~ctx, static_typ, dynamic_typ),
        );
      },
    ),
    test_case(
      "diff both sides parenthesized",
      `Quick,
      () => {
        /* Preparing for printing parenthesizes both sides. The wrapped node is
           wholly replaced, so the parens go with it. */
        let int_typ = Typ.fresh(Atom(Atom.Int));
        let dynamic_typ = Typ.fresh(Parens(int_typ));
        check(
          list(testable_id),
          "parens around a replaced node are marked with it",
          [Typ.rep_id(dynamic_typ), Typ.rep_id(int_typ)],
          Typ.diff(
            Typ.fresh(Parens(Typ.fresh(Var(TyVar.of_written("a"))))),
            dynamic_typ,
          ),
        );
      },
    ),
    test_case(
      "diff terminates on a cyclic alias chain",
      `Quick,
      () => {
        /* `type A = B in type B = A` -- neither side is self-referential, so
           TyAlias wraps neither in a Rec, and nothing but expanded_aliases
           stops diff following the chain forever. */
        let a_body = Typ.fresh(Var(TyVar.of_written("B")));
        let b_body = Typ.fresh(Var(TyVar.of_written("A")));
        let extend = (ctx, name, kind) =>
          Ctx.extend_tvar(
            ctx,
            {
              name: TyVar.of_written(name),
              id: Id.mk(),
              kind,
            },
          );
        let ctx =
          Ctx.empty
          |> extend(_, "A", Singleton(a_body))
          |> extend(_, "B", Singleton(b_body));
        let int_typ = Typ.fresh(Atom(Atom.Int));
        check(
          list(testable_id),
          "an unexpandable alias on the left marks the whole right side",
          [Typ.rep_id(int_typ)],
          Typ.diff(~ctx, Typ.fresh(Var(TyVar.of_written("A"))), int_typ),
        );
        let var_a = Typ.fresh(Var(TyVar.of_written("A")));
        check(
          list(testable_id),
          "on the right, the alias token's own id",
          [Typ.rep_id(var_a)],
          Typ.diff(~ctx, Typ.fresh(List(int_typ)), var_a),
        );
      },
    ),
    test_case(
      "diff terminates on a cyclic alias chain through parens",
      `Quick,
      () => {
        /* `type A = (B) in type B = (A)` -- the same cycle with a node that
           carries no meaning of its own in the way. */
        let extend = (ctx, name, kind) =>
          Ctx.extend_tvar(
            ctx,
            {
              name: TyVar.of_written(name),
              id: Id.mk(),
              kind,
            },
          );
        let ctx =
          Ctx.empty
          |> extend(
               _,
               "A",
               Singleton(
                 Typ.fresh(Parens(Typ.fresh(Var(TyVar.of_written("B"))))),
               ),
             )
          |> extend(
               _,
               "B",
               Singleton(
                 Typ.fresh(Parens(Typ.fresh(Var(TyVar.of_written("A"))))),
               ),
             );
        let int_typ = Typ.fresh(Atom(Atom.Int));
        check(
          list(testable_id),
          "an unexpandable alias on the left marks the whole right side",
          [Typ.rep_id(int_typ)],
          Typ.diff(~ctx, Typ.fresh(Var(TyVar.of_written("A"))), int_typ),
        );
      },
    ),
    test_case(
      "diff Sum missing constructor in dynamic",
      `Quick,
      () => {
        let ann = ConstructorMap.empty_variant_ann;
        let static_typ =
          Typ.fresh(
            Sum([
              ConstructorMap.Variant("None", ann, None),
              ConstructorMap.Variant(
                "Some",
                ann,
                Some(Typ.fresh(Atom(Atom.Int))),
              ),
            ]),
          );
        let some_int = Typ.fresh(Atom(Atom.Int));
        let dynamic_typ =
          Typ.fresh(
            Sum([ConstructorMap.Variant("Some", ann, Some(some_int))]),
          );
        /* A constructor missing on the right makes the whole Sum different. */
        check(
          slist(testable_id, Id.compare),
          "missing constructor marks all dynamic IDs",
          [Typ.rep_id(dynamic_typ), Typ.rep_id(some_int)],
          Typ.diff(static_typ, dynamic_typ),
        );
      },
    ),
    test_case(
      "diff Sum extra constructor in dynamic",
      `Quick,
      () => {
        let ann = ConstructorMap.empty_variant_ann;
        let b_id = Id.mk();
        let ann_with_id = ConstructorMap.mk_variant_ann(~ids=[b_id], ());
        let static_typ =
          Typ.fresh(Sum([ConstructorMap.Variant("A", ann, None)]));
        let dynamic_typ =
          Typ.fresh(
            Sum([
              ConstructorMap.Variant("A", ann, None),
              ConstructorMap.Variant("B", ann_with_id, None),
            ]),
          );
        /* B is extra on the right, so its variant_ann id is in the diff. */
        check(
          list(testable_id),
          "extra constructor produces diff",
          [b_id],
          Typ.diff(static_typ, dynamic_typ),
        );
      },
    ),
    test_case(
      "diff Sum same constructors no diff",
      `Quick,
      () => {
        let ann = ConstructorMap.empty_variant_ann;
        let static_typ =
          Typ.fresh(
            Sum([
              ConstructorMap.Variant("A", ann, None),
              ConstructorMap.Variant("B", ann, None),
            ]),
          );
        let dynamic_typ =
          Typ.fresh(
            Sum([
              ConstructorMap.Variant("A", ann, None),
              ConstructorMap.Variant("B", ann, None),
            ]),
          );
        check(
          list(testable_id),
          "same constructors produce no diff",
          [],
          Typ.diff(static_typ, dynamic_typ),
        );
      },
    ),
  ],
);

let meet_rec_binder_tests = {
  module F = IdTagged.FreshGrammar;
  let ctx = Builtins.ctx_init(None);
  let rec_ = (x, body) => F.Typ.rec_(F.TPat.var(x), body(F.Typ.var(x)));
  let poly = (x, body) => F.Typ.poly(F.TPat.var(x), body(F.Typ.var(x)));
  let case = (name, ty1, ty2, expected) =>
    test_case(name, `Quick, () =>
      check(option(typ), name, expected, Typ.meet(ctx, ty1, ty2))
    );
  /* With `x` and `b` aliases of Int, a free `x` or `b` is Int, and must not
     become the other type's bound variable; nor must the `b` that `is_b`
     is an alias of, when `is_b` is read under a binder named `b`. Each pair
     is met both ways. */
  let binder_capture_cases = {
    let ctx =
      List.fold_left(["x", "b"], ~init=ctx, ~f=(ctx, name) =>
        Ctx.extend_alias(
          ctx,
          TyVar.of_written(name),
          Id.invalid,
          F.Typ.int(),
        )
      )
      |> Ctx.extend_alias(
           _,
           TyVar.of_written("is_b"),
           Id.invalid,
           F.Typ.var("b"),
         );
    let consistent = (name, ty1, ty2, expected) =>
      test_case(name, `Quick, () =>
        List.iter([(ty1, ty2), (ty2, ty1)], ~f=((ty1, ty2)) =>
          check(
            bool,
            name,
            expected,
            Option.is_some(Typ.meet(ctx, ty1, ty2)),
          )
        )
      );
    let hole_rec = body => F.Typ.rec_(F.TPat.empty_hole(), body);
    [
      consistent(
        "a name free beside a hole binder is not the other's bound variable",
        rec_("x", x => F.Typ.prod([x, F.Typ.int()])),
        hole_rec(F.Typ.prod([F.Typ.var("x"), F.Typ.int()])),
        false,
      ),
      consistent(
        "renaming to the other binder captures no free name",
        rec_("b", b => F.Typ.prod([b, b])),
        rec_("a", a => F.Typ.prod([a, F.Typ.var("b")])),
        false,
      ),
      consistent(
        "a free name meets what it stands for",
        rec_("b", b => F.Typ.prod([b, F.Typ.int()])),
        rec_("a", a => F.Typ.prod([a, F.Typ.var("b")])),
        true,
      ),
      consistent(
        "a polymorphic identity is not a function returning a free name",
        poly("b", b => F.Typ.arrow(b, b)),
        poly("a", a => F.Typ.arrow(a, F.Typ.var("b"))),
        false,
      ),
      consistent(
        "a name free beside a hole type binder is not the other's bound variable",
        poly("x", x => F.Typ.prod([x, F.Typ.int()])),
        F.Typ.poly(
          F.TPat.empty_hole(),
          F.Typ.prod([F.Typ.var("x"), F.Typ.int()]),
        ),
        false,
      ),
      consistent(
        "an alias of a binder's name is not that binder's variable",
        poly("b", b => F.Typ.arrow(b, b)),
        poly("a", a => F.Typ.arrow(a, F.Typ.var("is_b"))),
        false,
      ),
      consistent(
        "an alias of a binder's name is still its definition under the binder",
        rec_("b", b => F.Typ.prod([b, F.Typ.int()])),
        rec_("a", a => F.Typ.prod([a, F.Typ.var("is_b")])),
        true,
      ),
      consistent(
        "an alias of the name both binders share is neither's variable",
        poly("b", b => F.Typ.arrow(b, b)),
        poly("b", b => F.Typ.arrow(b, F.Typ.var("is_b"))),
        false,
      ),
      consistent(
        "a polymorphic type meets a hole type binder over an unknown body",
        poly("a", a => F.Typ.arrow(a, a)),
        F.Typ.poly(F.TPat.empty_hole(), F.Typ.unknown(Internal)),
        true,
      ),
    ];
  };
  (
    "Typ.meet on recursive and polymorphic types",
    [
      case(
        "differently named binders are the same variable",
        rec_("a", a => F.Typ.prod([a, F.Typ.int()])),
        rec_("b", b => F.Typ.prod([b, F.Typ.int()])),
        Some(rec_("a", a => F.Typ.prod([a, F.Typ.int()]))),
      ),
      case(
        "a recursive occurrence is not a hole",
        rec_("a", a => F.Typ.prod([a, F.Typ.int()])),
        rec_("b", _ => F.Typ.prod([F.Typ.bool(), F.Typ.int()])),
        None,
      ),
    ]
    @ binder_capture_cases,
  );
};

let alias_def =
  testable(
    Fmt.using(Typ.show_alias_def, Fmt.string),
    (a: Typ.alias_def, b: Typ.alias_def) =>
    switch (a, b) {
    | (Plain, Plain) => true
    | (Recursive(a), Recursive(b)) => Typ.fast_equal(a, b)
    | (Plain | Recursive(_), _) => false
    }
  );

let recursive_def_tests = {
  module F = IdTagged.FreshGrammar;
  let int_and = ty => F.Typ.prod([F.Typ.int(), ty]);
  let case = (name, alias, def, expected) =>
    test_case(name, `Quick, () =>
      check(
        alias_def,
        name,
        expected,
        Typ.recursive_def(F.TPat.var(alias), def),
      )
    );
  (
    "Typ.recursive_def",
    [
      case(
        "a definition not mentioning the alias is plain",
        "T",
        int_and(F.Typ.int()),
        Typ.Plain,
      ),
      case(
        "a definition mentioning the alias is recursive, as written",
        "T",
        int_and(F.Typ.var("T")),
        Typ.Recursive(
          F.Typ.rec_(F.TPat.var("T"), int_and(F.Typ.var("T"))),
        ),
      ),
      case(
        "a definition mentioning the alias only through a projection is recursive, as written",
        "M",
        F.Typ.prod([
          F.Typ.tup_label(
            F.Typ.label("T"),
            F.Typ.prod_projection(F.Typ.var("M"), F.Typ.label("T")),
          ),
        ]),
        Typ.Recursive(
          F.Typ.rec_(
            F.TPat.var("M"),
            F.Typ.prod([
              F.Typ.tup_label(
                F.Typ.label("T"),
                F.Typ.prod_projection(F.Typ.var("M"), F.Typ.label("T")),
              ),
            ]),
          ),
        ),
      ),
      case(
        "the alias alone is the non-contractive recursive type",
        "T",
        F.Typ.var("T"),
        Typ.Recursive(F.Typ.rec_(F.TPat.var("T"), F.Typ.var("T"))),
      ),
      case(
        "the alias in parentheses is the non-contractive recursive type",
        "T",
        F.Typ.parens(F.Typ.var("T")),
        Typ.Recursive(F.Typ.rec_(F.TPat.var("T"), F.Typ.var("T"))),
      ),
      test_case(
        "the recursive type is bound by the alias itself",
        `Quick,
        () => {
          let alias = F.TPat.var("T");
          let loop =
            switch (Typ.recursive_def(alias, F.Typ.var("T"))) {
            | Recursive(ty) => Typ.non_contractive(ty)
            | Plain => None
            };
          check(
            option(testable_id),
            "the loop's binder is the alias's",
            Some(TPat.rep_id(alias)),
            Option.map(loop, ~f=TPat.rep_id),
          );
        },
      ),
    ],
  );
};

let unroll_tests = {
  module F = IdTagged.FreshGrammar;
  let x = F.TPat.var("x");
  let y = F.TPat.var("y");
  let int_list = F.Typ.rec_(x, F.Typ.prod([F.Typ.int(), F.Typ.var("x")]));
  let case = (name, expected, ty) =>
    test_case(name, `Quick, () =>
      check(option(typ), name, expected, Typ.unroll(ty))
    );
  (
    "Typ.unroll",
    [
      case(
        "a productive type unrolls one level",
        Some(F.Typ.prod([F.Typ.int(), int_list])),
        int_list,
      ),
      case(
        "a self-loop has no unrolling",
        None,
        F.Typ.rec_(x, F.Typ.var("x")),
      ),
      case(
        "binders around a self-loop have no unrolling",
        None,
        F.Typ.rec_(x, F.Typ.rec_(y, F.Typ.var("x"))),
      ),
      case(
        "a self-loop in parentheses has no unrolling",
        None,
        F.Typ.rec_(x, F.Typ.parens(F.Typ.var("x"))),
      ),
      case(
        "a self-loop under a binder with a hole has no unrolling",
        None,
        F.Typ.rec_(x, F.Typ.rec_(F.TPat.empty_hole(), F.Typ.var("x"))),
      ),
      case(
        "a self-loop under a projector has no unrolling",
        None,
        F.Typ.rec_(
          x,
          F.Typ.projector(
            {
              kind: Fold,
              model: "",
            },
            F.Typ.var("x"),
          ),
        ),
      ),
      case(
        "a self-loop under a non-label has no unrolling",
        None,
        F.Typ.rec_(
          x,
          F.Typ.tup_label(F.Typ.explicit_non_label(), F.Typ.var("x")),
        ),
      ),
      {
        let inner =
          F.Typ.rec_(y, F.Typ.prod([F.Typ.var("x"), F.Typ.var("y")]));
        let outer = F.Typ.rec_(x, F.Typ.prod([F.Typ.var("x"), inner]));
        case(
          "nested binders unroll to the first non-Rec head",
          Some(
            F.Typ.prod([
              outer,
              F.Typ.rec_(y, F.Typ.prod([outer, F.Typ.var("y")])),
            ]),
          ),
          F.Typ.rec_(x, inner),
        );
      },
      case(
        "a binder with a hole unrolls to its body",
        Some(F.Typ.prod([F.Typ.int(), int_list])),
        F.Typ.rec_(
          x,
          F.Typ.rec_(
            F.TPat.empty_hole(),
            F.Typ.prod([F.Typ.int(), F.Typ.var("x")]),
          ),
        ),
      ),
      case(
        "a non-recursive type is unchanged",
        Some(F.Typ.int()),
        F.Typ.int(),
      ),
    ],
  );
};

let meet_rec_tests = {
  module F = IdTagged.FreshGrammar;
  let ctx = Builtins.ctx_init(None);
  let t = F.TPat.var("T");
  let unknown = () => F.Typ.unknown(Internal);
  let rec_prod = F.Typ.rec_(t, F.Typ.prod([F.Typ.var("T"), F.Typ.int()]));
  let rec_prod_with_unknown =
    F.Typ.rec_(t, F.Typ.prod([unknown(), F.Typ.var("T")]));
  let case = (name, ctx, ty1, ty2, expected) =>
    test_case(name, `Quick, () =>
      check(option(typ), name, expected, Typ.meet(ctx, ty1, ty2))
    );
  (
    "Typ.meet through recursive types",
    [
      case(
        "a recursive type meets the shape of its unrolling as itself",
        ctx,
        rec_prod,
        F.Typ.prod([unknown(), F.Typ.int()]),
        Some(rec_prod),
      ),
      case(
        "on either side",
        ctx,
        F.Typ.prod([unknown(), F.Typ.int()]),
        rec_prod,
        Some(rec_prod),
      ),
      case(
        "a more precise other side gives the meet of the unrolling",
        ctx,
        rec_prod_with_unknown,
        F.Typ.prod([F.Typ.int(), unknown()]),
        Some(F.Typ.prod([F.Typ.int(), rec_prod_with_unknown])),
      ),
      case(
        "a shape the unrolling does not have meets nothing",
        ctx,
        rec_prod,
        F.Typ.bool(),
        None,
      ),
      case(
        "a self-loop meets nothing",
        ctx,
        F.Typ.rec_(F.TPat.var("x"), F.Typ.var("x")),
        F.Typ.int(),
        None,
      ),
      case(
        "through the alias name",
        Ctx.extend_alias(ctx, TyVar.of_written("T"), Id.invalid, rec_prod),
        F.Typ.var("T"),
        F.Typ.prod([unknown(), F.Typ.int()]),
        Some(F.Typ.var("T")),
      ),
    ],
  );
};

/* Pairs that regenerate themselves when unrolled: the comparison must come
   back to a pair it has seen and stop there. */
let meet_out_of_phase_tests = {
  module F = IdTagged.FreshGrammar;
  let ctx = Builtins.ctx_init(None);
  let b = F.TPat.var("b");
  /* rec b -> Int -> Int -> b */
  let two_step =
    F.Typ.rec_(
      b,
      F.Typ.arrow(F.Typ.int(), F.Typ.arrow(F.Typ.int(), F.Typ.var("b"))),
    );
  let consistent = (name, ty1, ty2, expected) =>
    test_case(name, `Quick, () =>
      check(bool, name, expected, Option.is_some(Typ.meet(ctx, ty1, ty2)))
    );
  (
    "Typ.meet on out-of-phase recursive types",
    [
      consistent(
        "a recursive type against its other phase is consistent",
        two_step,
        F.Typ.arrow(F.Typ.int(), two_step),
        true,
      ),
      consistent(
        "on either side",
        F.Typ.arrow(F.Typ.int(), two_step),
        two_step,
        true,
      ),
      consistent(
        "a mismatch in the other phase is found",
        two_step,
        F.Typ.arrow(F.Typ.bool(), two_step),
        false,
      ),
    ],
  );
};

/* Typ.is_syn_switch is true only for a bare Unknown(SynSwitch); unlike
   Typ.is_syn it does not look through Parens, TupLabel or Projector. */
let is_syn_switch_tests = {
  let syn = Typ.temp(Unknown(SynSwitch): Typ.term);
  let case = (name, ty: Typ.term, expected) =>
    test_case(name, `Quick, () =>
      check(bool, name, expected, Typ.is_syn_switch(Typ.temp(ty)))
    );
  (
    "Typ.is_syn_switch",
    [
      case("bare SynSwitch", Unknown(SynSwitch), true),
      case("hole", Unknown(Hole(EmptyHole)), false),
      case("internal", Unknown(Internal), false),
      case("int", Atom(Atom.Int), false),
      case("parenthesized SynSwitch", Parens(syn), false),
      case(
        "labeled SynSwitch",
        TupLabel(Typ.temp(Label("a"): Typ.term), syn),
        false,
      ),
      case(
        "SynSwitch under a projector",
        Projector(
          {
            kind: ProjectorKind.Fold,
            model: "",
          },
          syn,
        ),
        false,
      ),
    ],
  );
};

let tests = [
  meet_tests,
  normalize_binder_tests,
  up_to_aliases_tests,
  meet_rec_binder_tests,
  meet_rec_tests,
  meet_out_of_phase_tests,
  fast_equal_tests,
  sig_tests,
  cyclic_path_tests,
  coercion_tests,
  sig_paths_tests,
  alias_cycle_tests,
  unshadow_tests,
  written_apart_tests,
  show_vars_in_tests,
  diff_tests,
  recursive_def_tests,
  unroll_tests,
  is_syn_switch_tests,
];
