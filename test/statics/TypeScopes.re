open Language;
module G = IdTagged.FreshGrammar;

/* Programs about which type a name means: aliases, `typfun`s, constructors and
   modules that shadow each other, drawn from few names, also in the propositions
   of `proof_of` types. Each name used as a type is declared above its use, but
   for [free], which an annotation quantifies and nothing declares: so a
   declaration of any of [names] above a program captures nothing in it. */

let names = ["a", "n", "M"];
let free = "q";

type scope = {
  /* What can be written as a type. */
  types: list(string),
  /* The modules with a type member T. */
  with_t: list(string),
  /* The names of values and modules. */
  values: list(string),
  /* The parameters of the functions around. */
  params: list(string),
  /* The binders of the `typfun`s around. */
  binders: list(TPat.t),
};

let nothing_declared = {
  types: [],
  with_t: [],
  values: [],
  params: [],
  binders: [],
};

let var = (x: string): Typ.t => G.Typ.var(x);
let polymorphic: Typ.t =
  G.Typ.poly(G.TPat.var(free), G.Typ.arrow(var(free), var(free)));
let is_ctr = Token.is_ctr;

/* The outer parameter is used at the inner binder's type. Reusing a
   binder id here must not make those two types agree. */
let nested_binders = (~outer, ~inner, name) => {
  let bind = (tp, x, body) =>
    G.Exp.typ_fun(
      tp,
      G.Exp.fn(G.Pat.asc(G.Pat.var(x), var(name)), body, None, None),
      None,
    );
  bind(
    outer,
    "x",
    bind(inner, "y", G.Exp.asc(G.Exp.var("x"), var(name))),
  );
};

/* [copies]: whether a `typfun` may have the very binder of one around it, as a
   copy of an expression that a step puts into the expression has. */
let gen_program = (~copies: bool): QCheck.Gen.t(Exp.t) => {
  open QCheck.Gen;
  let rec typ = (scope, fuel) =>
    oneof_weighted(
      [(1, return(G.Typ.int())), (1, return(G.Typ.bool()))]
      @ (
        List.is_empty(scope.types)
          ? [] : [(6, map(var, oneof_list(scope.types)))]
      )
      @ (
        List.is_empty(scope.with_t)
          ? []
          : [
            (
              2,
              map(
                m => G.Typ.prod_projection(var(m), G.Label.label("T")),
                oneof_list(scope.with_t),
              ),
            ),
          ]
      )
      @ (
        fuel == 0
          ? []
          : [
            (1, map(t => G.Typ.list(t), typ(scope, fuel - 1))),
            /* A signature, as a proposition's declarations may give one. */
            (
              1,
              map(
                t =>
                  IdTagged.fresh(
                    Sig(
                      Open([G.Sig.sig_let(G.Pat.asc(G.Pat.var("x"), t))]),
                    ): Typ.term,
                  ),
                typ(scope, fuel - 1),
              ),
            ),
            (
              1,
              map2(
                (t1, t2) => G.Typ.arrow(t1, t2),
                typ(scope, fuel - 1),
                typ(scope, fuel - 1),
              ),
            ),
          ]
      ),
    );
  let declare = (scope, x) => {
    ...scope,
    types: [x, ...scope.types],
    with_t: List.filter(scope.with_t, ~f=m => !String.equal(m, x)),
  };
  let annotated = (x, t) => G.Pat.asc(G.Pat.var(x), t);
  let hole = () => G.Exp.empty_hole();
  let rec exp = (scope, fuel): t(Exp.t) => {
    let leaf = {
      let* e =
        oneof([
          return(hole()),
          List.is_empty(scope.params)
            ? return(hole())
            : map(x => G.Exp.var(x), oneof_list(scope.params)),
        ]);
      let+ t = typ(scope, 1);
      G.Exp.asc(e, t);
    };
    let sub = scope => exp(scope, fuel / 2);
    let rest = scope => exp(scope, fuel - 1);
    fuel <= 0
      ? leaf
      : oneof_weighted([
          (1, leaf),
          (
            4,
            {
              let* x = oneof_list(names);
              /* One that a definition annotated with it is put under a
                 `typfun` for, or any other. */
              let* t =
                oneof_weighted([
                  (3, typ(scope, 1)),
                  (1, return(polymorphic)),
                ]);
              let+ e = rest(declare(scope, x));
              G.Exp.ty_alias(G.TPat.var(x), t, e);
            },
          ),
          (
            1,
            {
              let* x = oneof_list(names);
              let ctr = c =>
                ConstructorMap.Variant(
                  c,
                  {
                    ids: [Id.mk()],
                    secondary: ([], []),
                  },
                  None,
                );
              let+ e = rest(declare(scope, x));
              G.Exp.ty_alias(
                G.TPat.var(x),
                G.Typ.sum([ctr("M"), ctr("B")]),
                e,
              );
            },
          ),
          (
            3,
            {
              let* tp =
                oneof_weighted(
                  [(1, map(x => G.TPat.var(x), oneof_list(names)))]
                  @ (
                    !copies || List.is_empty(scope.binders)
                      ? [] : [(2, oneof_list(scope.binders))]
                  ),
                );
              let x = List.hd_exn(TPat.tyvars_of(tp)) |> TyVar.written;
              let* param = oneof_list(["y", "z"]);
              let within = {
                ...declare(scope, x),
                params: [param, ...scope.params],
                binders: [tp, ...scope.binders],
              };
              let* t = typ(within, 1);
              let+ e = rest(within);
              G.Exp.typ_fun(
                tp,
                G.Exp.fn(annotated(param, t), e, None, None),
                None,
              );
            },
          ),
          (
            3,
            {
              let* x = oneof_list(["n", "M"]);
              let* (annotation, def, has_t) = definition(scope, fuel);
              let+ e =
                rest({
                  ...scope,
                  with_t:
                    has_t
                      ? [x, ...scope.with_t]
                      : List.filter(scope.with_t, ~f=m => !String.equal(m, x)),
                  values: [x, ...scope.values],
                });
              if (is_ctr(x)) {
                let mp = G.MPat.var(x);
                G.Exp.module_exp(
                  Option.value_map(annotation, ~default=mp, ~f=t =>
                    G.MPat.asc(mp, t)
                  ),
                  def,
                  e,
                );
              } else {
                let p = G.Pat.var(x);
                G.Exp.let_(
                  Option.value_map(annotation, ~default=p, ~f=t =>
                    G.Pat.asc(p, t)
                  ),
                  def,
                  e,
                );
              };
            },
          ),
          (
            3,
            {
              let* e = sub(scope);
              let+ rest = rest(scope);
              G.Exp.let_(annotated("p", G.Typ.proof_of(e)), hole(), rest);
            },
          ),
          (
            1,
            map2(
              (e1, e2) => G.Exp.tuple([e1, e2]),
              sub(scope),
              sub(scope),
            ),
          ),
        ]);
  }
  /* What a module's name is bound to, its annotation, and whether it surely has a
     type member T. */
  and definition = (scope, fuel) => {
    let literal = x => {
      let* t = typ(scope, 1);
      /* Items that give no type, which the ones below are read past. */
      let+ before =
        oneof_weighted([
          (3, return([])),
          (1, return([G.Mod.mod_type(G.TPat.empty_hole(), t)])),
          (
            1,
            return([
              G.Mod.module_mod(
                G.MPat.var("M"),
                G.Exp.module_([G.Mod.mod_let(G.Pat.var("y"), hole())]),
              ),
            ]),
          ),
        ]);
      G.Exp.module_(
        before
        @ [
          G.Mod.mod_type(G.TPat.var("T"), t),
          G.Mod.mod_let(G.Pat.var("x"), x),
        ],
      );
    };
    let identity = G.Exp.fn(G.Pat.var("y"), G.Exp.var("y"), None, None);
    let quantified =
      G.Typ.prod_entries([
        G.Typ.labeled("x", G.Typ.arrow(var(free), var(free))),
      ]);
    oneof_weighted(
      [
        (1, return((None, G.Exp.int(1), false))),
        (
          3,
          {
            let* x = exp(scope, fuel / 2);
            let+ m = literal(x);
            (None, m, true);
          },
        ),
        (1, map(m => (Some(quantified), m, false), literal(identity))),
      ]
      /* Annotated with a name, which may be that of a polymorphic type. */
      @ (
        List.is_empty(scope.types)
          ? []
          : [
            (
              2,
              map2(
                (x, m) => (Some(var(x)), m, false),
                oneof_list(scope.types),
                literal(identity),
              ),
            ),
          ]
      )
      @ (
        List.is_empty(scope.values)
          ? []
          : [
            (
              3,
              map(
                x =>
                  (
                    None,
                    is_ctr(x) ? G.Exp.constructor(x, None) : G.Exp.var(x),
                    false,
                  ),
                oneof_list(scope.values),
              ),
            ),
          ]
      ),
    );
  };
  let nested = {
    let+ name = oneof_list(names);
    let outer = G.TPat.var(name);
    nested_binders(~outer, ~inner=copies ? outer : G.TPat.var(name), name);
  };
  oneof_weighted([
    (1, nested),
    (6, int_range(1, 9) >>= exp(nothing_declared)),
  ]);
};

let arb_program = (~copies=false, ()): QCheck.arbitrary(Exp.t) =>
  QCheck.make(gen_program(~copies), ~print=QCheck_Util.show_core_exp);
