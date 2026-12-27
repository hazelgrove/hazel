open Language;

/* Every generated occurrence has a fresh id. The callback types distinguish
   the sorts, even when their terms have the same name. Keep multiplicities:
   visiting one child twice must not make up for missing its sibling. */
[@deriving sexp_of]
type visit =
  | Node(Sexp.t)
  | Equals(Sexp.t)
  | Wrapper(Sexp.t);

/* We serialize the same tree for every choice of callbacks. A tag is
   immutable, so we can reuse its sexp across these comparisons. Each is marked,
   so that one that annotates no term is found too, wherever a form holds it. */
let annotation = {
  let tags = ObjectTable.create();
  (tag: IdTagged.IdTag.t) =>
    ObjectTable.find_or_add(tags, tag, () =>
      Sexp.List([
        Atom("tag"),
        switch (tag) {
        /* Keep fresh tags short, including in failure reports. */
        | { ids: [id], secondary: ([], []), incomplete: [], lexeme: None } =>
          Id.sexp_of_t(id)
        | _ => IdTagged.IdTag.sexp_of_t(tag)
        },
      ])
    );
};

/* The sexp deriver sees every field of every constructor. Look for annotated
   records anywhere in it, without knowing which forms have children.
   Any wrappers (at the root and in MultiHole) have no id of their own. */
let expected = (~wrapped, sexp) => {
  let visits = ref([]);
  let add = v => visits := [v, ...visits^];
  let rec walk: Sexp.t => unit =
    fun
    | List([List([Atom("term"), term]), List([Atom("annotation"), id])]) => {
        add(Node(id));
        walk(term);
      }
    | List([Atom("MultiHole"), List(pieces)]) =>
      List.iter(pieces, ~f=wrapper)
    /* A tag that annotates no term. Only a labeled entry has one, its `=`: any
       other that a form gets is wanted here, and so has to be visited. */
    | List([Atom("tag"), _]) as tag => add(Equals(tag))
    /* A sum's constructor name is presented as a type variable so its tile
       can be renamed along with the types. */
    | List([Atom("Variant"), _, ann, payload]) => {
        let { ConstructorMap.ids, _ } =
          ConstructorMap.variant_ann_of_sexp(ann);
        add(Node(annotation(IdTagged.IdTag.mk_internal(ids))));
        walk(payload);
      }
    /* Derivations have their own walk. The environment of a closure or
       fixpoint and the cached type of a constructor are runtime metadata.
       Each is matched with just the fields it has, so that a field added to one
       is looked into. */
    | List([Atom("Drv"), _])
    | List([Atom("DrvQuote" | "Constructor"), _, _]) => ()
    | List([Atom("Closure"), _, body]) => walk(body)
    | List([Atom("FixF"), pat, body, _]) => {
        walk(pat);
        walk(body);
      }
    | List(xs) => List.iter(xs, ~f=walk)
    | Atom(_) => ()
  and wrapper = piece => {
    add(Wrapper(piece));
    walk(piece);
  };
  wrapped ? wrapper(sexp) : walk(sexp);
  visits^;
};

let check = (name, wanted, visits) => {
  let sorted = List.sort(~compare=Poly.compare);
  if (!Poly.equal(sorted(wanted), sorted(visits))) {
    let times = (xs, v) => List.count(xs, ~f=Poly.equal(v));
    let v =
      List.find_exn(wanted @ visits, ~f=v =>
        times(wanted, v) != times(visits, v)
      );
    QCheck.Test.fail_reportf(
      "%s contains %s %d times, expected %d",
      name,
      Sexp.to_string_hum(sexp_of_visit(v)),
      times(visits, v),
      times(wanted, v),
    );
  };
};

/* Check both the Any entry point and the sort's own entry point on the
   same tree. Supplying callbacks one at a time also exercises the shortcut
   in Typ.map_term when there is no type callback. */
let test = (~wrapped, name, sexp_of, x, callbacks, map) => {
  let sexp_of = sexp_of(annotation);
  let sexp = sexp_of(x);
  let run = (add, enabled) => {
    let rebuilt = sexp_of(map(add, enabled));
    if (!Sexp.equal(sexp, rebuilt)) {
      QCheck.Test.fail_reportf(
        "%s.map_term changed the term to %s",
        name,
        Sexp.to_string_hum(rebuilt),
      );
    };
  };
  let wanted = expected(~wrapped, sexp);
  let collect = (suffix, walk) => {
    let visits = ref([]);
    let add = v => visits := [v, ...visits^];
    walk(add);
    check(name ++ suffix, wanted, visits^);
  };
  collect("", add => run(add, _ => true));
  collect(" separately", add =>
    List.iter(callbacks, ~f=sort => run(add, Poly.equal(sort)))
  );
};

let visit = (add, continue, node) => {
  add(Node(annotation(node.Annotated.annotation)));
  continue(node);
};
let wrapper = (sexp_of, add, continue, any) => {
  add(Wrapper(sexp_of(any)));
  continue(any);
};

let check_core = (~wrapped=false, name, sexp_of, map, x) => {
  let callbacks = [
    `Exp,
    `Pat,
    `Typ,
    `TPat,
    `Rul,
    `Mod,
    `Sig,
    `MPat,
    `Label,
    `Eq,
    `Any,
  ];
  test(
    ~wrapped,
    name,
    sexp_of,
    x,
    callbacks,
    (add, enabled) => {
      let on = (sort, f) => enabled(sort) ? Some(f) : None;
      map(
        ~f_exp=?on(`Exp, visit(add)),
        ~f_pat=?on(`Pat, visit(add)),
        ~f_typ=?on(`Typ, visit(add)),
        ~f_tpat=?on(`TPat, visit(add)),
        ~f_rul=?on(`Rul, visit(add)),
        ~f_mod=?on(`Mod, visit(add)),
        ~f_sig=?on(`Sig, visit(add)),
        ~f_mpat=?on(`MPat, visit(add)),
        ~f_label=?on(`Label, visit(add)),
        ~f_eq=?
          on(
            `Eq,
            tag => {
              add(Equals(annotation(tag)));
              tag;
            },
          ),
        ~f_any=?on(`Any, wrapper(Grammar.sexp_of_any_t(annotation), add)),
        x,
      );
    },
  );
};

let check_drv = (~wrapped=false, name, sexp_of, map, x) =>
  test(
    ~wrapped,
    name,
    sexp_of,
    x,
    [`Exp, `Pat, `Typ, `TPat, `Any],
    (add, enabled) => {
      let on = (sort, f) => enabled(sort) ? Some(f) : None;
      map(
        ~f_exp=?on(`Exp, visit(add)),
        ~f_pat=?on(`Pat, visit(add)),
        ~f_typ=?on(`Typ, visit(add)),
        ~f_tpat=?on(`TPat, visit(add)),
        ~f_any=?
          on(`Any, wrapper(DrvGrammar.sexp_of_any_t(annotation), add)),
        x,
      );
    },
  );

let holds = (any: Any.t) => {
  check_core(~wrapped=true, "Any", Grammar.sexp_of_any_t, Any.map_term, any);
  switch (any) {
  | Exp(e) =>
    check_core("Exp", Grammar.sexp_of_exp_t, Exp.map_term, e);
    switch (e.term) {
    | Filter(k, _) =>
      check_core(
        "StepperFilterKind",
        Grammar.sexp_of_stepper_filter_kind_t,
        TermBase.StepperFilterKind.map_term,
        k,
      )
    /* Exp.map_term was checked just above on every form. This only adds an
       entry point that no sort of [any] leads to. */
    | _ => ()
    };
  | Pat(p) => check_core("Pat", Grammar.sexp_of_pat_t, Pat.map_term, p)
  | Typ(t) => check_core("Typ", Grammar.sexp_of_typ_t, Typ.map_term, t)
  | TPat(tp) => check_core("TPat", Grammar.sexp_of_tpat_t, TPat.map_term, tp)
  | Rul(r) => check_core("Rul", Grammar.sexp_of_rul_t, Rul.map_term, r)
  | Mod(m) => check_core("Mod", Grammar.sexp_of_mod_t, Mod.map_term, m)
  | Sig(s) => check_core("Sig", Grammar.sexp_of_sig_t, Sig.map_term, s)
  | MPat(mp) => check_core("MPat", Grammar.sexp_of_mpat_t, MPat.map_term, mp)
  | Label(l) =>
    check_core("Label", Grammar.sexp_of_label_t, Label.map_term, l)
  | Any () => ()
  | Drv(d) =>
    check_drv(
      ~wrapped=true,
      "Drv.Any",
      DrvGrammar.sexp_of_any_t,
      Drv.Any.map_term,
      d,
    );
    switch (d) {
    | Exp(e) =>
      check_drv("Drv.Exp", DrvGrammar.sexp_of_exp_t, Drv.Exp.map_term, e)
    | Pat(p) =>
      check_drv("Drv.Pat", DrvGrammar.sexp_of_pat_t, Drv.Pat.map_term, p)
    | Typ(t) =>
      check_drv("Drv.Typ", DrvGrammar.sexp_of_typ_t, Drv.Typ.map_term, t)
    | TPat(tp) =>
      check_drv("Drv.TPat", DrvGrammar.sexp_of_tpat_t, Drv.TPat.map_term, tp)
    };
  };
  true;
};

/* Identity callbacks cannot tell whether a parent kept its old child
   after visiting it. Give every callback result a distinct tag and look
   for exactly those tags in the rebuilt tree. Wrappers have no tag. */
let keeps_results = (any: Any.t) => {
  let tags = ref([]);
  let fresh = kind => {
    let tag = IdTagged.IdTag.fresh();
    tags := [kind(annotation(tag)), ...tags^];
    tag;
  };
  let f = (continue, node: IdTagged.t(_)) => {
    ...continue(node),
    Annotated.annotation: fresh(tag => Node(tag)),
  };
  let rebuilt =
    switch (any) {
    | Drv(d) =>
      Drv.Any.map_term(~f_exp=f, ~f_pat=f, ~f_typ=f, ~f_tpat=f, d)
      |> DrvGrammar.sexp_of_any_t(annotation)
    /* The core walk treats derivations as opaque. All other roots use it. */
    | _ =>
      Any.map_term(
        ~f_exp=f,
        ~f_pat=f,
        ~f_typ=f,
        ~f_tpat=f,
        ~f_rul=f,
        ~f_mod=f,
        ~f_sig=f,
        ~f_mpat=f,
        ~f_label=f,
        ~f_eq=_ => fresh(tag => Equals(tag)),
        any,
      )
      |> Grammar.sexp_of_any_t(annotation)
    };
  let tagged =
    fun
    | Node(_)
    | Equals(_) => true
    | Wrapper(_) => false;
  check(
    "Result",
    tags^,
    List.filter(expected(~wrapped=true, rebuilt), ~f=tagged),
  );
  true;
};

let cases = depth =>
  QCheck.make(
    ~print=x => Sexp.to_string_hum(Grammar.sexp_of_any_t(annotation, x)),
    QCheck_Util.Terms.any(depth),
  );

/* A walk with only f_any can skip ordinary types. The wrapper of the
   ill-kinded type still needs a visit, even under shared arrows. */
let shared_type = () => {
  let depth = 16;
  let ty =
    Test_TypWalk.functions(depth, Typ.ill_kinded(Typ.fresh_atom(Int)));
  let wrappers = ref(0);
  let f_any = (continue, piece) => {
    incr(wrappers);
    continue(piece);
  };
  let before = IdTagged.built^;
  let _ = Typ.map_term(~f_any, ty);
  let built = IdTagged.built^ - before;
  Alcotest.check(Alcotest.int, "one wrapper", 1, wrappers^);
  Alcotest.check(
    Alcotest.int,
    "one node per arrow and the hole",
    depth + 1,
    built,
  );
};

/* The class enumerations come with exhaustive cls_of_term matches. Use
   them to ask for every constructor of each sort, folding distinctions
   between classes of the same constructor (operators, atoms, etc.).
   Rules and filters have only one class apiece, so distinguish their
   constructors below. */
module Coverage = {
  let name: Sexp.t => string =
    fun
    | Atom(c)
    | List([Atom(c), ..._]) => c
    | _ => failwith("Expected a constructor");

  let required: Cls.t => list(string) =
    fun
    /* Secondary is formatting. Typ.Constructor and Drv.Pat.Ap are
       inspector classes with no corresponding term constructor. */
    | Secondary(_)
    | Typ(Constructor)
    | Drv(Pat(Ap)) => []
    | Exp(LivelitAp) => ["Exp.Ap"]
    | Exp(Filter) => ["Exp.Filter", "Filter.Filter", "Filter.Residue"]
    | Exp(c) => ["Exp." ++ name(Exp.sexp_of_cls(c))]
    | Pat(ApCons | ApFunc) => ["Pat.Ap"]
    | Pat(c) => ["Pat." ++ name(Pat.sexp_of_cls(c))]
    | Typ(Invalid | EmptyHole | MultiHole | SynSwitch | Internal) => [
        "Typ.Unknown",
      ]
    | Typ(c) => ["Typ." ++ name(Typ.sexp_of_cls(c))]
    | TPat(c) => ["TPat." ++ name(TPat.sexp_of_cls(c))]
    | Mod(c) => ["Mod." ++ name(Mod.sexp_of_cls(c))]
    | Sig(c) => ["Sig." ++ name(Sig.sexp_of_cls(c))]
    | MPat(c) => ["MPat." ++ name(MPat.sexp_of_cls(c))]
    | Label(c) => ["Label." ++ name(Label.sexp_of_cls(c))]
    | Rul(Rule) => ["Rul.Invalid", "Rul.MultiHole", "Rul.Rules"]
    | Drv(Exp(c)) => [
        "Drv.Any.Exp",
        "Drv.Exp." ++ name(Drv.Exp.sexp_of_cls(c)),
      ]
    | Drv(Pat(c)) => [
        "Drv.Any.Pat",
        "Drv.Pat." ++ name(Drv.Pat.sexp_of_cls(c)),
      ]
    | Drv(Typ(c)) => [
        "Drv.Any.Typ",
        "Drv.Typ." ++ name(Drv.Typ.sexp_of_cls(c)),
      ]
    | Drv(TPat(c)) => [
        "Drv.Any.TPat",
        "Drv.TPat." ++ name(Drv.TPat.sexp_of_cls(c)),
      ];

  let check = () => {
    let missing =
      Hash_set.of_list(
        (module String),
        List.concat_map(Cls.all, ~f=required)
        @ List.map(Sort.all, ~f=s => "Any." ++ name(Sort.sexp_of_t(s))),
      );
    Printf.printf("Checking %d constructors\n", Hash_set.length(missing));
    let seen = Hash_set.remove(missing);
    /* Read the actual constructor, including transparent parentheses and
       projectors. The callbacks supply the sort for names like Invalid. */
    let ignore_tag = _ => Sexp.Atom("");
    let note = (sort, sexp_of, continue, node) => {
      seen(sort ++ "." ++ name(sexp_of(node.Annotated.term)));
      continue(node);
    };
    let derivation = d => {
      let _: Drv.Any.t =
        Drv.Any.map_term(
          ~f_any=
            (continue, a) => {
              seen(
                "Drv.Any." ++ name(DrvGrammar.sexp_of_any_t(ignore_tag, a)),
              );
              continue(a);
            },
          ~f_exp=note("Drv.Exp", DrvGrammar.sexp_of_exp_term(ignore_tag)),
          ~f_pat=note("Drv.Pat", DrvGrammar.sexp_of_pat_term(ignore_tag)),
          ~f_typ=note("Drv.Typ", DrvGrammar.sexp_of_typ_term(ignore_tag)),
          ~f_tpat=note("Drv.TPat", DrvGrammar.sexp_of_tpat_term(ignore_tag)),
          d,
        );
      ();
    };
    let f_any = (continue, any: Any.t) => {
      seen("Any." ++ name(Grammar.sexp_of_any_t(ignore_tag, any)));
      /* Drv has its own callbacks, outside the core walk. */
      switch (any) {
      | Drv(d) => derivation(d)
      | Exp(_)
      | Pat(_)
      | Typ(_)
      | TPat(_)
      | Rul(_)
      | Mod(_)
      | Sig(_)
      | MPat(_)
      | Label(_)
      | Any () => ()
      };
      continue(any);
    };
    let f_exp = (continue, e: Exp.t) => {
      switch (e.term) {
      | Filter(kind, _) =>
        switch (kind) {
        | Filter(_) => seen("Filter.Filter")
        | Residue(_) => seen("Filter.Residue")
        }
      /* Every form is noted below. A kind of filter that is held elsewhere and
         not noted here is reported as never drawn, and does not pass. */
      | _ => ()
      };
      note("Exp", Grammar.sexp_of_exp_term(ignore_tag), continue, e);
    };
    let f_rul = (continue, r: Rul.t) => {
      seen(
        switch (r.term) {
        | Invalid(_) => "Rul.Invalid"
        | MultiHole(_) => "Rul.MultiHole"
        | Rules(_) => "Rul.Rules"
        },
      );
      continue(r);
    };
    let draw =
      Any.map_term(
        ~f_any,
        ~f_exp,
        ~f_rul,
        ~f_pat=note("Pat", Grammar.sexp_of_pat_term(ignore_tag)),
        ~f_typ=note("Typ", Grammar.sexp_of_typ_term(ignore_tag)),
        ~f_tpat=note("TPat", Grammar.sexp_of_tpat_term(ignore_tag)),
        ~f_mod=note("Mod", Grammar.sexp_of_mod_term(ignore_tag)),
        ~f_sig=note("Sig", Grammar.sexp_of_sig_term(ignore_tag)),
        ~f_mpat=note("MPat", Grammar.sexp_of_mpat_term(ignore_tag)),
        ~f_label=note("Label", Grammar.sexp_of_label_term(ignore_tag)),
      );
    let rand = Stdlib.Random.State.make([|42|]);
    let gen = QCheck_Util.Terms.any(2);
    let rec go = left =>
      if (left > 0 && !Hash_set.is_empty(missing)) {
        let _: Any.t = draw(QCheck.Gen.generate1(~rand, gen));
        go(left - 1);
      };
    go(10000);
    Alcotest.check(
      Alcotest.list(Alcotest.string),
      "constructors never drawn by QCheck_Util.Terms",
      [],
      Hash_set.to_list(missing),
    );
  };
};

let tests = (
  "Map term",
  QuickAndSlow.law(
    ~quick=68,
    ~count=10000,
    ~slow_cases=cases(2),
    "In a term without sharing, visit each node once and preserve the term",
    cases(0),
    holds,
  )
  @ QuickAndSlow.law(
      ~quick=320,
      ~count=10000,
      "The rebuilt term keeps every tag returned by a callback",
      cases(2),
      keeps_results,
    )
  @ [
    Alcotest.test_case(
      "f_any preserves sharing in types",
      `Quick,
      shared_type,
    ),
    Alcotest.test_case(
      "The term generator reaches every constructor",
      `Slow,
      Coverage.check,
    ),
  ],
);
