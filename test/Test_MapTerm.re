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
        | {
            ids: [id],
            secondary: ([], []),
            incomplete: [],
            lexeme: None,
            checked: Unchecked,
            called: Names([]),
          } =>
          Id.sexp_of_t(id)
        | _ => IdTagged.IdTag.sexp_of_t(tag)
        },
      ])
    );
};

/* The sexp deriver sees every field of every constructor. Look for annotated
   records anywhere in it, without knowing which forms have children.
   Any wrappers (at the root and in holes) have no id of their own. */
let expected = (~wrapped, sexp) => {
  let visits = ref([]);
  let add = v => visits := [v, ...visits^];
  let rec walk: Sexp.t => unit =
    fun
    | List([List([Atom("term"), term]), List([Atom("annotation"), id])]) => {
        add(Node(id));
        walk(term);
      }
    | List([Atom("SigHole"), List(pieces), args]) => {
        List.iter(pieces, ~f=wrapper);
        walk(args);
      }
    | List([Atom("MultiHole"), List(pieces)]) =>
      List.iter(pieces, ~f=wrapper)
    /* A tag that annotates no term. Only a labeled entry has one, its `=`: any
       other that a form gets is wanted here, and so has to be visited. */
    | List([Atom("tag"), _]) as tag => add(Equals(tag))
    /* A sum's constructor name is presented as a type variable so its tile
       can be renamed along with the types. */
    | List([Atom("Variant"), _, ann, payload]) => {
        let { ConstructorMap.ids, secondary } =
          ConstructorMap.variant_ann_of_sexp(ann);
        add(Node(annotation(IdTagged.IdTag.mk(ids, secondary))));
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
    `Hyp,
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
        ~f_hyp=?on(`Hyp, visit(add)),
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
  | Hyp(h) => check_core("Hyp", Grammar.sexp_of_hyp_t, Hyp.map_term, h)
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

/* A parent can visit its child and still keep the original. Mark each
   result with a fresh tag. Give tagless Any results a new enclosing hole.
   In the shortcut pass only the tags we issued have to be present. */
let keeps_results = (any: Any.t) => {
  let tags = ref([]);
  let fresh = kind => {
    let tag = IdTagged.IdTag.fresh();
    tags := [kind(annotation(tag)), ...tags^];
    tag;
  };
  let mark = term => {
    Annotated.term,
    annotation: fresh(tag => Node(tag)),
  };
  let f = (continue, node) => mark(continue(node).Annotated.term);
  let verify = (all, rebuilt) => {
    let issued = Hash_set.Poly.of_list(tags^);
    let keep =
      fun
      | Wrapper(_) => false
      | (Node(_) | Equals(_)) as tag => all || Hash_set.mem(issued, tag);
    let actual = expected(~wrapped=false, rebuilt);
    check("Result", tags^, List.filter(actual, ~f=keep));
    tags := [];
  };
  switch (any) {
  | Drv(d) =>
    let f_any = (k, a): Drv.Any.t =>
      Exp(mark(DrvGrammar.Hole(MultiHole([k(a)])): Drv.Exp.term));
    Drv.Any.map_term(~f_exp=f, ~f_pat=f, ~f_typ=f, ~f_tpat=f, ~f_any, d)
    |> DrvGrammar.sexp_of_any_t(annotation)
    |> verify(true);
  /* All other roots are traversed by the core mapper. */
  | _ =>
    let f_any = (k, a): Any.t => Exp(mark(MultiHole([k(a)]): Exp.term));
    let run = all => {
      let on = callback => Option.some_if(all, callback);
      Any.map_term(
        ~f_exp=f,
        ~f_pat=f,
        ~f_rul=f,
        ~f_mod=f,
        ~f_sig=f,
        ~f_mpat=f,
        ~f_hyp=f,
        ~f_any,
        ~f_typ=?on(f),
        ~f_tpat=?on(f),
        ~f_label=?on(f),
        ~f_eq=?on(_ => fresh(tag => Equals(tag))),
        any,
      )
      |> Grammar.sexp_of_any_t(annotation)
      |> verify(all);
    };
    run(true);
    run(false);
  };
  true;
};

/* The deriver sees the ids of variants as well as ordinary annotations,
   including inside derivations and environments. Erase only those fields
   so losing e.g. a FixF environment also fails the comparison. Terms.any
   gives each occurrence one id. */
let shape_and_ids = term => {
  let ids = ref([]);
  let rec erase: Sexp.t => Sexp.t =
    fun
    /* Environment identities are fresh on every rebuild. Their contents
       and fact references still participate in the comparison. */
    | List([
        Atom("ES" | "FactS") as kind,
        List([Atom("id"), Atom(_)]),
        ...fields,
      ]) =>
      List([kind, ...List.map(fields, ~f=erase)])
    | List([Atom("ids"), List([id, place])])
        when
          Id.is_implicit(Id.t_of_sexp(id))
          || Id.equal(Id.t_of_sexp(id), Id.invalid) => {
        if (Id.equal(Id.t_of_sexp(place), Id.invalid)
            || Id.is_implicit(Id.t_of_sexp(place))) {
          QCheck.Test.fail_report("invalid binding site");
        };
        ids := [id, ...ids^];
        Sexp.Atom("ids");
      }
    | List([Atom("ids"), List([id])]) => {
        ids := [id, ...ids^];
        Sexp.Atom("ids");
      }
    | List([Atom("ids"), _]) => QCheck.Test.fail_report("expected one id")
    | List(xs) => List(List.map(xs, ~f=erase))
    | Atom(_) as a => a;
  let shape = erase(Any.sexp_of_t(term));
  if (List.is_empty(ids^)) {
    QCheck.Test.fail_report("found no ids, even on the enclosing hole");
  };
  (shape, ids^);
};

let check_copy = (name, (shape, original), copy) => {
  let (after, ids) = shape_and_ids(copy);
  if (!Sexp.equal(shape, after)) {
    QCheck.Test.fail_reportf("%s changed more than ids", name);
  };
  let seen = Hash_set.Poly.of_list([Id.sexp_of_t(Id.invalid), ...original]);
  List.iter(
    ids,
    ~f=id => {
      if (Hash_set.mem(seen, id)) {
        QCheck.Test.fail_reportf("%s reused %s", name, Sexp.to_string(id));
      };
      Hash_set.add(seen, id);
    },
  );
};

let check_temporary = (t, (shape, _) as original) => {
  let temp = Typ.all_ids_temp(t);
  let (after, ids) = shape_and_ids(Typ(temp));
  if (!Sexp.equal(shape, after)
      || !List.for_all(ids, ~f=Sexp.equal(Id.sexp_of_t(Id.invalid)))) {
    QCheck.Test.fail_report(
      "all_ids_temp must change just the ids to temporary ids",
    );
  };
  /* The same term with and without temporary ids in one type. */
  let mixed = Typ.fresh(Arrow(t, temp));
  let result = Typ.replace_temp(mixed);
  switch (result.term) {
  | Arrow(kept, copy)
      when
        Id.equal(Typ.rep_id(mixed), Typ.rep_id(result))
        && Poly.equal(original, shape_and_ids(Typ(kept))) =>
    check_copy("replace_temp", original, Typ(copy))
  | _ => QCheck.Test.fail_report("replace_temp changed a permanent part")
  };
  /* Display may expand a signature or shorten a type. Every part it
     keeps needs a real id for the inspector. */
  let (shown, _) = Typ.show_vars_in([temp], temp);
  let (_, displayed) = shape_and_ids(Typ(shown));
  if (List.mem(displayed, Id.sexp_of_t(Id.invalid), ~equal=Sexp.equal)) {
    QCheck.Test.fail_report("show_vars_in left a temporary id");
  };
};

/* Two occurrences with identical ids. Read one back so even the captured
   environments are two objects (a single shared tail stays one). */
let check_repeats = t => {
  let pair = Typ.fresh(Arrow(t, Typ.t_of_sexp(Typ.sexp_of_t(t))));
  let (shape, ids) = shape_and_ids(Typ(pair));
  let (shown, repeats) = Typ.uniquify_ids(pair);
  let (after, distinct) = shape_and_ids(Typ(shown));
  let restore = id =>
    switch (Id.Map.find(repeats, Id.t_of_sexp(id))) {
    | Some(original) => Id.sexp_of_t(original)
    | None => id
    };
  let unique = Hash_set.Poly.of_list(distinct);
  if (!Sexp.equal(shape, after)
      || Hash_set.mem(unique, Id.sexp_of_t(Id.invalid))
      || !List.equal(Sexp.equal, ids, List.map(distinct, ~f=restore))
      || Hash_set.length(unique) != List.length(ids)
      || Id.Map.length(repeats) != List.length(ids)
      - Hash_set.length(Hash_set.Poly.of_list(ids))) {
    QCheck.Test.fail_report(
      "uniquify_ids must replace just the repeats and record what each replaced",
    );
  };
};

/* A hole admits every sort into both kinds of copy. */
let copies = any => {
  let e = Exp.fresh(MultiHole([any]));
  let original = shape_and_ids(Exp(e));
  let copy = Exp.replace_all_ids(e);
  check_copy("replace_all_ids", original, Exp(copy));
  let stable = BuiltinsUtil.with_stable_ids("test");
  let other = QCheck_Util.with_fresh_ids(e);
  let builtin = stable(e);
  check_copy("with_stable_ids", original, Exp(builtin));
  if (!
        Poly.equal(
          shape_and_ids(Exp(builtin)),
          shape_and_ids(Exp(stable(other))),
        )) {
    QCheck.Test.fail_report("builtin ids depended on the input ids");
  };
  let t = Typ.fresh(Unknown(Hole(MultiHole([any]))));
  let original = shape_and_ids(Typ(t));
  check_copy(
    "replace_all_ids_typ",
    original,
    Typ(Exp.replace_all_ids_typ(t)),
  );
  check_temporary(t, original);
  check_repeats(t);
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

/* Each function is closed over all those before it, as those of nested lets
   are. An environment is then the end of the next one, and a copy that goes
   through each from the start takes time quadratic in their number. */
let shared_environments = (~fix=false, functions) => {
  let close = env => {
    let body = Exp.fresh(EmptyHole);
    Exp.fresh(
      fix ? FixF(Pat.fresh(Wild), body, Some(env)) : Closure(env, body),
    );
  };
  let captured = (e: Exp.t) =>
    switch (e.term) {
    | Closure(env, _)
    | FixF(_, _, Some(env)) => env
    /* close constructs only Closure or FixF(_, _, Some _), which copying preserves. */
    | _ => Alcotest.fail("lost a closure")
    };
  let env =
    List.fold(List.range(0, functions), ~init=Environment.empty, ~f=(env, n) =>
      Environment.extend(env, ("f" ++ Int.to_string(n), close(env)))
    );
  let e = close(env);
  let before = IdTagged.built^;
  let copy = Exp.replace_all_ids(e);
  Alcotest.check(
    Alcotest.int,
    "nodes in copied closures",
    (fix ? 3 : 2) * (functions + 1),
    IdTagged.built^ - before,
  );
  switch (captured(copy)) {
  | E({ binding: (_, last), prev_env, _ }) =>
    Alcotest.check(
      Alcotest.bool,
      "the same tail",
      true,
      phys_equal(captured(last), prev_env),
    )
  | Fact(_)
  | Empty => Alcotest.fail("lost the bindings")
  };
};

/* The class enumerations come with exhaustive cls_of_term matches. Use
   them to ask for every constructor of each sort, folding distinctions
   between classes of the same constructor (operators, atoms, etc.).
   Rules and filters have only one class apiece, so distinguish their
   constructors below. */
module Coverage = {
  let rec name: Sexp.t => string =
    fun
    | List([Atom("Hole"), kind]) => "Hole." ++ name(kind)
    | Atom(c)
    | List([Atom(c), ..._]) => c
    | _ => failwith("Expected a constructor");

  let required: Cls.t => list(string) =
    fun
    /* Secondary is formatting. A module reference and its label
       describe positions along a path. Like Typ.Constructor and
       Drv.Pat.Ap they have no separate term constructor. */
    | Secondary(_)
    | Typ(Constructor | ModuleRef | ModuleMember)
    | Drv(Pat(Ap)) => []
    | Exp(LivelitAp) => ["Exp.Ap"]
    /* The same dot, classified by its receiver and its member. */
    | Exp(TupleProjection | ModuleProjection | ModuleMember) => ["Exp.Dot"]
    | Exp(Filter) => ["Exp.Filter", "Filter.Filter", "Filter.Residue"]
    | Exp(c) => ["Exp." ++ name(Exp.sexp_of_cls(c))]
    | Pat(ApCons) => ["Pat.Ap"]
    | Pat(ApFunc) => ["Pat.Ap", "Pat.TypeParams"]
    | Pat(Constructor) => ["Pat.Constructor", "Pat.Qualified"]
    | Pat(c) => ["Pat." ++ name(Pat.sexp_of_cls(c))]
    | Typ(ModuleProjection) => [
        "Path.Select",
        "Path.Literal",
        "Path.Call",
        "Path.Instantiate",
        "Path.Narrow",
      ]
    | Typ(Sig) => ["Sig.Open", "Sig.Closed"]
    | Typ(Internal) => ["Typ.Internal", "Typ.Erased"]
    | Typ(c) => ["Typ." ++ name(Typ.sexp_of_cls(c))]
    | TPat(c) => ["TPat." ++ name(TPat.sexp_of_cls(c))]
    | Mod(ModLet) => ["Mod.ModLet", "Mod.ModRenamed"]
    | Mod(c) => ["Mod." ++ name(Mod.sexp_of_cls(c))]
    | Sig(MultiHole) => ["Sig.MultiHole", "Sig.SigHole"]
    | Sig(c) => ["Sig." ++ name(Sig.sexp_of_cls(c))]
    | Hyp(c) => ["Hyp." ++ name(Hyp.sexp_of_cls(c))]
    | MPat(Asc) => ["MPat.Asc", "MPat.Arguments", "MPat.TypeParams"]
    | MPat(c) => ["MPat." ++ name(MPat.sexp_of_cls(c))]
    | Label(c) => ["Label." ++ name(Label.sexp_of_cls(c))]
    | Rul(Rule) => ["Rul.Invalid", "Rul.MultiHole", "Rul.Rules"]
    | Drv(c) =>
      switch (Drv.Any.sexp_of_cls(c)) {
      | List([Atom(sort), cls]) => [
          "Drv.Any." ++ sort,
          "Drv." ++ sort ++ "." ++ name(cls),
        ]
      | _ => failwith("Expected a derivation sort and class")
      };

  let check = () => {
    let missing =
      Hash_set.of_list(
        (module String),
        List.concat_map(Cls.all, ~f=required)
        @ List.map(Sort.all, ~f=s => "Any." ++ name(Sort.sexp_of_t(s))),
      );
    let ignore_tag = _ => Sexp.Atom("");
    let labeled =
      name(TupleEntry.sexp_of_t(ignore_tag, TupleEntry.labeled("x", ())));
    let entry = v =>
      "Sum." ++ name(ConstructorMap.sexp_of_variant(ignore_tag, v));
    let require = Hash_set.add(missing);
    require(labeled);
    require(entry(Variant("A", ConstructorMap.empty_variant_ann, None)));
    require(entry(BadEntry()));
    Printf.printf("Checking %d constructors\n", Hash_set.length(missing));
    let seen = Hash_set.remove(missing);
    /* Read the actual constructor, including transparent parentheses and
       projectors. The callbacks supply the sort for names like Invalid. */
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
      | Hyp(_)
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
    let f_typ = (continue, t: Typ.t) => {
      switch (t.term) {
      | Sum(entries) =>
        seen("Typ.Sum");
        List.iter(entries, ~f=v => seen(entry(v)));
      | Path(p) =>
        seen("Path." ++ name(Grammar.sexp_of_path_step(ignore_tag, p)))
      | Sig(s) =>
        seen("Sig." ++ name(Grammar.sexp_of_signature(ignore_tag, s)))
      | Unknown(Erased(_)) => seen("Typ.Erased")
      /* All other constructors are distinguished by their class. */
      | term =>
        seen("Typ." ++ name(Typ.sexp_of_cls(Typ.cls_of_term(term))))
      };
      continue(t);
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
        ~f_typ,
        ~f_eq=
          tag => {
            seen(labeled);
            tag;
          },
        ~f_tpat=note("TPat", Grammar.sexp_of_tpat_term(ignore_tag)),
        ~f_mod=note("Mod", Grammar.sexp_of_mod_term(ignore_tag)),
        ~f_sig=
          (continue, s: Sig.t) =>
            switch (s.term) {
            | SigType(_, None) =>
              seen("Sig.SigTypeAbstract");
              continue(s);
            | _ =>
              note("Sig", Grammar.sexp_of_sig_term(ignore_tag), continue, s)
            },
        ~f_hyp=note("Hyp", Grammar.sexp_of_hyp_term(ignore_tag)),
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

let captured = (n, value) => {
  let env =
    List.fold(List.init(n, ~f=Fn.id), ~init=Environment.empty, ~f=(env, _) =>
      Environment.extend(env, ("x", value))
    );
  Exp.fresh(FixF(Pat.fresh(Wild), Exp.fresh(Var("x")), Some(env)));
};

let environment = (e: Exp.t) =>
  switch (e.term) {
  | FixF(_, _, Some(env)) => env
  /* captured constructs only FixF(_, _, Some _), which copying preserves. */
  | _ => Alcotest.fail("lost fixpoint environment")
  };

/* A flat chain of shadowing bindings needs no stack per binding. */
let long_environment = () => {
  let n = 5000;
  let original = Exp.fresh(EmptyHole);
  let copy = Exp.replace_all_ids(captured(n, original));
  let count =
    Environment.fold(
      ((_, e), count) => {
        if (Id.equal(Exp.rep_id(e), Exp.rep_id(original))) {
          Alcotest.fail("original binding survived");
        };
        count + 1;
      },
      0,
      environment(copy),
    );
  Alcotest.check(Alcotest.int, "all bindings", n, count);
};

/* Sharing in a worker message must not conflate a copy with its source. */
let serialized_copy = () => {
  let source = captured(1, AtOnce.exp("(1"));
  let copy = Exp.replace_all_ids(source);
  let (send, receive) =
    Util.StructureShareSexp.structure_share_in(Exp.sexp_of_t, Exp.t_of_sexp);
  let read = e =>
    Environment.lookup(environment(e), "x") |> Option.value_exn;
  let original = read(source);
  let fresh = read(copy);
  let different =
    !Id.equal(Exp.rep_id(original), Exp.rep_id(fresh))
    && !List.is_empty(original.annotation.incomplete)
    && List.is_empty(fresh.annotation.incomplete);
  Alcotest.check(
    Alcotest.bool,
    "fresh before serialization",
    true,
    different,
  );
  let pair = IdTagged.FreshGrammar.Exp.tuple([source, copy]);
  switch (receive(send(pair)).term) {
  | Tuple([Unlabeled(a), Unlabeled(b)]) =>
    let same = (x, y) =>
      Sexp.equal(Exp.sexp_of_t(x), Exp.sexp_of_t(read(y)));
    Alcotest.check(
      Alcotest.bool,
      "original and copy survive together",
      true,
      same(original, a) && same(fresh, b),
    );
  /* pair is a two-element unlabeled tuple, which serialization must preserve. */
  | _ => Alcotest.fail("lost pair")
  };
};

/* Mask collection and printing see only the syntax of a fixpoint. */
let visible_work = () => {
  open Haz3lcore;
  let work = n => {
    let e = captured(n, AtOnce.exp("(1"));
    let before = IdTagged.built^;
    let masks = ExpToSegment.collect_shard_masks(Exp(e));
    let after = IdTagged.built^;
    ignore(ExpToSegment.read_exp_to_segment(e));
    (Id.Map.length(masks), after - before, IdTagged.built^ - after);
  };
  Alcotest.check(
    Alcotest.triple(Alcotest.int, Alcotest.int, Alcotest.int),
    "same masks and work regardless of captures",
    work(0),
    work(200),
  );
};

/* A type hidden on a constructor costs at most linear work in its objects. */
let hidden_type =
  Test_TypWalk.at_once(
    ~count=IdTagged.built,
    ~n=6,
    "Constructor caches stay shared during display",
    depth => {
      let cached = Test_TypWalk.functions(depth, Typ.fresh_atom(Int));
      let c = Exp.fresh(Constructor("A", Some(Some(cached))));
      let hole = Typ.fresh(Unknown(Hole(MultiHole([Exp(c)]))));
      ignore(Typ.uniquify_ids(hole));
      ignore(Typ.show_vars_in([hole], hole));
    },
  );

/* A stable renaming carries every mask to the same position among the tiles. */
let mask_positions = (tag: IdTagged.IdTag.t) =>
  List.map(tag.incomplete, ~f=((id, mask)) =>
    switch (List.findi(tag.ids, ~f=(_, key) => Id.equal(id, key))) {
    | None => QCheck.Test.fail_report("mask names a discarded tile")
    | Some((i, _)) => (i, mask)
    }
  );

/* Stable copies preserve layout and value copies have none. */
let copies_layout = (e: Exp.t) => {
  let stable = BuiltinsUtil.with_stable_ids("test", e);
  let value = Exp.replace_all_ids(e);
  let source = e.annotation;
  Poly.equal(mask_positions(source), mask_positions(stable.annotation))
  && Poly.equal(source.secondary, stable.annotation.secondary)
  && List.for_all(stable.annotation.ids, ~f=id =>
       !List.mem(source.ids, id, ~equal=Id.equal)
     )
  && List.is_empty(value.annotation.incomplete)
  && Poly.equal(value.annotation.secondary, IdTagged.IdTag.empty_secondary)
  || QCheck.Test.fail_report(
       "stable copies rename masks and value copies drop layout",
     );
};

let sum_layout = () => {
  let e = AtOnce.exp("type T = + A #hi# + B in 1");
  let layout = (e: Exp.t) =>
    switch (e.term) {
    | TyAlias(_, { term: Sum([Variant("A", ann, _), ..._]), _ }, _) =>
      ann.secondary
    /* Fixed input declares a sum starting with A, which copying must preserve. */
    | _ => Alcotest.fail("expected a sum with a comment")
    };
  let original = layout(e);
  Alcotest.check(
    Alcotest.bool,
    "comment on A",
    false,
    Poly.equal(original, ([], [])),
  );
  Alcotest.check(
    Alcotest.bool,
    "stable layout",
    true,
    Poly.equal(original, layout(BuiltinsUtil.with_stable_ids("sum", e))),
  );
  Alcotest.check(
    Alcotest.bool,
    "value drops layout",
    true,
    Poly.equal(([], []), layout(Exp.replace_all_ids(e))),
  );
};

let nullary_ap_copy = () => {
  let check_form = src => {
    let e = AtOnce.exp(src);
    let copy = Exp.replace_all_ids(e);
    Alcotest.check(
      Alcotest.bool,
      src ++ " preserves Printed.equal through replace_all_ids",
      true,
      Printed.equal.exp(e, copy),
    );
    Alcotest.check(
      Alcotest.string,
      src ++ " prints identically after replace_all_ids",
      QCheck_Util.show_core_exp(e),
      QCheck_Util.show_core_exp(copy),
    );
  };
  List.iter(
    [
      "f()",
      "f(())",
      "fun C() -> 1",
      "fun C(()) -> 1",
      "module M() = {} in 1",
      "module M(()) = {} in 1",
    ],
    ~f=check_form,
  );
  /* Substitution visits the parameter before the result is copied. */
  List.iter(
    ["C()", "C(())"],
    ~f=pattern => {
      let src =
        "type T = + C(()) in let f = fun " ++ pattern ++ " -> 1 in (f, f)";
      let result = Test_Evaluator_Prelude.parse_and_evaluate(src);
      let fn = "fun " ++ pattern ++ ":(+ C(())) -> 1";
      Alcotest.check(
        Alcotest.string,
        src,
        "(" ++ fn ++ ", " ++ fn ++ ")",
        QCheck_Util.show_core_exp(result),
      );
    },
  );
  let evaluated =
    Test_Evaluator_Prelude.parse_and_evaluate(
      "let f = fun x -> (x(), x(())) in (f, f)",
    );
  Alcotest.check(
    Alcotest.string,
    "copied function keeps x() distinct from x(())",
    "(fun x:? -> (x(), x(())), fun x:? -> (x(), x(())))",
    QCheck_Util.show_core_exp(evaluated),
  );
};

let bound_unit = () => {
  let run = Test_Evaluator_Prelude.parse_and_evaluate;
  let result = run("let id = fun x -> x in id()");
  Alcotest.check(
    Alcotest.bool,
    "the returned unit equals its print read back",
    true,
    Printed.equal.exp(
      result,
      AtOnce.exp(QCheck_Util.show_core_exp(result)),
    ),
  );
  List.iter(
    ["f()", "f(())"],
    ~f=call => {
      let src = "let f = fun x -> fun g -> g(x) in " ++ call;
      Alcotest.check(
        Alcotest.string,
        src,
        "fun g:? -> g(())",
        QCheck_Util.show_core_exp(run(src)),
      );
    },
  );
};

let rename_masks_semantics = () => {
  let id_testable = Alcotest.testable(Id.pp, Id.equal);
  let (a, a1, a2, b, b1, other) = (
    Id.mk(),
    Id.mk(),
    Id.mk(),
    Id.mk(),
    Id.mk(),
    Id.mk(),
  );
  let mask = p => {
    IdTagged.IdTag.present: [p],
    prefixes: [],
  };
  let renamed =
    IdTagged.IdTag.rename_masks(
      [a, a, b],
      [a1, a2, b1],
      [(a, mask(0)), (other, mask(1)), (b, mask(2))],
    );
  Alcotest.check(
    Alcotest.list(id_testable),
    "first mapping wins on repeated keys and unrelated masks stay unchanged",
    [a1, other, b1],
    List.map(renamed, ~f=fst),
  );
  /* Many missing semicolons on one signature tag: check all masks rekey cleanly. */
  let n = 400;
  let before = List.init(n, ~f=_ => Id.mk());
  let after = List.init(n, ~f=_ => Id.mk());
  let masks = List.mapi(before, ~f=(i, id) => (id, mask(i)));
  let bulk = IdTagged.IdTag.rename_masks(before, after, masks);
  Alcotest.check(
    Alcotest.list(id_testable),
    "bulk rename maps every mask",
    after,
    List.map(bulk, ~f=fst),
  );
};

/* Value copies keep cached environment lookup working on non-top bindings
   and Facts, preserve implicit IDs, and drop masks; stable copies rekey
   masks including sum constructor masks. */
let copy_invariants = () => {
  /* Environment lookup across shadowed bindings and Facts. */
  let x_val = Exp.fresh(Atom(Int(Bigint.of_int(1))));
  let y_val = Exp.fresh(Atom(Int(Bigint.of_int(2))));
  let fact_val = Exp.fresh(Atom(Bool(true)));
  let env =
    Environment.empty
    |> Environment.extend(_, ("x", x_val))
    |> Environment.extend(_, ("y", y_val))
    |> Environment.extend_fact(_, (Id.mk(), fact_val));
  let fix =
    Exp.fresh(FixF(Pat.fresh(Wild), Exp.fresh(Var("x")), Some(env)));
  let copy = Exp.replace_all_ids(fix);
  let copied_env = environment(copy);
  switch (Environment.lookup(copied_env, "x")) {
  | Some(found) =>
    Alcotest.check(
      Alcotest.bool,
      "copied binding for x has a fresh id",
      false,
      Id.equal(Exp.rep_id(x_val), Exp.rep_id(found)),
    );
    Alcotest.check(
      Alcotest.bool,
      "copied binding for x keeps its value",
      true,
      Exp.fast_equal(x_val, found),
    );
  | None => Alcotest.fail("Environment.lookup lost x in copied FixF")
  };
  switch (Environment.lookup(copied_env, "y")) {
  | Some(found) =>
    Alcotest.check(
      Alcotest.bool,
      "copied binding for y has a fresh id",
      false,
      Id.equal(Exp.rep_id(y_val), Exp.rep_id(found)),
    )
  | None => Alcotest.fail("Environment.lookup lost y in copied FixF")
  };
  /* Implicit IDs stay implicit across value copies. */
  let imp_id = Id.mk_implicit();
  let imp_exp = IdTagged.mk_internal([imp_id], EmptyHole: Exp.term);
  let imp_copy = Exp.replace_all_ids(imp_exp);
  Alcotest.check(
    Alcotest.bool,
    "copied implicit exp gets a fresh id",
    false,
    Id.equal(imp_id, Exp.rep_id(imp_copy)),
  );
  Alcotest.check(
    Alcotest.bool,
    "copied implicit exp stays implicit",
    true,
    Id.is_implicit(Exp.rep_id(imp_copy)),
  );
  let imp_typ = IdTagged.mk_internal([imp_id], Atom(Int): Typ.term);
  let imp_typ_copy = Exp.replace_all_ids_typ(imp_typ);
  Alcotest.check(
    Alcotest.bool,
    "copied implicit typ stays implicit",
    true,
    Id.is_implicit(Typ.rep_id(imp_typ_copy)),
  );
  /* Masked open parenthesis and masked sum variant: dropped on value copy,
     rekeyed to the copied tiles on stable copy. */
  let paren = AtOnce.exp("(1");
  let paren_value = Exp.replace_all_ids(paren);
  let paren_stable = BuiltinsUtil.with_stable_ids("paren", paren);
  Alcotest.check(
    Alcotest.bool,
    "source open paren has a mask",
    false,
    List.is_empty(paren.annotation.incomplete),
  );
  Alcotest.check(
    Alcotest.bool,
    "value copy drops open paren mask",
    true,
    List.is_empty(paren_value.annotation.incomplete),
  );
  Alcotest.check(
    Alcotest.bool,
    "stable copy rekeys open paren mask to its new tile",
    true,
    List.for_all(paren_stable.annotation.incomplete, ~f=((id, _)) =>
      List.mem(paren_stable.annotation.ids, id, ~equal=Id.equal)
      && !List.mem(paren.annotation.ids, id, ~equal=Id.equal)
    ),
  );
  let sum_exp = AtOnce.exp("type T = + A(Int in 1");
  let sum_of = (e: Exp.t) =>
    switch (e.term) {
    | TyAlias(_, { term: Sum(entries), _ } as s, _) => (s, entries)
    /* Fixed input declares a sum type alias, which copying preserves. */
    | _ => Alcotest.fail("expected a sum type alias")
    };
  let (src_sum, _) = sum_of(sum_exp);
  let (val_sum, _) = sum_of(Exp.replace_all_ids(sum_exp));
  let (stb_sum, stb_entries) =
    sum_of(BuiltinsUtil.with_stable_ids("sum_mask", sum_exp));
  Alcotest.check(
    Alcotest.bool,
    "source unfinished sum has a mask",
    false,
    List.is_empty(src_sum.annotation.incomplete),
  );
  Alcotest.check(
    Alcotest.bool,
    "value copy drops sum mask",
    true,
    List.is_empty(val_sum.annotation.incomplete),
  );
  let stb_ids = stb_sum.annotation.ids @ ConstructorMap.ids(stb_entries);
  let src_ids =
    src_sum.annotation.ids @ ConstructorMap.ids(snd(sum_of(sum_exp)));
  Alcotest.check(
    Alcotest.bool,
    "stable copy rekeys sum constructor mask to copied tiles",
    true,
    !List.is_empty(stb_sum.annotation.incomplete)
    && List.for_all(stb_sum.annotation.incomplete, ~f=((id, _)) =>
         List.mem(stb_ids, id, ~equal=Id.equal)
         && !List.mem(src_ids, id, ~equal=Id.equal)
       ),
  );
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
      ~quick=180,
      ~count=10000,
      "The rebuilt term keeps every tag returned by a callback",
      cases(2),
      keeps_results,
    )
  @ QuickAndSlow.law(
      ~quick=12,
      ~count=10000,
      "Copies preserve the term and replace every id, reproducibly for builtins",
      cases(2),
      copies,
    )
  @ QuickAndSlow.law(
      ~quick=12,
      ~count=200,
      "Copies rename or discard incomplete tiles",
      QCheck_Util.incomplete_terms,
      copies_layout,
    )
  @ [
    Alcotest.test_case(
      "Variant comments belong to source copies only",
      `Quick,
      sum_layout,
    ),
    Alcotest.test_case(
      "Empty calls keep their spelling across value copies",
      `Quick,
      nullary_ap_copy,
    ),
    Alcotest.test_case(
      "The spelling of an empty call stays with the call",
      `Quick,
      bound_unit,
    ),
    Alcotest.test_case(
      "rename_masks retains first mappings and unrelated masks",
      `Quick,
      rename_masks_semantics,
    ),
    Alcotest.test_case(
      "Copies preserve lookup caches, implicit IDs and mask ownership",
      `Quick,
      copy_invariants,
    ),
    Alcotest.test_case(
      "Printing skips captured environments",
      `Quick,
      visible_work,
    ),
    hidden_type,
    Alcotest.test_case(
      "Serialized captures stay distinct",
      `Quick,
      serialized_copy,
    ),
    Alcotest.test_case(
      "A long flat environment copies on a bounded stack",
      `Slow,
      long_environment,
    ),
    Alcotest.test_case(
      "f_any preserves sharing in types",
      `Quick,
      shared_type,
    ),
    Alcotest.test_case(
      "A copy goes through each part of the environments of closures once",
      `Quick,
      () => {
        shared_environments(~fix=true, 8);
        List.iter([50, 100, 200], ~f=shared_environments(~fix=false));
      },
    ),
    Alcotest.test_case(
      "Copies reach cached types, fixpoint environments and quotations",
      `Quick,
      () => {
        let cached = Some(Some(Typ.fresh_atom(Int)));
        let env = Environment.of_list([("x", Exp.fresh(EmptyHole))]);
        List.iter(
          [
            Grammar.Exp(Exp.fresh(Constructor("A", cached))),
            Pat(Pat.fresh(Constructor("A", cached))),
            Exp(
              Exp.fresh(
                FixF(Pat.fresh(Wild), Exp.fresh(Var("x")), Some(env)),
              ),
            ),
            Exp(
              Exp.fresh(
                DrvQuote(Exp(IdTagged.fresh(DrvGrammar.Truth)), Jdmt),
              ),
            ),
          ],
          ~f=t =>
          Alcotest.check(Alcotest.bool, "copy", true, copies(t))
        );
      },
    ),
    Alcotest.test_case(
      "Typ.all_ids_temp releases environments and TermTags.typ is per-call",
      `Quick,
      () => {
        /* 1. Typ.all_ids_temp shares environments within one call, but must
           not retain Environment.memo entries across calls. */
        let env =
          Environment.of_list([("x", Exp.fresh(Atom(Int(Bigint.one))))]);
        let closure_exp = () =>
          Grammar.Exp(Exp.fresh(Closure(env, Exp.fresh(EmptyHole))));
        let env_of = (t: Typ.t) =>
          switch (t.term) {
          | Unknown(Hole(MultiHole([Exp({ term: Closure(e, _), _ })]))) => e
          /* Built below as a MultiHole holding one Closure. */
          | _ => Alcotest.fail("lost closure in type hole")
          };
        let envs_of_pair = (t: Typ.t) =>
          switch (t.term) {
          | Unknown(
              Hole(
                MultiHole([
                  Exp({ term: Closure(e1, _), _ }),
                  Exp({ term: Closure(e2, _), _ }),
                ]),
              ),
            ) => (
              e1,
              e2,
            )
          /* Built below as a MultiHole holding two Closures. */
          | _ => Alcotest.fail("lost closures in type hole")
          };
        let both =
          Typ.fresh(
            Unknown(Hole(MultiHole([closure_exp(), closure_exp()]))),
          );
        let (within1, within2) = envs_of_pair(Typ.all_ids_temp(both));
        Alcotest.check(
          Alcotest.bool,
          "shared environment stays shared within one all_ids_temp call",
          true,
          phys_equal(within1, within2),
        );
        let first_env =
          env_of(
            Typ.all_ids_temp(
              Typ.fresh(Unknown(Hole(MultiHole([closure_exp()])))),
            ),
          );
        let second_env =
          env_of(
            Typ.all_ids_temp(
              Typ.fresh(Unknown(Hole(MultiHole([closure_exp()])))),
            ),
          );
        Alcotest.check(
          Alcotest.bool,
          "separate all_ids_temp calls do not retain Environment.memo",
          false,
          phys_equal(first_env, second_env),
        );
        /* 2. Partial application of TermTags.typ must not share per-call
           memo tables across calls. */
        let refresh =
          TermTags.typ(~types=TypWalk.once, IdTagged.IdTag.replace_temp);
        let temp_env = Environment.of_list([("x", Exp.temp(EmptyHole))]);
        let cached = Some(Some(Typ.temp(Atom(Int))));
        let ty =
          Typ.temp(
            Unknown(
              Hole(
                MultiHole([
                  Exp(Exp.temp(Constructor("A", cached))),
                  Exp(Exp.temp(Closure(temp_env, Exp.temp(EmptyHole)))),
                ]),
              ),
            ),
          );
        let hidden_ids = (t: Typ.t) =>
          switch (t.term) {
          | Unknown(
              Hole(
                MultiHole([
                  Exp({ term: Constructor(_, Some(Some(ct))), _ }),
                  Exp({ term: Closure(e, _), _ }),
                ]),
              ),
            ) =>
            let x_id =
              switch (Environment.lookup(e, "x")) {
              | Some(v) => Exp.rep_id(v)
              | None => Alcotest.fail("lost binding in closure")
              };
            (Typ.rep_id(ct), x_id);
          /* Built above as a MultiHole holding a Constructor and a Closure. */
          | _ => Alcotest.fail("lost constructor or closure in type hole")
          };
        let (ct1, x1) = hidden_ids(refresh(ty));
        let (ct2, x2) = hidden_ids(refresh(ty));
        Alcotest.check(
          Alcotest.bool,
          "distinct calls refresh cached constructor types independently",
          false,
          Id.equal(ct1, ct2),
        );
        Alcotest.check(
          Alcotest.bool,
          "distinct calls refresh captured bindings independently",
          false,
          Id.equal(x1, x2),
        );
      },
    ),
    Alcotest.test_case(
      "The term generator reaches every constructor",
      `Slow,
      Coverage.check,
    ),
  ],
);
