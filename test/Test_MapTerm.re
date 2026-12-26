open Language;
module Terms = QCheck_Util.Terms;

/* The derived serializer sees every field, including ones that map_term
   might forget. Keep only ids in annotations. Each occurrence has a fresh
   id, so skipping one sibling and visiting another twice cannot cancel. */
let annotation = (a: IdTagged.IdTag.t): Sexp.t =>
  List(List.map(a.ids, ~f=Util.Id.sexp_of_t));

/* Typed callbacks can only receive nodes of their own sort. Distinguish
   the two other kinds of visits: bare equals annotations and Any wrappers. */
let equals = (ids): Sexp.t => List([Atom("="), ids]);

let expected = (~wrapped, ~only_any, tree) => {
  let visits = ref([]);
  let add = x =>
    if (!only_any) {
      visits := [x, ...visits^];
    };
  let rec walk = (s: Sexp.t) =>
    switch (s) {
    | List([List([Atom("term"), term]), List([Atom("annotation"), ids])]) =>
      add(ids);
      switch (term) {
      /* Metadata recorded by elaboration and captured runtime environments
         aren't syntax. Quoted derivations have their own family of maps. */
      | List([Atom("Constructor" | "DrvQuote"), ..._]) => ()
      | List([Atom("Closure"), _, body]) => walk(body)
      | List([Atom("FixF"), p, body, _]) =>
        walk(p);
        walk(body);
      | other => walk(other)
      };
    /* Any has no annotation. Count the wrapper itself, including opaque
       Drv and Any(), at the root and in mixed holes. */
    | List([Atom("Drv"), _]) => ()
    | List([Atom("MultiHole"), List(items)]) => List.iter(items, ~f=any)
    | List([Atom("Labeled"), eq, label, value]) =>
      add(equals(eq));
      walk(label);
      walk(value);
    /* Variant names are presented to f_typ as Vars for id renaming. */
    | List([
        Atom("Variant"),
        _,
        List([List([Atom("ids"), ids]), ..._]),
        arg,
      ]) =>
      add(ids);
      walk(arg);
    | List(xs) => List.iter(xs, ~f=walk)
    | Atom(_) => ()
    }
  and any = s => {
    visits := [s, ...visits^];
    walk(s);
  };
  wrapped ? any(tree) : walk(tree);
  visits^;
};

let visit = (seen, cont, node) => {
  seen := [annotation(node.Annotated.annotation), ...seen^];
  cont(node);
};
let wrapper = (seen, sexp, cont, node) => {
  seen := [sexp(annotation, node), ...seen^];
  cont(node);
};
let core = (seen, map, x) => {
  let f_exp = Some(visit(seen));
  let f_pat = Some(visit(seen));
  let f_typ = Some(visit(seen));
  let f_tpat = Some(visit(seen));
  let f_rul = Some(visit(seen));
  let f_mod = Some(visit(seen));
  let f_sig = Some(visit(seen));
  let f_mpat = Some(visit(seen));
  let f_label = Some(visit(seen));
  let f_eq =
    Some(
      a => {
        seen := [equals(annotation(a)), ...seen^];
        a;
      },
    );
  let f_any = Some(wrapper(seen, Grammar.sexp_of_any_t));
  ignore(
    map(
      ~f_exp?,
      ~f_pat?,
      ~f_typ?,
      ~f_tpat?,
      ~f_rul?,
      ~f_mod?,
      ~f_sig?,
      ~f_mpat?,
      ~f_label?,
      ~f_eq?,
      ~f_any?,
      x,
    ),
  );
};
let drv = (seen, map, x) => {
  let f_exp = Some(visit(seen));
  let f_pat = Some(visit(seen));
  let f_typ = Some(visit(seen));
  let f_tpat = Some(visit(seen));
  let f_any = Some(wrapper(seen, DrvGrammar.sexp_of_any_t));
  ignore(map(~f_exp?, ~f_pat?, ~f_typ?, ~f_tpat?, ~f_any?, x));
};

let check = (~wrapped=false, ~only_any=false, name, tree, run) => {
  let seen = ref([]);
  run(seen);
  let sorted = List.sort(~compare=Sexp.compare);
  let want = sorted(expected(~wrapped, ~only_any, tree));
  let got = sorted(seen^);
  /* Report the first discrepancy, without printing every subtree again. */
  let rec compare_visits = (want, got) =>
    switch (want, got) {
    | ([], []) => ()
    | ([a, ...rest], [b, ...more]) when Sexp.equal(a, b) =>
      compare_visits(rest, more)
    | _ =>
      let next = (
        fun
        | [] => "<end>"
        | [s, ..._] => Sexp.to_string(s)
      );
      QCheck.Test.fail_reportf(
        "%s on %s\nfirst difference in sorted visits: expected %s, got %s",
        name,
        Sexp.to_string_hum(tree),
        next(want),
        next(got),
      );
    };
  compare_visits(want, got);
};
let holds = (((term, filter), derivation)) => {
  open TermBase;
  let tree = Grammar.sexp_of_any_t(annotation, term);
  check(~wrapped=true, "Any", tree, seen => core(seen, Any.map_term, term));
  /* With no type callbacks Typ.map_term can skip whole subtrees. */
  check(~wrapped=true, ~only_any=true, "Any (only f_any)", tree, seen =>
    ignore(Any.map_term(~f_any=wrapper(seen, Grammar.sexp_of_any_t), term))
  );
  check("direct", tree, seen =>
    switch (term) {
    | Exp(x) => core(seen, Exp.map_term, x)
    | Pat(x) => core(seen, Pat.map_term, x)
    | Typ(x) => core(seen, Typ.map_term, x)
    | TPat(x) => core(seen, TPat.map_term, x)
    | Mod(x) => core(seen, Mod.map_term, x)
    | MPat(x) => core(seen, MPat.map_term, x)
    | Sig(x) => core(seen, Sig.map_term, x)
    | Rul(x) => core(seen, Rul.map_term, x)
    | Label(x) => core(seen, Label.map_term, x)
    | Any ()
    | Drv(_) => ()
    }
  );
  check(
    "StepperFilterKind",
    Grammar.sexp_of_stepper_filter_kind_t(annotation, filter),
    seen =>
    core(seen, StepperFilterKind.map_term, filter)
  );
  open DrvTermBase;
  let tree = DrvGrammar.sexp_of_any_t(annotation, derivation);
  check(~wrapped=true, "Drv.Any", tree, seen =>
    drv(seen, Any.map_term, derivation)
  );
  check("direct derivation", tree, seen =>
    switch (derivation) {
    | Exp(x) => drv(seen, Exp.map_term, x)
    | Pat(x) => drv(seen, Pat.map_term, x)
    | Typ(x) => drv(seen, Typ.map_term, x)
    | TPat(x) => drv(seen, TPat.map_term, x)
    }
  );
  true;
};
let tests = (
  "MapTerm",
  QuickAndSlow.law(
    ~quick=150,
    ~count=10000,
    "one callback per occurrence",
    QCheck.make(QCheck.Gen.pair(Terms.core(4), Terms.derivation(4))),
    holds,
  ),
);
