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
let core = (~expressions=?, seen, map, x) => {
  let f_exp =
    Some(
      (cont, node) => {
        Option.iter(expressions, ~f=ids =>
          ids := [annotation(node.Annotated.annotation), ...ids^]
        );
        visit(seen, cont, node);
      },
    );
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

let check_visits = (name, tree, want, seen) => {
  let sorted = List.sort(~compare=Sexp.compare);
  let want = sorted(want);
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
let check = (~wrapped=false, ~only_any=false, name, tree, run) => {
  let seen = ref([]);
  run(seen);
  check_visits(name, tree, expected(~wrapped, ~only_any, tree), seen);
};
let holds = (((term, filter), derivation)) => {
  open TermBase;
  let tree = Grammar.sexp_of_any_t(annotation, term);
  let expressions = ref([]);
  check(~wrapped=true, "Any", tree, seen =>
    core(~expressions, seen, Any.map_term, term)
  );
  /* With no type callbacks Typ.map_term can skip whole subtrees.
     The full walk checked against the sexp above identifies which ids
     belong to expressions. The shortcut must reach exactly those. */
  let seen = ref([]);
  ignore(Any.map_term(~f_exp=visit(seen), term));
  check_visits("Any (only f_exp)", tree, expressions^, seen);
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
/* Check the generator itself, without map_term. Compare outer constructors
   so transparent parentheses and projectors still have to be drawn.
   Cls enumerates the derivation classes too. Collapse operator and literal
   payloads, and undo the splits that are only inspector distinctions. */
let coverage = () => {
  let missing = Hash_set.create((module String));
  let tag = (s: Sexp.t) =>
    switch (s) {
    | Atom(name)
    | List([Atom(name), ..._]) => name
    | _ => failwith(Sexp.to_string(s))
    };
  let rec form = (prefix, s: Sexp.t) =>
    switch (s) {
    | List([Atom("Drv"), inner]) => form("Drv.", inner)
    | List([Atom(sort), cls]) => prefix ++ sort ++ "." ++ tag(cls)
    | _ => failwith(Sexp.to_string(s))
    };
  List.iter(Cls.all, ~f=(cls: Cls.t) =>
    switch (cls) {
    /* Secondary is trivia. The inspector has a type constructor class
       and a derivation pattern application class with no term form. */
    | Secondary(_)
    | Typ(Constructor)
    | Drv(Pat(Ap)) => ()
    /* The single Rule class covers three different grammar forms. */
    | Rul(_) =>
      List.iter(
        ["Rul.Rules", "Rul.MultiHole", "Rul.Invalid"],
        ~f=Hash_set.add(missing),
      )
    | Exp(LivelitAp) => Hash_set.add(missing, "Exp.Ap")
    | Pat(ApFunc | ApCons) => Hash_set.add(missing, "Pat.Ap")
    | _ => Hash_set.add(missing, form("", Cls.sexp_of_t(cls)))
    }
  );
  List.iter(["Any", "Drv", "Filter", "Residue"], ~f=Hash_set.add(missing));
  let draw = (prefix, s: Sexp.t) =>
    switch (s) {
    | List([Atom(sort), List([List([Atom("term"), term]), _])]) =>
      let name =
        switch (term) {
        | List([Atom("Unknown"), List([Atom("Hole"), hole])]) => tag(hole)
        | List([Atom("Unknown"), provenance]) => tag(provenance)
        | _ => tag(term)
        };
      Hash_set.remove(missing, prefix ++ sort ++ "." ++ name);
    | _ => Hash_set.remove(missing, tag(s))
    };
  let rs = Stdlib.Random.State.make([|42|]);
  let rec loop = n =>
    if (n > 0 && !Hash_set.is_empty(missing)) {
      let (root, filter) = Terms.core(1, rs);
      draw("", Grammar.sexp_of_any_t(annotation, root));
      draw(
        "Drv.",
        DrvGrammar.sexp_of_any_t(annotation, Terms.derivation(1, rs)),
      );
      Hash_set.remove(
        missing,
        tag(Grammar.sexp_of_stepper_filter_kind_t(annotation, filter)),
      );
      loop(n - 1);
    };
  loop(12000);
  Alcotest.(
    check(list(string), "undrawn forms", [], Hash_set.to_list(missing))
  );
};

let tests = (
  "MapTerm",
  [
    Alcotest.test_case("The generator draws every form", `Slow, coverage),
    ...QuickAndSlow.law(
         ~quick=150,
         ~count=10000,
         "one callback per occurrence",
         QCheck.make(QCheck.Gen.pair(Terms.core(4), Terms.derivation(4))),
         holds,
       ),
  ],
);
