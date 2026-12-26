open Language;

/* Every generated occurrence has a fresh id. The callback types distinguish
   the sorts, even when their terms have the same name. Keep multiplicities:
   visiting one child twice must not make up for missing its sibling. */
[@deriving sexp_of]
type visit =
  | Node(Sexp.t)
  | Equals(Sexp.t)
  | Wrapper(Sexp.t);

let annotation = tag => Id.sexp_of_t(IdTagged.IdTag.rep_id(tag));
let core = Grammar.sexp_of_any_t(annotation);
let drv = DrvGrammar.sexp_of_any_t(annotation);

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
    | List([Atom("Labeled"), eq, label, value]) => {
        add(Equals(eq));
        walk(label);
        walk(value);
      }
    /* A sum's constructor name is presented as a type variable so its tile
       can be renamed along with the types. */
    | List([Atom("Variant"), _, ann, payload]) => {
        let { ConstructorMap.ids, _ } =
          ConstructorMap.variant_ann_of_sexp(ann);
        add(Node(Id.sexp_of_t(List.hd_exn(ids))));
        walk(payload);
      }
    /* Derivations have their own walk. The environment of a closure or
       fixpoint and the cached type of a constructor are runtime metadata. */
    | List([Atom("Drv" | "DrvQuote" | "Constructor"), ..._]) => ()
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
      "%s visited %s %d times, expected %d",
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
let test = (~wrapped, name, sexp, callbacks, run) => {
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

let check_core = (~wrapped=false, name, sexp, map, x) => {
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
    sexp,
    callbacks,
    (add, enabled) => {
      let on = (sort, f) => enabled(sort) ? Some(f) : None;
      let _ =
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
          ~f_any=?on(`Any, wrapper(core, add)),
          x,
        );
      ();
    },
  );
};

let check_drv = (~wrapped=false, name, sexp, map, x) =>
  test(
    ~wrapped,
    name,
    sexp,
    [`Exp, `Pat, `Typ, `TPat, `Any],
    (add, enabled) => {
      let on = (sort, f) => enabled(sort) ? Some(f) : None;
      let _ =
        map(
          ~f_exp=?on(`Exp, visit(add)),
          ~f_pat=?on(`Pat, visit(add)),
          ~f_typ=?on(`Typ, visit(add)),
          ~f_tpat=?on(`TPat, visit(add)),
          ~f_any=?on(`Any, wrapper(drv, add)),
          x,
        );
      ();
    },
  );

let payload: Sexp.t => Sexp.t =
  fun
  | List([Atom(_), term]) => term
  | _ => failwith("Expected a sort wrapper");

let holds = (any: Any.t) => {
  let sexp = core(any);
  check_core(~wrapped=true, "Any", sexp, Any.map_term, any);
  let root = payload(sexp);
  switch (any) {
  | Exp(e) =>
    check_core("Exp", root, Exp.map_term, e);
    switch (e.term) {
    | Filter(k, _) =>
      check_core(
        "StepperFilterKind",
        Grammar.sexp_of_stepper_filter_kind_t(annotation, k),
        TermBase.StepperFilterKind.map_term,
        k,
      )
    /* Only filters have another entry point. */
    | _ => ()
    };
  | Pat(p) => check_core("Pat", root, Pat.map_term, p)
  | Typ(t) => check_core("Typ", root, Typ.map_term, t)
  | TPat(tp) => check_core("TPat", root, TPat.map_term, tp)
  | Rul(r) => check_core("Rul", root, Rul.map_term, r)
  | Mod(m) => check_core("Mod", root, Mod.map_term, m)
  | Sig(s) => check_core("Sig", root, Sig.map_term, s)
  | MPat(mp) => check_core("MPat", root, MPat.map_term, mp)
  | Label(l) => check_core("Label", root, Label.map_term, l)
  | Any () => ()
  | Drv(d) =>
    check_drv(~wrapped=true, "Drv.Any", root, Drv.Any.map_term, d);
    let root = payload(root);
    switch (d) {
    | Exp(e) => check_drv("Drv.Exp", root, Drv.Exp.map_term, e)
    | Pat(p) => check_drv("Drv.Pat", root, Drv.Pat.map_term, p)
    | Typ(t) => check_drv("Drv.Typ", root, Drv.Typ.map_term, t)
    | TPat(tp) => check_drv("Drv.TPat", root, Drv.TPat.map_term, tp)
    };
  };
  true;
};

let cases = depth =>
  QCheck.make(
    ~print=x => Sexp.to_string_hum(core(x)),
    QCheck_Util.Terms.any(depth),
  );

let tests = (
  "Map term",
  QuickAndSlow.law(
    ~quick=125,
    ~count=10000,
    ~slow_cases=cases(2),
    "each callback visits each node once",
    cases(0),
    holds,
  ),
);
