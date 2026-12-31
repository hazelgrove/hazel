open Language;
open Alcotest;
let dynamic = Typ.fresh(Unknown(Dynamic));
let hole = Typ.fresh(Unknown(Hole(EmptyHole)));
let ctx = Builtins.ctx_init(None);

/* A written answer survives meeting a hole in either order, also under a list. */
let answers = () => {
  let gap = TyVar.of_written("Gap");
  let ctx = Ctx.extend_alias(ctx, gap, Id.mk(), hole);
  let alias = Typ.resolve_vars(ctx, Typ.fresh(Var(gap)));
  let list = ty => Typ.fresh(List(ty));
  let retained = (answer, gap) =>
    List.iter([(gap, answer), (answer, gap)], ~f=((a, b)) =>
      check(
        bool,
        "meet",
        true,
        Option.exists(Typ.meet(ctx, a, b), ~f=Typ.equal(answer)),
      )
    );
  List.iter(
    [Fn.id, list],
    ~f=wrap => {
      let (answer, gap) = (wrap(dynamic), wrap(hole));
      check(bool, "different syntax", false, Typ.equal(answer, gap));
      check(
        bool,
        "same demands",
        true,
        Typ.equal_up_to_aliases(ctx, answer, gap),
      );
      check(
        bool,
        "same demands in either direction",
        true,
        Typ.is_more_precise(ctx, gap, answer)
        && Typ.is_more_precise(ctx, answer, gap),
      );
      check(bool, "complete", false, Typ.has_hole(answer));
      check(bool, "incomplete", true, Typ.has_hole(gap));
      retained(answer, gap);
      retained(answer, wrap(alias));
    },
  );
};

/* Showing a meet and refining a declaration must agree with reuse under a list. */
let preferences = () => {
  let x = TyVar.of_written("X");
  let identity =
    Typ.fresh(TypAbs(TPat.fresh(Var(x)), Typ.fresh(Var(x))));
  let apply = t =>
    Typ.resolve_vars(ctx, Typ.fresh(TypParamAp(identity, t)));
  let (d, h) = (apply(dynamic), apply(hole));
  let list = t => Typ.fresh(List(t));
  List.iter(
    [(d, h), (h, d)],
    ~f=((a, b)) => {
      let t = Typ.refine_member(ctx, a, b);
      check(
        bool,
        "refining applications",
        true,
        Typ.equal(dynamic, Typ.normalize(ctx, t)),
      );
    },
  );
  List.iter(
    [(list(dynamic), list(hole)), (list(hole), list(dynamic))],
    ~f=((a, b)) => {
      let met = Option.value_exn(Typ.meet(ctx, a, b));
      check(
        bool,
        "showing the meet",
        true,
        Typ.equal(list(dynamic), Typ.shared_names(ctx, ~met, a, b)),
      );
    },
  );
};

/* Normalization may share applications but must preserve which arguments are holes. */
let normalized = () => {
  let check_payload = (source, applied) =>
    switch (Typ.view(ctx, applied)) {
    | Sum(cs) =>
      let t =
        Option.value_exn(Option.join(ConstructorMap.get_entry("Some", cs)));
      check(bool, Typ.pretty_print(t), true, Typ.equal(source, t));
    | _ => fail("lost Option: " ++ Typ.pretty_print(applied))
    };
  let option = t =>
    Typ.fresh(TypParamAp(Typ.fresh(Var(TyVar.of_written("Option"))), t));
  List.iter(
    [(dynamic, hole), (hole, dynamic)],
    ~f=((a, b)) => {
      let ty = Typ.fresh(Arrow(option(a), option(b)));
      switch (Typ.view(ctx, Typ.normalize(ctx, Typ.resolve_vars(ctx, ty)))) {
      | Arrow(x, y) =>
        check_payload(a, x);
        check_payload(b, y);
      | _ => fail("normalization lost the arrow")
      };
    },
  );
};

/* Programs draw both good and bad uses of a value behind a type hole. */
let programs = {
  open QCheck.Gen;
  let gen = st => {
    let arg = QCheck_Util.gen_program(~stuck=bool(st), st);
    let use =
      oneof_list(
        [
          "x + 1",
          "!x",
          "x + true",
          "(x : Bool)",
          "[x]",
          "Some(x) : Option(?)",
          "None : Option(?)",
        ],
        st,
      );
    Printf.sprintf("let check = fun (x : ?) -> %s in check((%s))", use, arg);
  };
  QCheck.make(~print=Fn.id, gen);
};

/* A module receiver is a value. Edit only type arguments and views in a path.
   The generic walk leaves stored constructor types to its caller. */
let fill = (~result=false, ~provenance: TermBase.type_provenance=Dynamic, e) => {
  let rec edit = (continue, ty) =>
    switch (Typ.written_term(ty)) {
    | Path(Select(_)) => TypWalk.map_path_types(map_typ, ty)
    | Unknown(Hole(EmptyHole)) => Typ.with_term(ty, Unknown(provenance))
    | Unknown(Internal) when result => Typ.with_term(ty, Unknown(Dynamic))
    | _ => continue(ty)
    }
  and map_typ = t => Typ.map_term(~f_typ=edit, t);
  Exp.map_term(
    ~f_typ=edit,
    ~f_exp=(continue, e) => continue(Exp.map_constructor_typ(map_typ, e)),
    ~f_pat=
      (continue, p) => continue(Exp.map_constructor_pat_typ(map_typ, p)),
    e,
  );
};

/* The edit must remove a real hole and leave no fillable type in its place. */
let holes_removed = (before, after) => {
  let holes =
    Id.Map.filter(~f=i => Cls.equal(Info.cls_of(i), Typ(EmptyHole)));
  let missing = holes(before);
  !Id.Map.is_empty(missing)
  && Id.Map.is_empty(holes(after))
  && Id.Map.for_alli(missing, ~f=(~key, ~data as _) =>
       Option.exists(Id.Map.find(after, key), ~f=i =>
         Cls.equal(Info.cls_of(i), Typ(DynamicType))
       )
     )
  || QCheck.Test.fail_report("holes_removed");
};

/* Compare every mark at its source id, including the absence of marks. */
let same_marks = (a, b) => {
  let marks =
    Id.Map.filter_map(~f=i => {
      let ms = Info.marks_of(i);
      List.is_empty(ms) ? None : Some(ms);
    });
  Id.Map.equal(
    List.equal(Test_Statics_Prelude.equal_mark),
    marks(a),
    marks(b),
  )
  || QCheck.Test.fail_report("same_marks");
};

/* Compare the returned syntax, including casts and holes in expressions,
   after making the same edit to surviving annotations. Elaboration can
   turn a written type hole into Internal, e.g. the element type of [x]. */
let same_result = (v, w) =>
  Equality.syntactic.exp(fill(~result=true, v), fill(~result=true, w))
  || QCheck.Test.fail_report("same_result");

/* Evaluator.finish gives each result fresh ids. Locate each required operand
   in the expression walk, independently of ids and sharing in its types. */
let cast_positions = (e, observation: Final.observation) => {
  let operands =
    List.filter_map(
      observation.required,
      ~f=
        fun
        | (site, Failed_ascription(_)) => Some(Exp.rep_id(site))
        | (_, Rejected(_)) => None,
    );
  if (List.is_empty(operands)) {
    Some([]);
  } else {
    let ids = ref([]);
    ignore(
      Exp.map_term(
        e,
        ~f_exp=(continue, node) => {
          ids := [Exp.rep_id(node), ...ids^];
          continue(node);
        },
      ),
    );
    List.map(operands, ~f=id =>
      List.findi(ids^, ~f=(_, x) => Id.equal(x, id)) |> Option.map(~f=fst)
    )
    |> Option.all;
  };
};

/* Check the actual display against the same observation that supplies the sites. */
let observed_stop = (info, e) => {
  let observation = Final.observe(info, e);
  (
    Test_TypeSafety.classify_observed(info, e, observation),
    cast_positions(e, observation),
  );
};

/* Both results must explain the same stop at corresponding operands. */
let failed_cast_site = (info, v, info', w) =>
  switch (observed_stop(info, v), observed_stop(info', w)) {
  | ((Value, Some([])), (Value, Some([]))) => true
  | ((Indeterminate(a), Some(xs)), (Indeterminate(b), Some(ys))) =>
    Poly.equal(a, b) && List.equal(Int.equal, xs, ys)
  | _ => false
  };

/* The editor and Menhir must both read the printed annotation as written. */
let reads_as = (ty, text) => {
  let editor = Test_Statics_Prelude.parse_typ(text);
  let menhir = Test_ParserAgreement.menhir_term("1 : " ++ text);
  Typ.equal(ty, editor)
  && (
    switch (menhir) {
    | Some({ term: Asc(_, t), _ }) => Typ.equal(t, ty)
    | _ => false
    }
  )
  || QCheck.Test.fail_reportf("round_trip: %s", text);
};

/* Read back both the editor rendering and the diagnostic spelling. */
let round_trip = ty =>
  reads_as(ty, QCheck_Util.show_core_typ(ty))
  && reads_as(ty, Typ.pretty_print(ty));

/* The dynamic type is a built-in name in both readers, like Int. */
let built_in = () => {
  let errors = name => {
    let source = "type " ++ name ++ " = Bool in (1 : " ++ name ++ ")";
    let count = e =>
      List.length(
        Statics.Map.error_ids(fst(StandaloneProgram.statics_and_elab(e))),
      );
    (
      count(AtOnce.exp(source)),
      Option.map(Test_ParserAgreement.menhir_term(source), ~f=count),
    );
  };
  let expected = errors("Int");
  check(
    bool,
    "reserved",
    true,
    fst(expected) > 0 && !Option.equal(Int.equal, snd(expected), Some(0)),
  );
  check(
    pair(int, option(int)),
    "same errors",
    expected,
    errors(BaseAtom.dynamic_token),
  );
};

/* A complete program can fail at the demand for a number. */
let failed_cast = () => {
  let (info, e) =
    StandaloneProgram.statics_and_elab(
      AtOnce.exp(
        "let f = fun (x : "
        ++ BaseAtom.dynamic_token
        ++ ") -> x + 1 in f(true)",
      ),
    );
  check(int, "static errors", 0, List.length(Statics.Map.error_ids(info)));
  let result = Test_Evaluator_Prelude.evaluate(e);
  check(
    bool,
    "visible failed cast",
    true,
    switch (Test_TypeSafety.classify(info, result)) {
    | Indeterminate(Failed_cast) => true
    | _ => false
    },
  );
};

/* A stale observation cannot identify an operand, and moving the same failed
   cast between two identical values must change the reported position. */
let blame = () => {
  let cast = "((true : " ++ BaseAtom.dynamic_token ++ ") : Int)";
  let pair = (a, b) =>
    Test_Evaluator_Prelude.parse_and_evaluate("(" ++ a ++ ", " ++ b ++ ")");
  let left = pair(cast, "true");
  let right = pair("true", cast);
  let info = Statics.Map.empty;
  let original = Final.observe(info, left);
  let refreshed = Exp.replace_all_ids(left);
  let sites = cast_positions(left, original);
  check(
    bool,
    "one required operand",
    true,
    switch (sites) {
    | Some([_]) => true
    | _ => false
    },
  );
  check(
    option(list(int)),
    "stale ids",
    None,
    cast_positions(refreshed, original),
  );
  check(
    bool,
    "same operand after refresh",
    true,
    failed_cast_site(info, left, info, refreshed),
  );
  check(
    bool,
    "different operands",
    false,
    failed_cast_site(info, left, info, right),
  );
};

/* Keep both spellings at different depths, including in argument position. */
let mixed = {
  QCheck.Gen.(
    QCheck.make(
      ~print=QCheck_Util.show_core_typ,
      map2(
        (base, steps) =>
          List.fold(steps, ~init=base, ~f=(t, wrap) =>
            Typ.fresh(wrap ? List(t) : Arrow(dynamic, t))
          ),
        oneof_list([
          Typ.fresh(Arrow(dynamic, hole)),
          IdTagged.FreshGrammar.Typ.(parens(prod([parens(dynamic), hole]))),
        ]),
        list_size(int_bound(5), bool),
      ),
    )
  );
};

/* A heterogeneous list has a complete element annotation. */
let mixed_list = () => {
  let (info, _) =
    StandaloneProgram.statics_and_elab(
      AtOnce.exp(
        "let mixed : ["
        ++ BaseAtom.dynamic_token
        ++ "] = [1, \"two\"] in mixed",
      ),
    );
  check(int, "static errors", 0, List.length(Statics.Map.error_ids(info)));
};

/* An arbitrary row or component in a library signature is already complete. */
let signatures = () =>
  List.iter(
    [
      "fst",
      "snd",
      "zip",
      "unzip",
      "assoc_opt",
      "partition_map",
      "to_lvs",
      "from_lvs",
      "group_by_label",
      "pivot_table",
      "group_on_key",
    ],
    ~f=name => {
      let ty = Option.value_exn(Ctx.lookup_var(ctx, name)).typ;
      check(bool, name, true, Typ.has_unknown(ty) && !Typ.has_hole(ty));
    },
  );

/* The original gradual boundary is now Internal. Compare that boundary
   with Any. A written ? instead requests inference. For check, keep
   the generated client fixed on both sides of this comparison. */
let replacement = text => {
  let a = AtOnce.exp(text);
  let b = fill(a);
  let (written, _) = StandaloneProgram.statics_and_elab(a);
  let gradual = e => fill(~provenance=Internal, e);
  let baseline: Exp.t =
    switch (a.term) {
    | Let(p, def, body) => {
        ...a,
        term: Let(p, gradual(def), fill(body)),
      }
    /* The constructor example has no separate client. */
    | _ => gradual(a)
    };
  let before = StandaloneProgram.statics_and_elab(baseline);
  let after = StandaloneProgram.statics_and_elab(b);
  let v = Test_Evaluator_Prelude.evaluate(snd(before));
  let w = Test_Evaluator_Prelude.evaluate(snd(after));
  holes_removed(written, fst(after))
  && same_marks(fst(before), fst(after))
  && same_result(v, w)
  && (
    failed_cast_site(fst(before), v, fst(after), w)
    || QCheck.Test.fail_report("failed_cast_site")
  );
};

/* The root of a selection can denote a module with the same name. */
let value_root = () => {
  let name = BaseAtom.dynamic_token;
  let select = root =>
    AtOnce.exp("module " ++ name ++ "={type T=Bool} in 1 : " ++ root ++ ".T");
  let e = select("?");
  let errors = e =>
    List.length(
      Statics.Map.error_ids(fst(StandaloneProgram.statics_and_elab(e))),
    );
  check(
    bool,
    "the name would select Bool",
    true,
    errors(select(name)) > errors(e),
  );
  check(
    bool,
    "leave the receiver alone",
    true,
    Equality.syntactic.exp(e, fill(e)),
  );
  let applied = arg => AtOnce.exp("1 : M@<" ++ arg ++ ">.T");
  check(
    bool,
    "edit the type argument",
    true,
    Equality.syntactic.exp(applied(name), fill(applied("?"))),
  );
};

let tests = (
  "DynamicType",
  [
    test_case("cast positions", `Quick, blame),
    test_case("meet preferences", `Quick, preferences),
    test_case("value root", `Quick, value_root),
    test_case("constructor result", `Quick, () =>
      check(bool, "replacement", true, replacement("None : Option(?)"))
    ),
    test_case(
      "closed dynamic entry",
      `Quick,
      () => {
        let text = "((" ++ BaseAtom.dynamic_token ++ "), ?)";
        check(
          string,
          "closed entry",
          text,
          Typ.pretty_print(Test_Statics_Prelude.parse_typ(text)),
        );
      },
    ),
    test_case("tuple and table signatures", `Quick, signatures),
    test_case("a mixed list", `Quick, mixed_list),
    test_case("a failed cast", `Quick, failed_cast),
    test_case("built-in name", `Quick, built_in),
    test_case("a dynamic type answers a hole", `Quick, answers),
    test_case("normalization retains both spellings", `Quick, normalized),
  ]
  @ QuickAndSlow.law(
      ~quick=3,
      ~count=400,
      "Any keeps the marks and evaluation of a gradual annotation",
      programs,
      replacement,
    )
  @ QuickAndSlow.law(
      ~quick=6,
      ~count=50,
      "two readers preserve dynamic types",
      mixed,
      round_trip,
    ),
);
