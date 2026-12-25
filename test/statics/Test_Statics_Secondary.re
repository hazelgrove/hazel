/* No elaborated node keeps its secondary: the whitespace and comments
   around it in the source. */
open Alcotest;
open Language;
open Test_Statics_Prelude;

/* The nodes in a term that have secondary: of every sort (all), of each
   sort, and of its quoted derivations (drv). And the variants of its sum
   types that do (ctr), which are not nodes. */
type counts = {
  all: int,
  exp: int,
  pat: int,
  typ: int,
  tpat: int,
  rul: int,
  mod_: int,
  sig_: int,
  mpat: int,
  ctr: int,
  drv: int,
};

/* Counts over the expressions and patterns it is shown. */
type counter = {
  see_exp: Exp.t => unit,
  see_pat: Pat.t => unit,
  counts: unit => counts,
};

let counter = (): counter => {
  let (all, exp, pat, typ, tpat, rul, mod_, sig_, mpat, ctr, drv) = (
    ref(0),
    ref(0),
    ref(0),
    ref(0),
    ref(0),
    ref(0),
    ref(0),
    ref(0),
    ref(0),
    ref(0),
    ref(0),
  );
  let count = (n, continue, x) => {
    if (IdTagged.has_secondary(x)) {
      incr(n);
    };
    continue(x);
  };
  let count_ann = (n, a: IdTagged.IdTag.t): unit => {
    let (before, after) = a.secondary;
    if (!(List.is_empty(before) && List.is_empty(after))) {
      incr(n);
    };
  };
  /* map_term stops at a constructor's type and at a quoted derivation, and
     shows a variant's secondary only as that of a type variable, so these
     look at all three themselves. The catch-alls on expressions and patterns
     miss nothing: whatever a form carries, all counts its annotations
     too. Grammar's maps take 'a-annotated terms to 'b-annotated ones, so
     they typecheck only if they visit every annotation they keep. */
  let rec f_exp = (continue: Exp.t => Exp.t, e: Exp.t): Exp.t => {
    switch (e.term) {
    | Constructor(_, Some(Some(t))) => ignore(in_typ(t))
    | DrvQuote(d, _) =>
      ignore(DrvGrammar.map_any_annotation(count_ann(drv), d))
    | _ => ()
    };
    count(exp, continue, e);
  }
  and f_pat = (continue: Pat.t => Pat.t, p: Pat.t): Pat.t => {
    switch (p.term) {
    | Constructor(_, Some(Some(t))) => ignore(in_typ(t))
    | _ => ()
    };
    count(pat, continue, p);
  }
  and f_typ = (continue: Typ.t => Typ.t, t: Typ.t): Typ.t => {
    switch (t.term) {
    | Sum(variants) =>
      List.iter(
        variants,
        ~f=
          fun
          | ConstructorMap.Variant(_, { secondary: ([], []), _ }, _)
          | BadEntry(_) => ()
          | Variant(_) => incr(ctr),
      )
    /* Listed, as all does not count a variant's secondary. */
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Var(_)
    | List(_)
    | Arrow(_)
    | Prod(_)
    | Label(_)
    | Parens(_)
    | Projector(_)
    | Rec(_)
    | Poly(_)
    | ProofOf(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | Sig(_) => ()
    };
    count(typ, continue, t);
  }
  and in_typ = (t: Typ.t): Typ.t =>
    Typ.map_term(
      ~f_exp,
      ~f_pat,
      ~f_typ,
      ~f_tpat=count(tpat),
      ~f_rul=count(rul),
      ~f_mod=count(mod_),
      ~f_sig=count(sig_),
      ~f_mpat=count(mpat),
      t,
    );
  {
    see_exp: e => {
      ignore(Grammar.map_exp_annotation(count_ann(all), e));
      ignore(
        Exp.map_term(
          ~f_exp,
          ~f_pat,
          ~f_typ,
          ~f_tpat=count(tpat),
          ~f_rul=count(rul),
          ~f_mod=count(mod_),
          ~f_sig=count(sig_),
          ~f_mpat=count(mpat),
          e,
        ),
      );
    },
    see_pat: p => {
      ignore(Grammar.map_pat_annotation(count_ann(all), p));
      ignore(
        Pat.map_term(
          ~f_exp,
          ~f_pat,
          ~f_typ,
          ~f_tpat=count(tpat),
          ~f_rul=count(rul),
          ~f_mod=count(mod_),
          ~f_sig=count(sig_),
          ~f_mpat=count(mpat),
          p,
        ),
      );
    },
    counts: () => {
      all: all^,
      exp: exp^,
      pat: pat^,
      typ: typ^,
      tpat: tpat^,
      rul: rul^,
      mod_: mod_^,
      sig_: sig_^,
      mpat: mpat^,
      ctr: ctr^,
      drv: drv^,
    },
  };
};

let with_secondary = (e: Exp.t): counts => {
  let c = counter();
  c.see_exp(e);
  c.counts();
};

let pat_with_secondary = (p: Pat.t): counts => {
  let c = counter();
  c.see_pat(p);
  c.counts();
};

/* Over the elaboration each expression and pattern has in the statics
   map. Evaluation is sent the expressions' (EvalInfo.of_info_map). A node
   counts once for each entry it is under. */
let map_with_secondary = (m: Statics.Map.t): counts => {
  let c = counter();
  Id.Map.fold(m, ~init=(), ~f=(~key as _, ~data as info: Info.t, ()) =>
    switch (info) {
    | InfoExp({ elab_term, _ }) => c.see_exp(elab_term)
    | InfoPat({ elab_term, _ }) => c.see_pat(elab_term)
    | InfoDrv(_)
    | InfoTyp(_)
    | InfoTPat(_)
    | InfoMod(_)
    | InfoSig(_)
    | InfoMPat(_)
    | InfoLabel(_)
    | Secondary(_) => ()
    }
  );
  c.counts();
};

let total = (c: counts): int => c.all + c.ctr;

let show_counts = (c: counts): string =>
  [
    ("all", c.all),
    ("exp", c.exp),
    ("pat", c.pat),
    ("typ", c.typ),
    ("tpat", c.tpat),
    ("rul", c.rul),
    ("mod", c.mod_),
    ("sig", c.sig_),
    ("mpat", c.mpat),
    ("ctr", c.ctr),
    ("drv", c.drv),
  ]
  |> List.filter(~f=((_, n)) => n > 0)
  |> List.map(~f=((sort, n)) => Printf.sprintf("%s %d", sort, n))
  |> String.concat(~sep=", ");

/* Parsed as a slide's text is when it loads (PersistentZipper.parse_text):
   by FastParse, which keeps each node's secondary and makes the
   projectors the text invokes, or else by the recovering parser. */
let parse = (text: string): option(Exp.t) => {
  let text =
    text |> Util.StringUtil.trim_leading |> Util.StringUtil.strip_final_newline;
  switch (
    Haz3lcore.FastParse.of_text(
      ~materialize=Haz3lcore.Triggers.invoked_projector,
      ~root=Exp,
      text,
    )
  ) {
  | Some(seg) => Some(Haz3lcore.MakeTerm.go(seg).term)
  | None =>
    Haz3lcore.MarkerParse.of_text(~root=Exp, text)
    |> Option.map(~f=z =>
         Haz3lcore.MakeTerm.from_zip_for_sem(z, ~root=Exp).term
       )
  };
};

/* The secondary left in e's elaboration and in the elaborations its
   statics map holds: empty when there is none. */
let elaborated_secondary = (e: Exp.t): string => {
  let (m, elab) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), e);
  switch (
    show_counts(with_secondary(elab)),
    show_counts(map_with_secondary(m)),
  ) {
  | ("", "") => ""
  | (root, entries) =>
    Printf.sprintf("elaboration: %s; statics map entries: %s", root, entries)
  };
};

/* A program whose source has secondary where `at` counts it, and whose
   elaborations have none. */
let no_secondary_case = (name: string, ~at: counts => int, source: string) =>
  test_case(
    name,
    `Quick,
    () => {
      let e =
        switch (parse(source)) {
        | Some(e) => e
        | None => parse_exp(source)
        };
      check(
        bool,
        "the source has the secondary this is about",
        true,
        at(with_secondary(e)) > 0,
      );
      check(
        string,
        "elaborated nodes with secondary",
        "",
        elaborated_secondary(e),
      );
    },
  );

/* Comments inside each form that carries source syntax into an
   elaboration other than as an elaborated child: type aliases inlined
   into ascriptions, type functions and applications, labels in tuples
   and patterns, constructors, and modules. */
let forms = {|# a comment #
type Point =   # the two coordinates #
  (x = Int,   # across #
   y = Int)
in
type Shape = Dot(Point) + Line(Point, Point)   # two kinds #
in
module Geo = {   # a module #
  let origin : Point = (x = 0, y = 0)
} in
let id = typfun A ->   # a type function #
  fun (v :   # the type of a pattern #
    A) -> v
in
let shift = fun (x = a, y = b) : Point ->   # a labeled pattern #
  (x = a + 1, y = b)
in
let n =
  case Line(Geo.origin, shift(Geo.origin))   # a constructor #
  | Dot(   # a constructor pattern #
      _) => 0
  | Line(_, q) => id@<Int>(q.x)   # a type application #
  end
in
n * 10   # 10 #|};

let forms_test = () => {
  let e =
    switch (parse(forms)) {
    | Some(e) => e
    | None => fail("did not parse")
    };
  check(
    bool,
    "the source has secondary",
    true,
    total(with_secondary(e)) > 0,
  );
  check(
    bool,
    "among it, on the variants of a sum type",
    true,
    with_secondary(e).ctr > 0,
  );
  let elab = elaborate(e);
  check(
    string,
    "elaborated nodes with secondary",
    "",
    elaborated_secondary(e),
  );
  let (result, _) = Evaluator.evaluate(~env=Builtins.env_init, elab);
  check(
    option(int),
    "and it still means 10",
    Some(10),
    switch (DHExp.strip_ascriptions(result).term) {
    | Atom(Int(n)) => Some(Bigint.to_int_exn(n))
    /* Only an integer can be 10, so any other form fails the check. */
    | _ => None
    },
  );
};

let rec find_hz = (dir: string): list(string) =>
  switch (Stdlib.Sys.readdir(dir)) {
  | entries =>
    entries
    |> Array.to_list
    |> List.concat_map(~f=entry => {
         let path = Filename.concat(dir, entry);
         switch (Stdlib.Sys.is_directory(path)) {
         | true => find_hz(path)
         | false => Filename.check_suffix(entry, ".hz") ? [path] : []
         | exception (Sys_error(_)) => []
         };
       })
  | exception (Sys_error(_)) => []
  };

let read_file = (path: string): string => {
  let ic = Stdlib.open_in_bin(path);
  let s = Stdlib.really_input_string(ic, Stdlib.in_channel_length(ic));
  Stdlib.close_in(ic);
  s;
};

/* Every program in hazel-programs, the docs slides among them: from the
   repository root, or from _build/default/test, where dune runs the
   tests. A program that does not parse is reported, not passed over. All of
   them take over 30 s of processor time, most of it for a few of the
   largest, which only the slow parser reads, so the quick run leaves out those
   over [max_size] bytes. */
let corpus_test = (~max_size: int, ()) => {
  let files =
    ["hazel-programs", "../../../hazel-programs"]
    |> List.find(~f=Stdlib.Sys.file_exists)
    |> Option.value_map(~default=[], ~f=find_hz)
    |> List.sort(~compare=String.compare);
  let checked =
    List.filter(files, ~f=path =>
      String.length(read_file(path)) <= max_size
    );
  check(bool, "most are checked", true, List.length(checked) >= 60);
  let source_secondary = ref(0);
  let unparsed = ref([]);
  let failures =
    List.filter_map(checked, ~f=path =>
      switch (parse(read_file(path))) {
      | None =>
        unparsed := [Filename.basename(path), ...unparsed^];
        None;
      | Some(e) =>
        source_secondary := source_secondary^ + total(with_secondary(e));
        switch (elaborated_secondary(e)) {
        | "" => None
        | found => Some(Filename.basename(path) ++ ": " ++ found)
        };
      }
    );
  check(bool, "the corpus is found", true, List.length(files) >= 60);
  check(
    list(string),
    "programs that do not parse",
    [],
    List.rev(unparsed^),
  );
  check(bool, "the corpus has secondary", true, source_secondary^ > 0);
  check(list(string), "programs with elaborated secondary", [], failures);
};

/* A type with a comment before it. */
let commented_int = (): Typ.t =>
  IdTagged.mk(
    [Id.mk()],
    (
      [
        Secondary.{
          id: Id.mk(),
          content: Comment("# c #"),
        },
      ],
      [],
    ),
    Atom(Int): Typ.term,
  );

/* The type an elaborated constructor carries is reached: map_term alone
   passes it by. */
let constructor_type_test = () => {
  let e =
    (Constructor("A", Some(Some(commented_int()))): Exp.term) |> Exp.fresh;
  let p =
    (Constructor("A", Some(Some(commented_int()))): Pat.term) |> Pat.fresh;
  check(int, "the expression's type has it", 1, with_secondary(e).typ);
  check(int, "the pattern's type has it", 1, pat_with_secondary(p).typ);
  check(
    string,
    "the expression without",
    "",
    show_counts(with_secondary(StaticsBase.exp_without_secondary(e))),
  );
  check(
    string,
    "the pattern without",
    "",
    show_counts(pat_with_secondary(StaticsBase.pat_without_secondary(p))),
  );
};

let tests = (
  "Statics.Secondary",
  [
    test_case("no elaborated node keeps secondary", `Quick, forms_test),
    test_case(
      "no elaborated node keeps secondary, over hazel-programs but the largest",
      `Quick,
      corpus_test(~max_size=4_000),
    ),
    test_case(
      "no elaborated node keeps secondary, over hazel-programs",
      `Slow,
      corpus_test(~max_size=Int.max_value),
    ),
    no_secondary_case(
      "nor the variants of a sum type",
      ~at=c => c.ctr,
      {|type T =   # one #
  A(Int)   # two #
  + B   # three #
in
(B : T)|},
    ),
    test_case(
      "nor the type an elaborated constructor carries",
      `Quick,
      constructor_type_test,
    ),
    no_secondary_case(
      "nor the label and = of a tuple's entry",
      ~at=total,
      {|(x   # label #
  =   # value #
  1, y = 2)|},
    ),
    no_secondary_case(
      "nor the label and = of a tuple pattern's entry",
      ~at=total,
      {|fun (x   # label #
  =   # value #
  a, y = b) -> a|},
    ),
    no_secondary_case(
      "nor the label a dot names",
      ~at=total,
      {|let p = (x = 1) in
p.   # field #
  x|},
    ),
    no_secondary_case(
      "nor inside a partial application that is cast",
      ~at=total,
      {|let f = fun (a : Int, b : Int) -> a + b in
f(b   # label #
  =   # value #
  2, a = _)|},
    ),
    no_secondary_case(
      "nor the argument of a labeled-tuple builtin, in the statics map",
      ~at=total,
      {|let t = (a = 1, b = 2) in
omit_labels(t,   # keep #
  `b`)|},
    ),
    no_secondary_case(
      "nor the argument of a grouping builtin, in the statics map",
      ~at=total,
      {|group_by_label([(a = 1, b = 2)],   # by #
  `a`)|},
    ),
    no_secondary_case(
      "nor a deferred call to a labeled-tuple builtin",
      ~at=total,
      {|let t = (a = 1, b = 2) in
project_labels(_,   # deferred #
  `a`)(t)|},
    ),
    no_secondary_case(
      "nor a quoted derivation",
      ~at=c => c.drv,
      {|of_alfa_exp 1  +  2 end|},
    ),
    no_secondary_case(
      "nor the type a fixed point ascribes its body",
      ~at=c => c.typ,
      {|fix (f : Int   # from #
  -> Int) -> fun x -> x|},
    ),
    no_secondary_case(
      "nor the cast to a sum type that a mismatch inserts",
      ~at=c => c.ctr,
      {|type T = A(Int)   # one #
  + B   # two #
in
let x : T =   # not a T #
  1
in x|},
    ),
    no_secondary_case(
      "nor a module in the proof type a mismatch casts to",
      ~at=c => c.mod_ + c.mpat,
      {|let p : proof_of module M = {   # a module #
  let x = 1 } in true end = 1 in p|},
    ),
    no_secondary_case(
      "nor a quoted derivation in the proof type a mismatch casts to",
      ~at=c => c.drv,
      {|let p : proof_of of_alfa_exp 1   # kept #
  + 2 end end = 1 in p|},
    ),
    no_secondary_case(
      "nor the binder of a function definition, in the statics map",
      ~at=c => c.pat,
      {|let f(x   # an argument #
  : Int)   # the result #
  : Int = x + 1 in f(1)|},
    ),
  ],
);
