/* Statics never sees the whitespace and comments (secondary) around the
   source's terms: the parse for meaning does not record them. */
open Alcotest;
open Language;
open Haz3lcore;

/* Whether any annotation in a serialized term has secondary. A term's sexp
   is derived from its type, so it shows every annotation there is, on the
   variants of sum types and in quoted derivations too. */
let rec has_secondary = (s: Sexp.t): bool =>
  switch (s) {
  | Atom(_)
  | List([Atom("secondary"), List([List([]), List([])])]) => false
  | List([Atom("secondary"), _]) => true
  | List(ss) => List.exists(ss, ~f=has_secondary)
  };

let in_terms = (terms: list(Any.t)): bool =>
  List.exists(terms, ~f=t => has_secondary(Any.sexp_of_t(t)));

/* The terms and types an entry has of its own. Its context's types are those
   of the binders' entries. */
let terms_of = (info: Info.t): list(Any.t) =>
  switch (info) {
  | InfoExp({ user_term, elab_term, ana, elab_syn_ty, syn_ty, _ }) => [
      Exp(user_term),
      Exp(elab_term),
      Typ(ana),
      Typ(elab_syn_ty),
      Typ(syn_ty),
    ]
  | InfoPat({ user_term, elab_term, ana, elab_syn_ty, syn_ty, ty, _ }) => [
      Pat(user_term),
      Pat(elab_term),
      Typ(ana),
      Typ(elab_syn_ty),
      Typ(syn_ty),
      Typ(ty),
    ]
  | InfoTyp({ user_term, _ }) => [Typ(user_term)]
  | InfoTPat({ user_term, _ }) => [TPat(user_term)]
  | InfoMod({ user_term, _ }) => [Mod(user_term)]
  | InfoSig({ user_term, _ }) => [Sig(user_term)]
  | InfoMPat({ user_term, _ }) => [MPat(user_term)]
  | InfoDrv({ term, _ }) => [Drv(term)]
  | Secondary(_) => []
  };

/* Every program in hazel-programs, the docs slides among them, loaded as the
   editor loads it: from the repository root, or from _build/default/test,
   where dune runs the tests. A program that does not parse is reported, not
   passed over. */
let corpus_test = () => {
  let files =
    ["hazel-programs", "../../../hazel-programs"]
    |> List.concat_map(~f=ParsedCorpus.find_hz)
    |> List.sort(~compare=String.compare);
  check(bool, "the corpus is found", true, List.length(files) >= 60);
  let as_written = ref(0);
  let failures =
    List.filter_map(files, ~f=path =>
      switch (
        PersistentZipper.parse_text(
          ~source=path,
          ~root=Exp,
          In_channel.read_all(path),
        )
      ) {
      | None => Some(path ++ ": does not parse")
      | Some(z) =>
        if (in_terms([Exp(MakeTerm.go(Zipper.unselect_and_zip(z)).term)])) {
          incr(as_written);
        };
        let (map, elab) =
          Statics.mk(
            CoreSettings.on,
            Builtins.ctx_init(Some(Int)),
            MakeTerm.from_zip_for_sem(z, ~root=Exp).term,
          );
        if (in_terms([Exp(elab)])) {
          Some(path ++ ": in the elaboration");
        } else if (Id.Map.exists(map, ~f=info => in_terms(terms_of(info)))) {
          Some(path ++ ": in the statics map");
        } else {
          None;
        };
      }
    );
  check(
    bool,
    "the parse that prints programs back keeps secondary",
    true,
    as_written^ > 0,
  );
  check(list(string), "programs with secondary in statics", [], failures);
};

let tests = (
  "Statics.Secondary",
  [
    test_case(
      "no elaboration or statics-map entry has any, over hazel-programs",
      `Quick,
      corpus_test,
    ),
  ],
);
