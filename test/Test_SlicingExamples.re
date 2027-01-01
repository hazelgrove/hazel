// The paper's worked examples parse without holes and synthesise their stated types.
open Web;
open Alcotest;
open Language;
open Poly;

let parse = (src: string): Exp.t =>
  switch (Haz3lcore.Parser.to_term(src, ~root=Exp)) {
  | Some(e) => e
  | None => Alcotest.failf("example did not parse")
  };

let bad_nodes = (e: Exp.t): list(string) => {
  let acc = ref([]);
  let _ =
    Exp.map_term(
      ~f_exp=
        (continue, e) => {
          switch (Exp.term_of(e)) {
          | Invalid(s) => acc := acc^ @ ["Invalid(" ++ s ++ ")"]
          | MultiHole(_) => acc := acc^ @ ["MultiHole"]
          | EmptyHole => acc := acc^ @ ["EmptyHole"]
          | _ => ()
          };
          continue(e);
        },
      ~f_typ=
        (continue, t) => {
          switch (Typ.term_of(t)) {
          | Unknown(Hole(_)) => acc := acc^ @ ["typ hole"]
          | _ => ()
          };
          continue(t);
        },
      e,
    );
  acc^;
};

let root_type = (e: Exp.t): Typ.t => {
  let (m, _) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), e);
  switch (Statics.Map.lookup_exp(Exp.rep_id(e), m)) {
  | Some({ elab_syn_ty, _ }) => elab_syn_ty
  | None => Alcotest.failf("example root missing from the info map")
  };
};

let example_case = ((name, src): (string, string)) =>
  test_case(
    name,
    `Quick,
    () => {
      let e = parse(src);
      check(
        list(string),
        name ++ ": no holes or invalid nodes",
        [],
        bad_nodes(e),
      );
      check(
        bool,
        name ++ ": root type is not a gap",
        false,
        TypGap.is_gap(root_type(e)),
      );
    },
  );

let slide_case = ((name, slide): (string, CellEditor.Model.persistent)) =>
  test_case(
    name ++ " slide",
    `Quick,
    () => {
      let text = slide.editor.zipper.backup_text;
      check(
        bool,
        name ++ ": slide is not empty",
        true,
        String.strip(text) != "",
      );
      let e = parse(text);
      check(
        list(string),
        name ++ ": slide has no holes or invalid nodes",
        [],
        bad_nodes(e),
      );
    },
  );

let term_ids = (e: Exp.t): list(Id.t) => {
  let acc = ref([]);
  let seen = (continue, x) => {
    acc := [IdTagged.rep_id(x), ...acc^];
    continue(x);
  };
  let _ =
    Exp.map_term(
      ~f_exp=seen,
      ~f_pat=seen,
      ~f_typ=seen,
      ~f_tpat=seen,
      ~f_mod=seen,
      ~f_sig=seen,
      ~f_mpat=seen,
      e,
    );
  acc^;
};

let bad_spots = (e: Exp.t): list((string, list(Id.t))) => {
  let acc = ref([]);
  let bad = name => String.is_prefix(String.lowercase(name), ~prefix="bad");
  let rec mpat_name = (mp: MPat.t) =>
    switch (mp.term) {
    | Var(x) => Some(x)
    | Asc(mp, _) => mpat_name(mp)
    | _ => None
    };
  let _ =
    Exp.map_term(
      ~f_exp=
        (continue, x) => {
          switch (Exp.term_of(x)) {
          | Let({ term: Var(name), _ }, def, _) when bad(name) =>
            acc := [(name, term_ids(def)), ...acc^]
          | ModuleExp(mp, def, _) =>
            switch (mpat_name(mp)) {
            | Some(name) when bad(name) =>
              acc := [(name, [Exp.rep_id(x), ...term_ids(def)]), ...acc^]
            | _ => ()
            }
          | _ => ()
          };
          continue(x);
        },
      e,
    );
  List.rev(acc^);
};

let error_spots_case =
  test_case(
    "All forms: every bad binding holds a static error",
    `Quick,
    () => {
      let e = parse(SlicingExamples.all_forms);
      let (m, _) =
        Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), e);
      let spots = bad_spots(e);
      check(int, "bad bindings found", 6, List.length(spots));
      List.iter(spots, ~f=((name, ids)) =>
        check(
          bool,
          name ++ " holds an error",
          true,
          List.exists(ids, ~f=id =>
            switch (Statics.Map.lookup(id, m)) {
            | Some(info) => Info.is_error(info)
            | None => false
            }
          ),
        )
      );
    },
  );

let tests = (
  "SlicingExamples",
  [error_spots_case, ...List.map(SlicingExamples.all, ~f=example_case)]
  @ List.map(
      List.filter(snd(Lazy.force(Init.startup).scratch), ~f=((name, _)) =>
        List.Assoc.mem(SlicingExamples.all, name, ~equal=String.equal)
      ),
      ~f=slide_case,
    ),
);
