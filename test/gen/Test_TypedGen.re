/* Self-tests for TypedGen: generated programs parse, are mark-free, and agree with Statics on structure, modes and expected types. */
open Alcotest;
open Language;
open Poly;
module G = TypedGen;

let count = G.scaled_count("TYPED_GEN_COUNT", 60);
let seed = G.seed;

let corpus =
  lazy(
    G.corpus(~cfg=G.small, ~seed, count)
    @ G.corpus(~cfg=G.large, ~seed=seed + 1, count)
  );

let parse = G.parse;

let statics = (e: Exp.t): Statics.Map.t =>
  fst(Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), e));

let marks = (m: Statics.Map.t): list(Mark.t) =>
  Id.Map.fold(m, ~init=[], ~f=(~key as _, ~data, acc) =>
    acc @ Info.marks_of(data)
  );

type loaded = {
  prog: G.program,
  exp: Exp.t,
  map: Statics.Map.t,
  sites: Stdlib.Hashtbl.t(int, Any.t),
};

let load = (p: G.program): result(loaded, string) =>
  switch (parse(p.src)) {
  | None => Error("parse failed")
  | Some(exp) =>
    switch (G.locate(p, exp)) {
    | Error(e) => Error("structure: " ++ e)
    | Ok(sites) =>
      Ok({
        prog: p,
        exp,
        map: statics(exp),
        sites,
      })
    }
  };

let loaded = lazy(List.map(Lazy.force(corpus), ~f=p => (p, load(p))));

let report = (failures: list(string)) =>
  switch (failures) {
  | [] => ()
  | fs =>
    let shown = List.take(fs, 8);
    let heads =
      List.map(fs, ~f=f => List.hd_exn(String.split(f, ~on='\n')))
      |> List.map(~f=h => List.hd_exn(String.split(h, ~on=':')))
      |> List.sort_and_group(~compare=String.compare)
      |> List.map(~f=g =>
           Printf.sprintf("%s x%d", List.hd_exn(g), List.length(g))
         );
    fail(
      Printf.sprintf(
        "%d failures (%s), first %d:\n%s",
        List.length(fs),
        String.concat(~sep=", ", heads),
        List.length(shown),
        String.concat(~sep="\n\n", shown),
      ),
    );
  };

let well_formed = () =>
  report(
    List.filter_map(Lazy.force(loaded), ~f=((p, r)) =>
      switch (r) {
      | Error(e) => Some(e ++ "\n" ++ p.src)
      | Ok(l) =>
        switch (marks(l.map)) {
        | [] => None
        | ms =>
          Some(
            String.concat(~sep="; ", List.map(ms, ~f=Mark.show))
            ++ "\n"
            ++ p.src,
          )
        }
      }
    ),
  );

let ana_of = (l: loaded, nid: int): option((Ctx.t, Typ.t)) =>
  switch (Stdlib.Hashtbl.find_opt(l.sites, nid)) {
  | Some(Exp(e)) =>
    Statics.Map.lookup_exp(Exp.rep_id(e), l.map)
    |> Option.map(~f=(i: Info.exp) => (i.ctx, i.ana))
  | Some(Pat(p)) =>
    Statics.Map.lookup_pat(Pat.rep_id(p), l.map)
    |> Option.map(~f=(i: Info.pat) => (i.ctx, i.ana))
  | _ => None
  };

let entry_expected = (l: loaded, id: Id.t): bool =>
  switch (Statics.Map.lookup_exp(id, l.map)) {
  | Some({ ancestors, ana, _ }) =>
    List.exists([id, ...ancestors], ~f=a =>
      SliceMap.given_label(l.map, a)
      && Statics.Map.lookup_exp(a, l.map)
      |> Option.exists(~f=(i: Info.exp) => Typ.fast_equal(i.ana, ana))
    )
  | None => false
  };

let expected_there =
    (l: loaded, nid: int, expected: option(G.ty)): option(G.ty) => {
  let labelled_by_hazel =
    switch (Stdlib.Hashtbl.find_opt(l.sites, nid)) {
    | Some(Exp(e)) => entry_expected(l, Exp.rep_id(e))
    | _ => false
    };
  switch (Option.map(expected, ~f=G.expand_in(l.prog))) {
  | Some(Lab([(_, entry)])) when labelled_by_hazel => Some(entry)
  | _ => expected
  };
};

let rec hazel_head = (ctx: Ctx.t, t: Typ.t): string =>
  switch (Typ.term_of(Typ.weak_head_normalize(ctx, t))) {
  | Unknown(_) => "?"
  | Atom(Int) => "Int"
  | Atom(Bool) => "Bool"
  | Atom(Float) => "Float"
  | Atom(String) => "String"
  | Arrow(_) => "->"
  | Prod(ts) => "prod" ++ Int.to_string(List.length(ts))
  | List(_) => "list"
  | Sum(_)
  | Rec(_) => "sum"
  | Var(_) => "var"
  | Poly(_) => "poly"
  | Parens(t) => hazel_head(ctx, t)
  | _ => "other"
  };

let gen_head = (p: G.program, t: G.ty): string =>
  switch (G.expand_in(p, t)) {
  | Unk => "?"
  | Int => "Int"
  | Bool => "Bool"
  | Float => "Float"
  | Str => "String"
  | Unit => "prod0"
  | Arr(_) => "->"
  | Prod(ts) => "prod" ++ Int.to_string(List.length(ts))
  | Lab(ls) => "prod" ++ Int.to_string(List.length(ls))
  | List(_) => "list"
  | Named(_) => "sum"
  | TVar(_) => "var"
  | Forall(_) => "poly"
  };

let rec hazel_known = (~bound=[], ctx: Ctx.t, t: Typ.t): list(list(G.tpos)) => {
  let t =
    switch (Typ.term_of(t)) {
    | Var(a) when List.mem(bound, a, ~equal=Poly.equal) => t
    | _ => Typ.weak_head_normalize(ctx, t)
    };
  let under = (~bound=bound, p, c) =>
    List.map(hazel_known(~bound, ctx, c), ~f=ps => [p, ...ps]);
  switch (Typ.term_of(t)) {
  | Unknown(_) => []
  | Parens(t) => hazel_known(~bound, ctx, t)
  | Arrow(a, b) => [[], ...under(G.Dom, a) @ under(Cod, b)]
  | Prod(ts) => [
      [],
      ...List.concat_mapi(ts, ~f=(i, c) =>
           under(Comp(i), TupleEntry.value(c))
         ),
    ]
  | Poly(tp, b) =>
    let bound =
      switch (TPat.tyvar_of_utpat(tp)) {
      | Some(a) => [a, ...bound]
      | None => bound
      };
    [[], ...under(~bound, Body, b)];
  | _ => [[]]
  };
};

let show_paths = (ps: list(list(G.tpos))) =>
  String.concat(
    ~sep=" ",
    List.map(ps, ~f=p =>
      "["
      ++ String.concat(
           ~sep=".",
           List.map(
             p,
             ~f=
               fun
               | G.Dom => "D"
               | Cod => "C"
               | Comp(i) => Int.to_string(i)
               | Body => "B"
               | Inj(c) => c,
           ),
         )
      ++ "]"
    ),
  );

let sorted = ps => List.sort(ps, ~compare=Poly.compare);

let all_loaded = () =>
  List.filter_map(Lazy.force(loaded), ~f=((_, r)) => Result.ok(r));

let rec path_to = (n: G.node, nid): option(list(G.node)) =>
  n.nid == nid
    ? Some([n])
    : List.find_map(n.kids, ~f=k =>
        Option.map(path_to(k, nid), ~f=p => [n, ...p])
      );

let context = (root, n: G.node) =>
  switch (path_to(root, n.nid)) {
  | None => ""
  | Some(p) =>
    let up = List.rev(p) |> (l => List.take(l, 4));
    let forms = String.concat(~sep=" < ", List.map(up, ~f=a => a.form));
    let outer = List.last_exn(up);
    forms ++ "\n" ++ G.render(outer);
  };

let rec polymorphic = (p: G.program, t: G.ty): bool =>
  switch (G.expand_in(p, t)) {
  | Forall(_) => true
  | Arr(a, b) => polymorphic(p, a) || polymorphic(p, b)
  | Prod(ts)
  | Named(_, ts) => List.exists(ts, ~f=polymorphic(p))
  | Lab(ls) => List.exists(ls, ~f=((_, t)) => polymorphic(p, t))
  | List(t) => polymorphic(p, t)
  | _ => false
  };

let typed_by_head = (p: G.program): list(int) =>
  G.nodes(p.root)
  |> List.concat_map(~f=(n: G.node) =>
       switch (n.form, n.expected, n.kids) {
       | ("exp:cons", Some(t), [_, tail]) when polymorphic(p, t) =>
         List.map(G.nodes(tail), ~f=(k: G.node) => k.nid)
       | _ => []
       }
     );

let modes_agree = () =>
  report(
    List.concat_map(
      all_loaded(),
      ~f=l => {
        let by_head = typed_by_head(l.prog);
        List.filter_map(
          G.nodes(l.prog.root)
          |> List.filter(~f=(n: G.node) =>
               !List.mem(by_head, n.nid, ~equal=Int.equal)
             ),
          ~f=n => {
            let mine =
              switch (expected_there(l, n.nid, n.expected)) {
              | Some(t) => gen_head(l.prog, t)
              | None => "?"
              };
            switch (ana_of(l, n.nid)) {
            | _ when mine == "?" => None
            | None => None
            | Some((ctx, ana)) =>
              let theirs = hazel_head(ctx, ana);
              theirs == mine
                ? None
                : Some(
                    Printf.sprintf(
                      "%s: generator expects %s, Statics ana %s\n%s\nin %s",
                      n.form,
                      mine,
                      Typ.pretty_print(ana),
                      context(l.prog.root, n),
                      l.prog.src,
                    ),
                  );
            };
          },
        );
      },
    ),
  );

let foci_known = () =>
  report(
    List.concat_map(
      all_loaded(),
      ~f=l => {
        let by_head = typed_by_head(l.prog);
        List.filter_map(
          l.prog.foci
          |> List.filter(~f=(f: G.focus) =>
               !List.mem(by_head, f.at, ~equal=Int.equal)
             ),
          ~f=f => {
            let mine =
              switch (expected_there(l, f.at, f.expected)) {
              | Some(t) => sorted(G.known_paths_decls(l.prog, t))
              | None => []
              };
            switch (ana_of(l, f.at)) {
            | None => Some("focus not located\n" ++ l.prog.src)
            | Some((ctx, ana)) =>
              let theirs = sorted(hazel_known(ctx, ana));
              Poly.equal(mine, theirs)
                ? None
                : Some(
                    Printf.sprintf(
                      "focus %d (%s, %d frames): generator known %s, Statics %s (ana %s)\n%s",
                      f.at,
                      f.root_kind,
                      List.length(f.frames),
                      show_paths(mine),
                      show_paths(theirs),
                      Typ.pretty_print(ana),
                      l.prog.src,
                    ),
                  );
            };
          },
        );
      },
    ),
  );

let foci_interesting = () => {
  let foci = List.concat_map(all_loaded(), ~f=l => l.prog.foci);
  let known =
    List.count(foci, ~f=f =>
      switch (f.expected) {
      | Some(G.Unk)
      | None => false
      | Some(_) => true
      }
    );
  let deep = List.count(foci, ~f=f => List.length(f.frames) >= 2);
  let distracted = List.count(foci, ~f=f => !List.is_empty(f.distractors));
  let n = max(1, List.length(foci));
  check(
    bool,
    Printf.sprintf(
      "of %d foci: %d known, %d with two or more frames, %d with distractors",
      n,
      known,
      deep,
      distracted,
    ),
    true,
    2 * known >= n && 3 * deep >= n && 3 * distracted >= n,
  );
};

let untyped_corpus = (): list(G.program) =>
  G.corpus(~cfg=G.small, ~seed, 10 * count)
  @ G.corpus(~cfg=G.large, ~seed=seed + 1, 10 * count);

let features_reached = () => {
  let features =
    List.concat_map(untyped_corpus(), ~f=p => p.features)
    |> List.filter(~f=List.mem(G.all_features, ~equal=String.equal));
  let seen = List.dedup_and_sort(features, ~compare=String.compare);
  List.sort_and_group(features, ~compare=String.compare)
  |> List.map(~f=g => (List.length(g), List.hd_exn(g)))
  |> List.sort(~compare=Poly.compare)
  |> List.take(_, 5)
  |> List.iter(~f=((n, f)) => Printf.printf("  %s in %d programs\n", f, n));
  let missing =
    List.filter(G.all_features, ~f=f =>
      !List.mem(seen, f, ~equal=String.equal)
    );
  check(list(string), "features never generated", [], missing);
};

let injected_errors = () => {
  let ps = Lazy.force(corpus);
  report(
    List.filter_map(
      List.filter_mapi(ps, ~f=(i, p) => G.inject_error(p, i)), ~f=p =>
      switch (parse(p.src)) {
      | None => Some("injected program does not parse\n" ++ p.src)
      | Some(e) =>
        switch (marks(statics(e))) {
        | [] =>
          let why =
            switch (p.ill) {
            | None => ""
            | Some(f) =>
              Printf.sprintf(
                "root %s, frames %s, expected %s\n",
                f.root_kind,
                String.concat(~sep=" > ", List.rev_map(f.frames, ~f=snd)),
                Option.value_map(f.expected, ~default="none", ~f=t =>
                  G.show(t)
                ),
              )
            };
          Some("injected error not marked\n" ++ why ++ p.src);
        | _ => None
        }
      }
    ),
  );
};

let same_syntax = Equality.(equality(syntactic_settings)).exp;

let parsers_agree = () => {
  let some = G.scaled_count("TYPED_GEN_PARSES", 4);
  let sample =
    List.concat_map([G.small, G.large], ~f=cfg =>
      G.corpus(~cfg, ~seed, some)
    );
  let compared =
    List.filter_map(sample, ~f=p =>
      G.fast_parse(p.src)
      |> Result.ok
      |> Option.map(~f=fast =>
           (
             p.src,
             switch (G.typed_parse(p.src)) {
             | Some(typed) => same_syntax(fast, typed)
             | None => false
             },
           )
         )
    );
  report(
    List.filter_map(compared, ~f=((src, same)) =>
      same ? None : Some("parsers disagree\n" ++ src)
    ),
  );
  check(
    bool,
    Printf.sprintf(
      "%d of %d programs parse fast",
      List.length(compared),
      List.length(sample),
    ),
    true,
    !List.is_empty(compared),
  );
};

let tests = (
  "Gen.Typed",
  [
    test_case(
      "programs parse, match structure, carry no marks",
      `Quick,
      well_formed,
    ),
    test_case("recorded modes agree with Statics", `Quick, modes_agree),
    test_case("focus known paths agree with Statics", `Quick, foci_known),
    test_case(
      "foci are mostly known, deep and distracted",
      `Quick,
      foci_interesting,
    ),
    test_case("every feature is reached", `Quick, features_reached),
    test_case("injected errors are marked", `Quick, injected_errors),
    test_case("both parsers read programs alike", `Quick, parsers_agree),
  ],
);
