open Core;
open Language;

/* TRIAL (thrown away): writes down, for each program that statics checks, the
   places where branches or elements meet with nothing expected of them, and the
   warnings of two names. One line of JSON for each program. */

/* What the next programs belong to: a slide, a test. */
let source = ref("");

let text = (e: Exp.t): string => ErrorPrint.Print.term(Exp(e));

/* What meets, if nothing says of which type it is to be. */
let site = (info: Info.exp): option(list(Exp.t)) => {
  let unless_expected = (ana, es) =>
    switch (es) {
    | [_, _, ..._] when Typ.is_unknown(ana) => Some(es)
    | _ => None
    };
  switch (info.user_term.term) {
  | If(_, e1, e2) => unless_expected(info.ana, [e1, e2])
  | Match(_, rules) =>
    unless_expected(info.ana, List.map(rules, ~f=((_, e)) => e))
  | ListLit(es) =>
    unless_expected(MatchedTyp.list_tolerant(info.ctx, info.ana), es)
  | _ => None
  };
};

let named = (m: Statics.Map.t, e: Exp.t): bool =>
  switch (Id.Map.find(m, Exp.rep_id(e))) {
  | Some(InfoExp({ elab_syn_ty, ctx, _ })) =>
    !List.is_empty(Naming.names(ctx, elab_syn_ty))
  | _ => false
  };

/* The two names at a place where branches or elements meet, whatever is
   expected there. */
let whatever_expected = (m: Statics.Map.t, info: Info.exp): option(string) => {
  let two = (together: Warning.together, es) => {
    let tys =
      List.filter_map(es, ~f=e =>
        switch (Id.Map.find(m, Exp.rep_id(e))) {
        | Some(InfoExp({ elab_syn_ty, _ })) => Some(elab_syn_ty)
        | _ => None
        }
      );
    Warning.two_names(
      info.ctx,
      ~ana=Unknown(Internal) |> Typ.temp,
      together,
      tys,
    )
    |> Option.map(~f=_ => text(info.user_term));
  };
  switch (info.user_term.term) {
  | If(_, e1, e2) => two(Branches, [e1, e2])
  | Match(_, rules) => two(Branches, List.map(rules, ~f=snd))
  | ListLit(es) => two(Elements, es)
  | _ => None
  };
};

let builtin_names =
  lazy(
    Naming.definitions_in(
      ~within=[],
      Builtins.ctx_init(Some(Operators.default_mode)),
    )
    |> List.map(~f=((name, _)) => Typ.pretty_print(name))
    |> Set.of_list((module String))
  );

/* The pairs of type names of the program, not of the builtins, that are one
   type while neither stands for the other. */
let pairs = (infos: list(Info.exp)): list(string) => {
  let size = (info: Info.exp) => List.length(info.ctx.entries);
  switch (
    List.max_elt(infos, ~compare=(a, b) => Int.compare(size(a), size(b)))
  ) {
  | None => []
  | Some({ ctx, _ }) =>
    let names =
      List.map(Naming.definitions_in(~within=[], ctx), ~f=fst)
      |> List.filter(~f=name =>
           !Set.mem(Lazy.force(builtin_names), Typ.pretty_print(name))
         );
    let rec go = (
      fun
      | [] => []
      | [a, ...rest] =>
        List.filter_map(rest, ~f=b =>
          switch (Naming.two_names(ctx, a, b)) {
          | Some({ in_part: false, _ }) =>
            Some(Typ.pretty_print(a) ++ "=" ++ Typ.pretty_print(b))
          | _ => None
          }
        )
        @ go(rest)
    );
    go(names);
  };
};

let record = (~path: string, e: Exp.t, m: Statics.Map.t): unit => {
  let infos =
    Id.Map.to_alist(m)
    |> List.filter_map(~f=((id, info: Info.t)) =>
         switch (info) {
         | InfoExp(info) when Id.equal(id, Exp.rep_id(info.user_term)) =>
           Some(info)
         | _ => None
         }
       );
  let sites = List.filter_map(infos, ~f=site);
  let named_sites =
    List.count(sites, ~f=es => List.count(es, ~f=named(m)) >= 2);
  let warnings =
    List.concat_map(infos, ~f=(info: Info.exp) =>
      List.filter_map(info.warnings, ~f=warning =>
        switch (warning) {
        | Exp(TwoNames(together, two)) =>
          Some(
            `Assoc([
              ("together", `String(Warning.show_together(together))),
              ("first", `String(Typ.pretty_print(two.first))),
              ("second", `String(Typ.pretty_print(two.second))),
              ("in_part", `Bool(two.in_part)),
              ("at", `String(text(info.user_term))),
            ]),
          )
        | _ => None
        }
      )
    );
  let strings = xs => `List(List.map(xs, ~f=x => `String(x)));
  let errors = List.count(infos, ~f=info => !List.is_empty(info.marks));
  let line =
    `Assoc([
      ("source", `String(source^)),
      ("sites", `Int(List.length(sites))),
      ("named_sites", `Int(named_sites)),
      ("errors", `Int(errors)),
      ("warnings", `List(warnings)),
      ("pairs", strings(pairs(infos))),
      (
        "disagree",
        strings(List.filter_map(infos, ~f=whatever_expected(m))),
      ),
      ("text", `String(text(e))),
    ]);
  let out =
    Stdlib.open_out_gen([Open_append, Open_creat, Open_text], 0o644, path);
  Stdlib.output_string(out, Yojson.Safe.to_string(line) ++ "\n");
  Stdlib.close_out(out);
};

/* Only the programs with a warning, which is quick, if HAZEL_TWO_NAMES_WARNED
   is set. */
let has_warning = (m: Statics.Map.t): bool =>
  Id.Map.exists(m, ~f=info =>
    List.exists(Info.warnings_of(info), ~f=warning =>
      switch (warning) {
      | Exp(TwoNames(_)) => true
      | _ => false
      }
    )
  );

let start = (path: string): unit => {
  let only_warned =
    Option.is_some(Stdlib.Sys.getenv_opt("HAZEL_TWO_NAMES_WARNED"));
  Statics.observe :=
    (
      (e, m) =>
        if (!only_warned || has_warning(m)) {
          record(~path, e, m);
        }
    );
};
