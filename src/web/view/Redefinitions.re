open Util;
open Language;

/* The names of `given` that mean something else in `after`, which extends it */
let redefined = (~given: Ctx.t, after: Ctx.t): list(string) =>
  List.filter_map(
    List.rev(Ctx.added_bindings(after, given).entries),
    ~f=entry => {
      let (name, is_other) =
        switch (entry) {
        | VarEntry({ name, _ }) => (
            name,
            Option.is_some(Ctx.lookup_value(given, name)),
          )
        /* `type V = T` declares the constructors of T again, the same ones. */
        | ConstructorEntry({ name, typ, _ }) => (
            name,
            switch (Ctx.lookup_value(given, name)) {
            | None => false
            | Some(Variable(_)) => true
            | Some(Constructor(c)) =>
              !Typ.equal_up_to_aliases(after, c.typ, typ)
            },
          )
        | TVarEntry({ in_term, _ }) => (
            TyVar.written(in_term),
            Option.is_some(Ctx.lookup_in_term(given, in_term)),
          )
        /* No program declares one yet. With #3453 this has to compare what
           they are defined as. */
        | LivelitEntry({ name, _ }) => (
            name,
            Option.is_some(Ctx.lookup_livelit(given, name)),
          )
        /* Theorems have their own names. */
        | TheoremEntry({ name, _ }) => (name, false)
        };
      is_other ? Some(name) : None;
    },
  )
  |> List.stable_dedup(~compare=String.compare);

/* The names that the prelude itself defines */
let defined = (given: Ctx.t): list(string) =>
  List.filter_map(
    Ctx.added_bindings(given, Builtins.ctx_init(None)).entries,
    ~f=
      fun
      | VarEntry({ name, _ })
      | ConstructorEntry({ name, _ }) => Some(name)
      | TVarEntry({ in_term, _ }) => Some(TyVar.written(in_term))
      | LivelitEntry({ name, _ }) => Some(name)
      | TheoremEntry(_) => None,
  );

let message = (~prelude, ~scratch, info_map: Statics.Map.t) => {
  open OptUtil.Syntax;
  let at_the_end = program =>
    EditorUtil.fold_cell(
      ~modules=true,
      ~f=(_, _, id) => id,
      ~last=Exp.rep_id,
      program,
    )
    |> Statics.Map.ctx_of(_, info_map);
  let* given = at_the_end(prelude);
  let* after = at_the_end(scratch);
  let (ours, built_in) =
    List.partition_tf(
      redefined(~given, after),
      ~f=List.mem(defined(given), ~equal=String.equal),
    );
  let quoted = names =>
    String.concat(~sep=", ", List.map(names, ~f=x => "`" ++ x ++ "`"));
  let sentences =
    (
      switch (ours) {
      | [] => []
      | [_] => [
          "This exercise already defines "
          ++ quoted(ours)
          ++ ". Choose another name.",
        ]
      | _ => [
          "This exercise already defines "
          ++ quoted(ours)
          ++ ". Choose other names.",
        ]
      }
    )
    @ (
      switch (built_in) {
      | [] => []
      | [_] => [
          quoted(built_in) ++ " is already defined. Choose another name.",
        ]
      | _ => [
          quoted(built_in) ++ " are already defined. Choose other names.",
        ]
      }
    )
    @ (
      Poly.equal(given.use_mode, after.use_mode)
        ? []
        : [
          "This `use` changes what the goal means. Put it inside a definition.",
        ]
    );
  List.is_empty(sentences)
    ? None : Some(String.concat(~sep=" ", sentences));
};
