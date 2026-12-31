open Util;
open Language;

/* The names of `given` that mean something else in `after`, which extends it */
let redefined = (~given: Ctx.t, after: Ctx.t): list(string) =>
  List.filter_map(
    List.rev(Ctx.added_bindings(after, given).entries),
    ~f=entry => {
      let (name, is_other) =
        switch (entry) {
        /* A later alias can restore the prelude's constructor. A module
           of that name remains visible in paths even behind a constructor. */
        | VarEntry({ name, _ })
        | ConstructorEntry({ name, _ }) =>
          let name = TyVar.written(name);
          let changed =
            switch (
              Ctx.lookup_value(given, name),
              Ctx.lookup_value(after, name),
            ) {
            | (None, _) => false
            | (Some(Constructor(c)), Some(Constructor(d))) =>
              !Typ.equal_up_to_aliases(after, c.typ, d.typ)
            | (Some(_), _) => true
            };
          let path =
            switch (entry) {
            | VarEntry(_) => Option.is_some(Ctx.lookup_var(given, name))
            | _ => false
            };
          (name, changed || path);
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
      | ConstructorEntry({ name, _ }) => Some(TyVar.written(name))
      | TVarEntry({ in_term, _ }) => Some(TyVar.written(in_term))
      | LivelitEntry({ name, _ }) => Some(name)
      | TheoremEntry(_) => None,
  );

type part =
  | Text(string)
  | Code(string);

let to_string = (parts: list(part)): string =>
  String.concat(
    List.map(
      parts,
      ~f=
        fun
        | Text(s) => s
        | Code(s) => "`" ++ s ++ "`",
    ),
  );

let message = (~prelude, ~scratch, info_map: Haz3lcore.PageStatics.t) => {
  open OptUtil.Syntax;
  let at_the_end = program =>
    EditorUtil.fold_cell(
      ~modules=true,
      ~f=(_, _, id) => id,
      ~last=Exp.rep_id,
      program,
    )
    |> (id => Haz3lcore.PageStatics.(optional(ctx_of(id, info_map))));
  let* given = at_the_end(prelude);
  let* after = at_the_end(scratch);
  let (ours, built_in) =
    List.partition_tf(
      redefined(~given, after),
      ~f=List.mem(defined(given), ~equal=String.equal),
    );
  let quoted = names =>
    List.map(names, ~f=x => Code(x)) |> List.intersperse(~sep=Text(", "));
  let choose =
    fun
    | [_] => ". Choose another name."
    | _ => ". Choose other names.";
  let are =
    fun
    | [_] => " is"
    | _ => " are";
  let sentences =
    (
      List.is_empty(ours)
        ? []
        : [
          [
            Text("This exercise already defines "),
            ...quoted(ours) @ [Text(choose(ours))],
          ],
        ]
    )
    @ (
      List.is_empty(built_in)
        ? []
        : [
          quoted(built_in)
          @ [Text(are(built_in) ++ " already defined" ++ choose(built_in))],
        ]
    )
    @ (
      Poly.equal(given.use_mode, after.use_mode)
        ? []
        : [
          [
            Text("This "),
            Code("use"),
            Text(" changes what the goal means. Put it inside a definition."),
          ],
        ]
    );
  List.is_empty(sentences)
    ? None
    : Some(List.concat(List.intersperse(sentences, ~sep=[Text(" ")])));
};
