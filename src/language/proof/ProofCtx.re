open Util;

[@deriving (show({with_path: false}), sexp, yojson)]
type entry = {
  name: string,
  rule: ProofRule.t,
  exp: Exp.t,
  is_captured: bool,
  /* Hidden by a nearer entry of the same name. Hypothesis names are fixed
     and shadow, so a scope can hold several `case_eq`s or `ih_t`s and only
     the innermost is reachable by that name. A shadowed entry is kept so
     the UI can show the fact, which is still in scope and still true,
     while saying that its name does not reach it. */
  is_shadowed: bool,
  /* Declared a law of this kind (`Law`). */
  kind: option(LawKind.t),
};

[@deriving (show({with_path: false}), sexp, yojson)]
type t = list(entry);

let add_exp = (name: string, exp: Exp.t, ctx: t) => {
  let rule = ProofRule.exp_to_rule(exp);
  [
    {
      name,
      rule,
      exp,
      is_captured: false,
      is_shadowed: false,
      kind: None,
    },
    ...ctx,
  ];
};

/* The rules citable in a scope: every fact in the scope's theorem
 * namespace (`Ctx.TheoremEntry`), innermost first, then the built-in
 * axioms. A fact among `captured` (`ProofStatics.namespace_of_ctx`) is
 * about a variable rebound since, so it is marked `is_captured` and is not
 * citable. */
let of_theorem_ctx = (~builtins, ~captured=[], ctx: Ctx.t): t => {
  /* Innermost-first, with the built-in axioms last. Hypothesis names are
   * fixed and shadow, and `lookup_rule` takes the first match by name, so
   * this order decides what a shadowed name means to a `rewrite` step. It
   * has to agree with `revert`, which resolves through
   * `Ctx.lookup_theorem`, also first-match over these entries. */
  let rules =
    List.filter_map(
      ~f=
        entry =>
          switch (entry) {
          | Ctx.TheoremEntry({name, id, prop: Some(prop), kind}) =>
            Some({
              name,
              rule: ProofRule.exp_to_rule(prop),
              exp: prop,
              is_captured: List.Assoc.mem(captured, id, ~equal=Id.equal),
              /* Filled in below, once the whole list is known. */
              is_shadowed: false,
              kind,
            })
          | Ctx.TheoremEntry({prop: None, _})
          | Ctx.VarEntry(_)
          | Ctx.ConstructorEntry(_)
          | Ctx.TVarEntry(_)
          | Ctx.LivelitEntry(_) => None
          },
      ctx.entries,
    )
    @ builtins;
  /* Mark every entry a nearer one of the same name hides. The list is
     innermost-first, so "nearer" is "earlier". */
  let (_, marked) =
    List.fold_left(
      ~f=
        ((seen, acc), entry) =>
          (
            [entry.name, ...seen],
            [
              {
                ...entry,
                is_shadowed: List.mem(seen, entry.name, ~equal=String.equal),
              },
              ...acc,
            ],
          ),
      ~init=([], []),
      rules,
    );
  List.rev(marked);
};

/* The nearest entry with this name, unless it is captured. A captured
   entry still shadows the outer entries with its name, as it does for
   `revert`. */
let lookup_rule = (name: string, ctx: t): option(ProofRule.t) =>
  switch (List.find(~f=e => String.equal(e.name, name), ctx)) {
  | Some({is_captured: false, rule, _}) => Some(rule)
  | Some({is_captured: true, _})
  | None => None
  };
