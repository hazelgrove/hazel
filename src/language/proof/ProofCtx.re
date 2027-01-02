open Util;

[@deriving (show({ with_path: false }), sexp, yojson)]
type entry = {
  name: string,
  rule: ProofRule.t,
  exp: Exp.t,
  is_captured: bool,
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type t = list(entry);

let add_exp = (name: string, exp: Exp.t, ctx: t) => {
  let rule = ProofRule.exp_to_rule(exp);
  [
    {
      name,
      rule,
      exp,
      is_captured: false,
    },
    ...ctx,
  ];
};

/* The rules the old stepper may rewrite with in `ctx`: its theorems,
   innermost first, then `builtins`. A theorem is captured when a variable
   it mentions is bound again inside it, and an inner theorem hides an outer
   one of the same name. */
let of_ctx = (~builtins: t, ~env: Environment.t(Exp.t), ctx: Ctx.t): t => {
  let (_, _, rules) =
    List.fold(
      ctx.entries,
      ~init=([], String.Set.empty, []),
      ~f=((rebound, shadowed, rules), entry) =>
      switch (entry) {
      | Ctx.VarEntry({ name, _ }) => (
          [TyVar.written(name), ...rebound],
          shadowed,
          rules,
        )
      | TheoremEntry({ name, _ }) when Set.mem(shadowed, name) => (
          rebound,
          shadowed,
          rules,
        )
      | TheoremEntry({ name, id, prop }) =>
        let coctx =
          ProofRule.get_coctx(
            ctx,
            Typ.temp(Atom(Bool)),
            ProofRule.exp_to_rule(prop),
          );
        let is_captured = CoCtx.has_any(coctx, rebound);
        /* Stopgap until the old stepper goes: its goals have `env` substituted,
           and the types that functions were applied to. A hypothesis of the
           proof has no statement in `env`. */
        let exp =
          is_captured
            ? prop
            : Environment.lookup_fact(env, id)
              |> Option.value_or_thunk(~default=() =>
                   Substitution.in_exp(env, prop)
                 );
        let entry = {
          name,
          rule: ProofRule.exp_to_rule(exp),
          exp,
          is_captured,
        };
        (rebound, Set.add(shadowed, name), [entry, ...rules]);
      | ConstructorEntry(_)
      | TVarEntry(_)
      | LivelitEntry(_) => (rebound, shadowed, rules)
      }
    );
  List.rev(rules) @ builtins;
};

let lookup_rule = (name: string, ctx: t): option(ProofRule.t) =>
  ctx
  |> List.find(~f=e => String.equal(e.name, name) && !e.is_captured)
  |> Option.map(~f=e => e.rule);
