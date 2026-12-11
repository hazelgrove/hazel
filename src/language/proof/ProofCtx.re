open Util;

[@deriving (show({with_path: false}), sexp, yojson)]
type entry = {
  name: string,
  rule: ProofRule.t,
  exp: Exp.t,
  is_captured: bool,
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
    },
    ...ctx,
  ];
};

/* The rules the old stepper may rewrite with in `ctx`: its theorems,
   innermost first, then `builtins`. A theorem is captured when a variable
   it mentions is bound again inside it. */
let of_ctx = (~builtins: t, ctx: Ctx.t): t => {
  let (_, rules) =
    List.fold(ctx.entries, ~init=([], []), ~f=((rebound, rules), entry) =>
      switch (entry) {
      | Ctx.VarEntry({name, _}) => ([name, ...rebound], rules)
      | TheoremEntry({name, prop: Some(exp), _}) =>
        let rule = ProofRule.exp_to_rule(exp);
        let coctx = ProofRule.get_coctx(ctx, Typ.temp(Atom(Bool)), rule);
        let entry = {
          name,
          rule,
          exp,
          is_captured: CoCtx.has_any(coctx, rebound),
        };
        (rebound, [entry, ...rules]);
      | TheoremEntry({prop: None, _})
      | ConstructorEntry(_)
      | TVarEntry(_)
      | LivelitEntry(_) => (rebound, rules)
      }
    );
  List.rev(rules) @ builtins;
};

let lookup_rule = (name: string, ctx: t): option(ProofRule.t) =>
  ctx
  |> List.find(~f=e => String.equal(e.name, name) && !e.is_captured)
  |> Option.map(~f=e => e.rule);
