open Util;

/* The laws a proof can use in a scope (`Law`): the facts declared a law
 * and reachable by their name, then the builtin ones. */

[@deriving (show({with_path: false}), sexp, yojson)]
type law = {
  name: string,
  head: Law.head,
};

[@deriving (show({with_path: false}), sexp, yojson)]
type t = {assoc: list(law)};

/* The builtin operators' assoc laws. Float arithmetic has none, as it
 * rounds, and neither has Nat's `-`, which stops at 0. */
let builtin_assoc: list(law) =
  List.map(
    ~f=
      ((name, head)) =>
        {
          name,
          head,
        },
    [
      ("and_assoc", Law.Op(Bool(And))),
      ("or_assoc", Op(Bool(Or))),
      ("int_add_assoc", Op(Int(Plus))),
      ("int_mul_assoc", Op(Int(Times))),
      ("sint_add_assoc", Op(SInt(Plus))),
      ("sint_mul_assoc", Op(SInt(Times))),
      ("nat_add_assoc", Op(Nat(Plus))),
      ("nat_mul_assoc", Op(Nat(Times))),
      ("string_concat_assoc", Op(String(Concat))),
      ("list_concat_assoc", ListConcat),
    ],
  );

let of_proof_ctx = (ctx: ProofCtx.t): t => {
  assoc:
    List.filter_map(ctx, ~f=(entry: ProofCtx.entry) =>
      switch (entry.kind) {
      | Some(Assoc) when !entry.is_captured && !entry.is_shadowed =>
        Law.recognize(Assoc, entry.exp)
        |> Result.ok
        |> Option.map(~f=head =>
             {
               name: entry.name,
               head,
             }
           )
      | Some(Assoc)
      | None => None
      }
    )
    @ builtin_assoc,
};

let of_ctx = (ctx: SemanticCtx.t): t =>
  of_proof_ctx(
    ProofCtx.of_theorem_ctx(
      ~builtins=[],
      ~captured=ctx.captured,
      SemanticCtx.get_ctx(ctx),
    ),
  );

/* The nearest law saying `head` is associative. */
let assoc = (laws: t, head: Law.head): option(law) =>
  List.find(laws.assoc, ~f=law => Law.equal_head(law.head, head));
