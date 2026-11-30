/* The base types written as a single token: the base atoms ("Bool"
 * etc.), "Void" (the empty sum), and the Drv quote types (token text from
 * DrvSort.to_string). The single home of these strings: Token.base_typs is
 * derived from this table. Tokens are typed as plain strings here
 * (Token.t == string; referencing Token would be circular), and the table
 * names the types without building terms, so that it sits below the term
 * types. */

type t =
  | Atom(Atom.cls)
  | Void
  | Drv(DrvSort.t);

/* Token text of each atomic type class; exhaustive, so adding an
 * Atom.cls forces a choice of token here. */
let atom_token: Atom.cls => string =
  fun
  | Bool => "Bool"
  | Int => "Int"
  | SInt => "SInt"
  | Nat => "Nat"
  | Float => "Float"
  | String => "String";

/* Token text of the empty sum type */
let void_token = "Void";

/* token -> type rows, in Token.base_typs order: atoms sorted
 * alphabetically, then Void, then Drv quote types in DrvSort.all
 * order. */
let table: list((string, t)) =
  (
    Atom.all_of_cls
    |> List.map(~f=(a: Atom.cls) => (atom_token(a), Atom(a)))
    |> List.sort(~compare=((s, _), (s', _)) => String.compare(s, s'))
  )
  @ [(void_token, Void)]
  @ (
    DrvSort.all
    |> List.map(~f=(s: DrvSort.t) => (DrvSort.to_string(s), Drv(s)))
  );

let base_typs: list(string) = List.map(~f=fst, table);

let of_token = (t: string): option(t) =>
  List.Assoc.find(table, t, ~equal=String.equal);
