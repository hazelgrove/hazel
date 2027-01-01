/* The bidirectional association between base-type TOKEN TEXT and Typ
 * term constructors: the base atoms ("Bool" etc.), "Void" (the empty
 * sum), and the Drv quote types (token text from DrvSort.to_string).
 * The single home of these strings: Token.base_typs is derived from
 * this table. Tokens are typed as plain strings here (Token.t ==
 * string; referencing Token would be circular), and the table is
 * built over TermBase rather than Typ to stay out of the statics
 * dependency closure. */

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

let dynamic_token = "Any";
let void_token = "Void";

/* token -> term rows, in Token.base_typs order: atoms sorted
 * alphabetically, then the dynamic type, Void, then Drv quote types in DrvSort.all
 * order. */
let table: list((string, TermBase.Typ.term)) =
  (
    Atom.all_of_cls
    |> List.map(~f=(a: Atom.cls) =>
         (atom_token(a), Atom(a): TermBase.Typ.term)
       )
    |> List.sort(~compare=((s, _), (s', _)) => String.compare(s, s'))
  )
  @ [
    (dynamic_token, Unknown(Dynamic): TermBase.Typ.term),
    (void_token, Sum([]): TermBase.Typ.term),
  ]
  @ (
    DrvSort.all
    |> List.map(~f=(s: DrvSort.t) =>
         (DrvSort.to_string(s), DrvQuoteTy(s): TermBase.Typ.term)
       )
  );

let base_typs: list(string) = List.map(~f=fst, table);

/* Both readers also ask about ordinary type variables. Avoid scanning all
   built-in spellings for each miss. */
let typ_term_of = {
  let terms = String.Map.of_alist_exn(table);
  t => Map.find(terms, t);
};
