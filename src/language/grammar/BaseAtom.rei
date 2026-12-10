let atom_token: Atom.cls => string;
let void_token: string;
let table: list((string, TermBase.Typ.term));
let base_typs: list(string);
let typ_term_of: string => option(TermBase.Typ.term);
let token_of_typ: TermBase.Typ.term => option(string);
