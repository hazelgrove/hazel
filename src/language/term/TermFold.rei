/* Read-only fold over the core grammar. The callbacks choose which
   subtrees to enter and what to do with runtime metadata. */

module type Visitor = {
  type acc;
  let atom: (acc, Atom.t) => acc;
  /* Visit the expression before deciding whether to enter its children. */
  let enter: (acc, TermBase.exp_t) => bool;
  /* The visitor controls sharing of types and closure environments. */
  let typ: ((acc, TermBase.typ_t) => acc, acc, TermBase.typ_t) => acc;
  /* A visitor may need the identity of each shared part as well as its paths. */
  let known: ((acc, TermBase.typ_t) => acc, acc, Known.t) => acc;
  /* A selection can remember the owner it was checked against. */
  let selection: ((acc, TermBase.typ_t) => acc, acc, TermBase.label_t) => acc;
  let constructor:
    ((acc, TermBase.typ_t) => acc, acc, option(option(TermBase.typ_t))) =>
    acc;
  let environment:
    ((acc, TermBase.exp_t) => acc, acc, Environment.t(TermBase.exp_t)) => acc;
  /* A module may stop early. An individual item may also occur in a hole. */
  let items: ((acc, TermBase.mod_t) => acc, acc, list(TermBase.mod_t)) => acc;
  let item: (acc, TermBase.mod_t) => acc;
};

module Make:
  (F: Visitor) =>
   {
    let exp: (F.acc, TermBase.exp_t) => F.acc;
    let typ: (F.acc, TermBase.typ_t) => F.acc;
    let list: (('a, 'b) => 'a, 'a, list('b)) => 'a;
  };
