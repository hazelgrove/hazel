module type PARAMS = {
  let name: string;
  let literal: string;
  type t;
  let of_atom: Language.Atom.t => option(t);
  let to_atom: string => Language.Atom.t;
  let to_string: t => string;
};
module Make: (PARAMS) => ProjectorBase.Projector;
