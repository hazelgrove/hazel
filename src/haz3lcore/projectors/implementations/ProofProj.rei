/* A theorem's proof, in a drawer below the theorem. */

/* The serialized model; `theorem` when the drawer is anchored elsewhere than
   on the theorem itself. */
let model_string: (~theorem: Language.Id.t=?, unit) => string;
module M: ProjectorBase.Projector;
