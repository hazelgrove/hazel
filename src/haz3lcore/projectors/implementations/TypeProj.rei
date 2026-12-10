let expected_ty: Language.Info.t => option(Language.Typ.t);
let self_ty: Language.Info.t => option(Language.Typ.t);
let totalize_ty: option(Language.Typ.t) => Language.Typ.t;
module M: ProjectorBase.Projector;
