/* Where a defined livelit's splices live: in the program text, each
   written into its use's model where the ref to it is. See SpliceStore.re. */

/* The ids of the splices a use's model argument holds. */
let splice_ids: Language.Exp.t => list(string);

/* A model with each ref's value given by the function, from the splice's
   id and the value the ref holds. */
let map_refs:
  ((string, Language.Exp.t) => Language.Exp.t, Language.Exp.t) =>
  Language.Exp.t;

/* A model with every ref holding a hole, as an update is given it. */
let blank_refs: Language.Exp.t => Language.Exp.t;

/* The model value an init or update answered, as program text: each ref
   written as the splice it names, with the new and set splices of the
   effects, in which code is text, parsed by ~parse. ~existing are the
   ids of the splices the use holds. */
let write_model:
  (
    ~ctx: Language.Ctx.t,
    ~model_t: Language.Typ.t,
    ~parse: string => option(Language.Exp.t),
    ~effects: list(Language.UserLivelitEval.splice_effect),
    ~existing: list(string),
    Language.Exp.t
  ) =>
  result(Language.Exp.t, string);

/* Validate the assembled model before committing init or update effects. */
let prepare_model:
  (
    ~ctx: Language.Ctx.t,
    ~model_t: Language.Typ.t,
    ~parse: string => option(Language.Exp.t),
    ~effects: list(Language.UserLivelitEval.splice_effect),
    ~existing: list(string),
    Language.Exp.t
  ) =>
  result(Language.Exp.t, string);
