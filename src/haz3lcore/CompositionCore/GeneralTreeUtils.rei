let subtree_of:
  (
    ~info: Language.Statics.Info.t,
    ~orig_info_map: Language.Id.Map.t(Language.Statics.Info.t),
    ~of_pat: bool,
    ~of_def: bool,
    ~of_body: bool
  ) =>
  Language.Statics.Map.t;
/* The names a pattern binds, and where. PARAMS: a function's parameters too. */
let binders_of: (~params: bool, Language.Statics.Info.t) => Language.Binding.s;
/* A binder before an edit of its pattern, if there was one, and after. */
type renaming = (option(Language.Binding.t), Language.Binding.t);
/* Writes the new names at the uses of the old binders, which are those in the
   statics from before the edit. */
let rename_uses:
  (~before: Language.Statics.Map.t, list(renaming), Zipper.t) => Zipper.t;
/* The message for a renaming of a module's member that would add or take away
   another one, or that a label may refer to, as in `M.x`. EXPORTED are the
   binders of its pattern that are members, and OTHERS the names of the other
   members. */
let member_refusal:
  (
    ~before: Language.Statics.Map.t,
    ~after: Language.Statics.Map.t,
    ~others: list(string),
    ~exported: Language.Binding.s,
    renaming
  ) =>
  option(string);
/* The message for a renaming after which a use refers to another binding than
   before it, or a pattern takes a tuple apart by its label only before or after
   it, given the statics of both programs and the ids of the edited
   pattern in them. */
let capture:
  (
    ~before: Language.Statics.Map.t,
    ~after: Language.Statics.Map.t,
    ~pat_before: Language.Id.t,
    ~pat_after: Language.Id.t,
    renaming
  ) =>
  option(string);
