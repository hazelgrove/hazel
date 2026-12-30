open Util;

/* Livelits defined in the program (Omar et al., PLDI 2021, Sec. 3.2):

     let ^name = {
       type Model = ...;      what a use holds, written as its argument
       type Action = ...;     what the livelit's view emits
       type Expansion = ...;  what a use means to the program
       let init = Pure(...);
       let update = fun m -> fun a -> Pure(...);
       let view = fun m -> Pure(...);
       let expand = fun m -> ...
     } in body

   The rules, where Livelit(def) is the signature [signature] gives:

     Γ ⊢ def ⇐ Livelit(def)
     Γ, ^name : Livelit(def), livelit ^name(Model, Action, Expansion) ⊢ body
     -----------------------------------------------------------------------
     Γ ⊢ let ^name = def in body

     livelit ^name(Model, Action, Expansion) ∈ Γ      Γ ⊢ model ⇐ Model
     -----------------------------------------------------------------
     Γ ⊢ ^name(model) ⇒ Expansion      elaborated to  ^name.expand(model)

   A use synthesizes the Expansion the definition declares, so a client
   reasons against the livelit's interface. That is sound because the first
   rule checks `expand` against Model -> Expansion where it is defined.

   The binder `^name` is an ordinary variable holding the module, which only
   the elaboration of a use mentions: in an expression `^name` is the
   livelit, never the variable. */

let binder_name = (p: Pat.t): option(string) =>
  Pat.get_var(p)
  |> Option.filter(~f=Token.is_livelit)
  |> Option.map(~f=Token.parse_livelit);

let required_types = ["Model", "Action", "Expansion"];

module F = IdTagged.FreshGrammar;

/* Livelit(def): the members every livelit has, at the definition's own
   Model, Action and Expansion:

     { <def's type items>;
       let init : UpdateCmd(Model);
       let update : Model -> Action -> UpdateCmd(Model);
       let view : Model -> ViewCmd(HTML);
       let expand : Model -> Expansion }

   The definition's type items are copied, not just the three, so that a
   type written in terms of the module's other types (`type Model = Point`)
   names the same types in the signature; they keep their sites, so each
   means the member it copies. A required type the definition lacks is
   declared `type T = ?`: the module check then says it is missing, as for
   any member, and the members that mention it are still checked.

   UpdateCmd, ViewCmd and HTML are always the builtins, named as the
   builtins name them, which no type the definition or the program around it
   declares can shadow: a helper `type HTML = String` does not change what
   view is checked against.

   Only a module expression is a definition. Its types are read from what is
   written, and a module literal may have members the signature does not list,
   its helpers, which the check leaves out. So any other definition, `let ^x =
   m` or `let ^x = ({ ... } : S)`, is marked (not_module). */
let signature = (ctx: Ctx.t, def: Exp.t): option(Typ.t) => {
  open OptUtil.Syntax;
  let+ items = Exp.module_items(Exp.strip_wrappers(def));
  let rec type_items = items =>
    List.filter_map(items, ~f=(item: Mod.t) =>
      switch (item.term) {
      | ModType(tp, ty) => Some(F.Sig.sig_type(tp, ty))
      /* A path such as N.T must resolve in the same module scope
         as it does in the definition. Respect an explicit signature. */
      | ModuleMod(mp, body) =>
        switch (mp.term) {
        | Asc(_) => Some(F.Sig.sig_module(mp))
        | Var(_) =>
          Option.map(Exp.module_items(Exp.strip_wrappers(body)), ~f=nested =>
            F.Sig.sig_module(
              F.MPat.asc(mp, F.Typ.sig_(type_items(nested))),
            )
          )
        | Invalid(_)
        | EmptyHole
        | MultiHole(_) => None
        }
      | Invalid(_)
      | EmptyHole
      | MultiHole(_)
      | ModLet(_)
      | ModExp(_)
      | ModRenamed(_)
      | ModVal(_) => None
      }
    );
  let type_items = type_items(items);
  let declared =
    Sig.declarations(type_items)
    |> List.filter_map(~f=((item, declares)) =>
         Sig.declares_type(item) ? Option.map(declares, ~f=fst) : None
       );
  let missing =
    List.filter(required_types, ~f=name =>
      !List.mem(declared, name, ~equal=String.equal)
    )
    |> List.map(~f=name =>
         F.Sig.sig_type(F.TPat.var(name), F.Typ.empty_hole())
       );
  let value = (name, ty) => F.Sig.sig_let(F.Pat.asc(F.Pat.var(name), ty));
  let model = F.Typ.var("Model");
  /* A builtin type, by its builtin name (Builtins.ctx_entries), which
     resolve_vars leaves as it is. */
  let builtin = (name: string): Typ.t =>
    (Var(TyVar.at(name, TyVar.Builtin)): Typ.term) |> Typ.fresh;
  let cmd = (name, ty) => F.Typ.typ_param_ap(builtin(name), ty);
  let written =
    F.Typ.sig_(
      type_items
      @ missing
      @ [
        value("init", cmd("UpdateCmd", model)),
        value(
          "update",
          F.Typ.arrow(
            model,
            F.Typ.arrow(F.Typ.var("Action"), cmd("UpdateCmd", model)),
          ),
        ),
        value("view", F.Typ.arrow(model, cmd("ViewCmd", builtin("HTML")))),
        value("expand", F.Typ.arrow(model, F.Typ.var("Expansion"))),
      ],
    );
  TypeDecl.read(ctx, Typ.resolve_vars(ctx, written));
};

/* The editor writes the model back into the use. It must already be
   data, independent of bindings around the use. A signed literal is
   written with a unary operator. Only constructor applications build
   data directly. Other applications and new forms require an explicit
   decision before they can be stored. */
let rec written_value = (e: Exp.t): bool =>
  switch (Exp.strip_wrappers(e).term) {
  | Atom(_)
  | LabelLit(_)
  | Constructor(_)
  | UnOp(Int(Minus), { term: Atom(Int(_)), _ })
  | UnOp(Float(Minus), { term: Atom(Float(_)), _ }) => true
  /* A function is already a value. Its parameters are local but it
     cannot rely on a binding around the use when written back. */
  | Fun(_)
  | TypFun(_) => List.is_empty(Exp.free_vars(e))
  | Asc(inner, _) => written_value(inner)
  | Tuple(entries) =>
    List.for_all(entries, ~f=entry =>
      !TupleEntry.label_unknown(entry)
      && written_value(TupleEntry.value(entry))
    )
  | ListLit((items, _)) => List.for_all(items, ~f=written_value)
  | Ap(_, fn, arg) =>
    Option.is_some(Exp.ctr_name(fn)) && written_value(arg)
  | _ => false
  };

/* A nested ^name becomes a variable only after elaboration. Check the
   written value shape and the dependencies of the model we will run. */
let model_value = (~written, ~elaborated) =>
  written_value(written) && List.is_empty(Exp.free_vars(elaborated));

/* `^name.expand(model)`, which evaluates the use. */
let expansion = (~name: string, model: Exp.t): Exp.t =>
  F.Exp.ap(
    Operators.Forward,
    F.Exp.dot(F.Exp.var("^" ++ name), F.Label.label("expand")),
    model,
  );

/* What the mark on such a def says, in words and then the code they end
   with: the statics' message (ErrorPrint) and the box at a use that can't
   be drawn (LivelitProj) both say it. */
let not_module_message = (
  "Expected a module expression: a livelit is defined by ",
  "{ ... }",
);

/* `let ^x = def` where def is not a module expression: marked at def, unless
   it is a hole, which is not yet written at all. */
let not_module = (def: Exp.t): list(Mark.t) =>
  Exp.equal_cls(Exp.cls_of_term(Exp.strip_wrappers(def).term), EmptyHole)
    ? [] : [Mark.LivelitDefNotModule];

/* The livelit `let ^name = def` binds, where [def] is the signature
   [signature] gave the definition and def elaborated, if it gave one. Its
   types are those the signature declares, which the definition was checked
   against. A definition that is not a module expression has none: its types
   are unknown, so its uses are not marked again for what is marked at the
   definition, and it has no members for the editor to run. */
let entry =
    (ctx: Ctx.t, ~name: string, ~id: Id.t, def: option((Typ.t, Exp.t)))
    : LivelitCtx.raw_livelit => {
  let members =
    switch (Option.bind(def, ~f=((s, _)) => Typ.head_sig(ctx, s))) {
    | Some(s) => Typ.sig_members(s)
    /* Not a module expression; [signature] makes any other a signature. */
    | None => []
    };
  let member_type = name =>
    Sig.find_type_def(members, name)
    |> Option.value(~default=F.Typ.unknown(Internal));
  {
    LivelitCtx.name,
    id,
    use_var: "^" ++ name,
    model_t: member_type("Model"),
    expansion_t: member_type("Expansion"),
    action_t: member_type("Action"),
    size: {
      ProjectorShape.horizontal: 24,
      vertical: Inline,
    },
    impl: LivelitCtx.Defined(Option.map(def, ~f=snd)),
  };
};

type binder =
  | ExpLet
  | ModuleLet
  | NotLet;

/* The mark on `^x` standing as [binder] says, where it does not bind a
   livelit. A module's item is marked as one: a livelit is not yet defined in
   a module. */
let misplaced = (binder: binder): option(Mark.t) =>
  switch (binder) {
  | ExpLet => None
  | ModuleLet => Some(Mark.LivelitInModule)
  | NotLet => Some(Mark.LivelitBinderNotLet)
  };

/* The marks on the pattern variable [var] and [ctx], where it is bound, with
   what else it binds. As in PLDI '21, `^x` binds a livelit only as an
   expression's let's whole pattern ([ExpLet]). Anywhere else it is marked,
   and shadows the livelit ^x with one of unknown types: a use in its scope
   reads this variable, so it is not checked against the livelit ^x names
   outside. */
let pattern_var =
    (ctx: Ctx.t, ~livelit_binder: binder, ~var: string, ~id: Id.t)
    : (list(Mark.t), Ctx.t) =>
  switch (misplaced(livelit_binder)) {
  | Some(mark) when Token.is_livelit(var) => (
      [mark],
      Ctx.extend(
        ctx,
        LivelitEntry(entry(ctx, ~name=Token.parse_livelit(var), ~id, None)),
      ),
    )
  | Some(_)
  | None => ([], ctx)
  };

let runtime_model_value = value =>
  model_value(~written=value, ~elaborated=value);

let closed_model_message = "Expected a closed model value for this livelit";
