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
  | Splice(inner) => written_value(inner)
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

/* `SpliceRef((id, value))`: the ref to the splice id, holding the value
   given. The one place the term is built: the editor's UserLivelitEval
   builds it here too. */
let splice_ref = (id: string, value: Exp.t): Exp.t =>
  F.Exp.ap(
    Operators.Forward,
    F.Exp.constructor("SpliceRef", None),
    F.Exp.tuple([F.Exp.string(id), value]),
  );

/* Whether [ty] is the builtin SpliceRef: by the name a model's type gives
   it, or by the sum it stands for. The name counts only where it refers to
   the builtin (Builtins.ctx_entries name it by the builtin site), so a
   program's own `type SpliceRef = ...` is its own type, as it is to the
   types of the commands (BuiltinsADT.LivelitCmd). */
let is_splice_ref_ty = (ctx: Ctx.t, ty: Typ.t): bool => {
  let is_builtin = (v: TyVar.t) =>
    String.equal(TyVar.written(v), "SpliceRef")
    && (
      switch (TyVar.site(v)) {
      | Some(TyVar.Builtin) => true
      | Some(TyVar.Binder(_) | TyVar.PathRoot(_))
      | None => false
      }
    );
  let rec named = (t: Typ.t) =>
    switch (Typ.term_of(t)) {
    | Var(v) =>
      switch (TyVar.site(v)) {
      | Some(_) => is_builtin(v)
      /* A name as written: the one it refers to where ctx is. */
      | None =>
        switch (Ctx.lookup_in_term(ctx, v)) {
        | Some(v) => is_builtin(v)
        | None => false
        }
      }
    | Parens(t) => named(t)
    /* Any other form is not a name; the sum it stands for is read below. */
    | _ => false
    };
  named(ty)
  || (
    switch (Typ.term_of(Typ.weak_head_normalize(ctx, ty))) {
    | Sum([ConstructorMap.Variant("SpliceRef", _, Some(_))]) => true
    /* Only the one-armed sum SpliceRef stands for is a SpliceRef. */
    | _ => false
    }
  );
};

/* The splice a value is, under any parens around it, by its id. */
let rec splice_id = (e: Exp.t): option(Id.t) =>
  switch (e.term) {
  | Splice(_) => Some(Exp.rep_id(e))
  | Parens(inner) => splice_id(inner)
  /* A splice is written in parens, and nothing else wraps one. */
  | _ => None
  };

/* A use's model argument with each splice where Model says SpliceRef read
   as the ref to it, `SpliceRef(("<id>", <the splice>))`, before it is
   analyzed.

   A defined livelit's splices are kept in the program text: an update's
   new and set splices are written into the use's model where their refs
   are (SpliceStore), as the client's own code. So the code is typed in
   the client's scope, as the ref's value, and runs there, and the ref
   names the splice by its id. Parens where Model says SpliceRef, with no
   splice in them, are a splice's text form, as a use printed as text
   writes it, and the parens' id names it.

   A rewrite of the argument, not a rule about splices: a splice anywhere
   else is transparent, as a table's cells are. */
let map_splices =
    (~runtime=?, ~ctx: Ctx.t, ~model_t: Typ.t, ~mk_ref, arg: Exp.t): Exp.t => {
  let label_of = (l: Label.t): option(string) =>
    switch (l.term) {
    | Label(s) => Some(s)
    /* A label still being written, or a hole for one, names no entry: the
       entry is read by its position. */
    | _ => None
    };
  let rec expose = (ty: Typ.t, v: Exp.t): Exp.t =>
    switch (runtime) {
    | Some((strip, write)) =>
      let value = strip(v);
      is_splice_ref_ty(ctx, ty) ? write(value) : descend(ty, value);
    | None => descend(ty, v)
    }
  and descend = (ty, v: Exp.t) =>
    switch (v.term) {
    | Splice(_)
    | Parens(_) when is_splice_ref_ty(ctx, ty) =>
      /* Only a typed slot needs to search through grouping for an existing
         editor. Scanning again at every ordinary parenthesis is quadratic. */
      mk_ref(Option.value(splice_id(v), ~default=Exp.rep_id(v)), v)
    /* A previously editable slot can become a container when Model
       changes. Look through its old wrapper to locate the new slots. */
    | Splice(inner) => {
        ...v,
        term: Splice(expose(ty, inner)),
      }
    | Parens(inner) => {
        ...v,
        term: Parens(expose(ty, inner)),
      }
    | Tuple(entries) =>
      switch (Typ.term_of(Typ.weak_head_normalize(ctx, ty))) {
      | Prod(tys) when List.length(tys) == List.length(entries) =>
        /* Resolve labels once, preserving the first match for malformed
           products with duplicate labels. Positional fallback stays linear. */
        let named = Hashtbl.create((module String));
        let positions =
          Array.of_list(
            List.map(tys, ~f=entry =>
              switch (entry) {
              | Grammar.Labeled(_, l, t) =>
                Option.iter(label_of(l), ~f=n =>
                  ignore(Hashtbl.add(named, ~key=n, ~data=t))
                );
                t;
              | Grammar.Unlabeled(t) => t
              }
            ),
          );
        let at = i => positions[i];
        {
          ...v,
          term:
            Tuple(
              List.mapi(entries, ~f=(i, entry) =>
                switch (entry) {
                | Grammar.Labeled(ann, l, e) =>
                  let t =
                    Option.value(
                      Option.bind(label_of(l), ~f=Hashtbl.find(named)),
                      ~default=at(i),
                    );
                  Grammar.Labeled(ann, l, expose(t, e));
                | Grammar.Unlabeled(e) =>
                  Grammar.Unlabeled(expose(at(i), e))
                }
              ),
            ),
        };
      /* Model's type there is not a product of this many entries, so it
         says nothing of where the tuple's splices are: none are exposed. */
      | _ => v
      }
    | ListLit((xs, t)) =>
      switch (Typ.term_of(Typ.weak_head_normalize(ctx, ty))) {
      | List(elt) => {
          ...v,
          term: ListLit((List.map(xs, ~f=expose(elt)), t)),
        }
      /* Not a list type there: as for a tuple, nothing is exposed. */
      | _ => v
      }
    | Ap(dir, { term: Constructor(name, _), _ } as c, payload) =>
      switch (Typ.term_of(Typ.weak_head_normalize(ctx, ty))) {
      | Sum(variants) =>
        switch (
          List.find_map(variants, ~f=variant =>
            switch (variant) {
            | ConstructorMap.Variant(n, _, Some(t))
                when String.equal(n, name) =>
              Some(t)
            | ConstructorMap.Variant(_)
            | ConstructorMap.BadEntry(_) => None
            }
          )
        ) {
        | Some(t) => {
            ...v,
            term: Ap(dir, c, expose(t, payload)),
          }
        | None => v
        }
      /* Not a sum there: as for a tuple, nothing is exposed. */
      | _ => v
      }
    /* Any other form carries no parts a model's type gives a SpliceRef
       to: write_model (SpliceStore) writes refs back into only these
       forms, so the two agree on where splices are. */
    | _ => v
    };
  expose(model_t, arg);
};

/* The same product, list and constructor paths govern runtime writes,
   the editor's eligible cells and the statics' splice expansion. */
let write_splice_refs = (~ctx, ~model_t, ~strip, ~write, arg) =>
  map_splices(
    ~runtime=(strip, write),
    ~ctx,
    ~model_t,
    ~mk_ref=(_, v) => v,
    arg,
  );

let model_splice_ids = (~ctx, ~model_t, arg) => {
  let ids = ref([]);
  ignore(
    map_splices(
      ~ctx,
      ~model_t,
      ~mk_ref=
        (id, v) => {
          ids := [Id.to_string(id), ...ids^];
          v;
        },
      arg,
    ),
  );
  List.rev(ids^);
};

let expose_splice_refs = (~ctx, ~model_t, arg) =>
  map_splices(
    ~ctx,
    ~model_t,
    ~mk_ref=(id, code) => splice_ref(Id.to_string(id), code),
    arg,
  );

/* Only a slot typed as the builtin SpliceRef can hold client code.
   Check the surrounding data independently of the code in those slots. */
let closed_model = (~elaborated=?, ~ctx, ~model_t, arg) => {
  /* Client code may use outer bindings. Record only the typed slots,
     then erase the same pieces in the elaboration before checking it.
     At init and write-back there is only the returned value. */
  let slots = ref(Id.Set.empty);
  let written =
    map_splices(
      ~ctx,
      ~model_t,
      ~mk_ref=
        (_, code) => {
          slots := Id.Set.add(slots^, Exp.rep_id(code));
          F.Exp.tuple([]);
        },
      arg,
    );
  let checked =
    switch (elaborated) {
    | None => written
    | Some(e) when Id.Set.is_empty(slots^) => e
    | Some(e) =>
      Exp.map_term(
        ~f_exp=
          (continue, part) =>
            List.exists(IdTagged.ids(part), ~f=Id.Set.mem(slots^))
              ? F.Exp.tuple([]) : continue(part),
        e,
      )
    };
  model_value(~written, ~elaborated=checked);
};

let runtime_model_value = value =>
  model_value(~written=value, ~elaborated=value);

let closed_model_message = "Expected a closed model value for this livelit";
