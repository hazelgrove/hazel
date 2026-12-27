open Virtual_dom.Vdom;
open Node;
open Util.WebUtil;

/* Inline `span` (not a `div`) so an alias name placed alongside
   another inline node — e.g. the `type` keyword — sits on the same
   line. The parent `.context-entry` is `display: flex` so it
   shrinks to its single-line content; only the wrapper line as a
   whole is wrapped/expanded on hover. */
let alias_view = (s: string): Node.t =>
  span_c("typ-alias-view", [text(s)]);

let jump_to = entry => Globals.Update.JumpToTile(Language.Ctx.get_id(entry));

/* The types that the panel shows of these entries, in whose rows a name is to
   mean one variable. */
let types_of = (ctx: Language.Ctx.t, entries: list(Language.Ctx.entry)) =>
  List.filter_map(entries, ~f=entry =>
    switch (entry) {
    | VarEntry({ typ, _ })
    | LivelitEntry({ expansion_t: typ, _ })
    | TVarEntry({ kind: Singleton(typ), _ }) => Some(typ)
    | ConstructorEntry({ typ, _ }) =>
      Some(
        Language.ImplicitQuantification.shown_type(
          ~of_constructor=true,
          ctx,
          typ,
        ),
      )
    | TVarEntry({ kind: Abstract | Called(_), _ }) => None
    }
  );

/* [ctx]: the context that the panel shows, which [entry] is in. [beside]: the
   names in all its rows. */
let context_entry_view =
    (~globals, ~ctx: Language.Ctx.t, ~beside, entry: Language.Ctx.entry)
    : Node.t => {
  let view_type = (~ctx=ctx, ~of_constructor=false, ty) =>
    CodeViewable.view_typ(
      ~globals,
      ~settings={
        secondary: AutoFormat,
        parenthesization: Defensive,
        label_format: QuoteWhenNecessary,
        inline: true,
        fold_case_clauses: false,
        fold_fn_bodies: `NoFold,
        hide_fixpoints: false,
        show_ascriptions: true,
        show_filters: false,
        show_unknown_as_hole: true,
        use_literal_lexemes: false,
        hole_tiles: false,
        show_implicit_quantifiers: true,
        cut_types: true,
        project_tables: false,
      },
      ~ctx,
      ~beside,
      ~of_constructor,
      ty,
    );
  let div_name = div(~attrs=[clss(["name"])]);
  /* Render a type alias entry as a declaration:
       `type Name(a, b) = body` for parameterized aliases,
       `type Name = body` for non-parameterized,
       `Name :: Type` for abstract type variables.
     Strip the outer `Rec(_, _)` of a self-referential alias, whose
     displayed name binds the recursive reference implicitly — but only
     when the `Rec` binds this very entry (same type variable, same
     binding id). Any other `Rec` (one copied from another alias, say)
     is shown as written, as stripping it would leave its binder's
     references unbound.
     Emit the `type` keyword and the alias name in a single
     `div_name` flex child so the parent's `gap: 0.5em` doesn't
     widen the gap between them. */
  let typ_keyword = span_c("typ-keyword", [text("type ")]);
  let view_tvar_entry =
      ({ name: tvar, id, kind, typ_kind, _ }: Language.Ctx.tvar_entry)
      : list(Node.t) => {
    let name = Language.TyVar.written(tvar);
    switch (kind) {
    | Abstract
    | Called(_) => [
        div_name([alias_view(name)]),
        div_c("seperator", [text("::")]),
        Kind.view(~globals, ~ctx, ~typ_kind, kind),
      ]
    | Singleton(ty) =>
      let unwrapped =
        switch (Language.Typ.term_of(ty)) {
        | Rec(binder, body)
            when
              Option.equal(
                Language.TyVar.equal,
                Language.TPat.tyvar_of_utpat(binder),
                Some(tvar),
              )
              && Language.Id.equal(Language.TPat.rep_id(binder), id) => body
        /* Not this alias's own `rec` wrapper: show the type as it is. */
        | _ => ty
        };
      switch (Language.Typ.term_of(unwrapped)) {
      | TypAbs(binder, body) => [
          div_name([
            typ_keyword,
            alias_view(
              name
              ++ "("
              /* The binders and not [binder], which may have parentheses of
                 its own: `abs (a, b) -> …`. */
              ++ (
                Language.TPat.binders_of(binder)
                |> List.map(~f=Language.Typ.pretty_print_tvar)
                |> String.concat(~sep=", ")
              )
              ++ ")",
            ),
          ]),
          div_c("seperator", [text("=")]),
          /* The parameters are shown beside the name, and not in the body. */
          view_type(
            ~ctx=
              Language.Typ.bind_binders(
                ctx,
                Language.TPat.binders_of(binder),
              ),
            body,
          ),
        ]
      /* Only a type function has parameters to show beside the name. */
      | _ => [
          div_name([typ_keyword, alias_view(name)]),
          div_c("seperator", [text("=")]),
          view_type(unwrapped),
        ]
      };
    };
  };
  let attrs = [
    Attr.on_click_js_of_ocaml(_ => globals.inject_global(jump_to(entry))),
    clss(["context-entry", "code"]),
  ];
  switch (entry) {
  | VarEntry({ name, typ, _ })
  | ConstructorEntry({ name, typ, _ }) =>
    let of_constructor =
      switch (entry) {
      | ConstructorEntry(_) => true
      | VarEntry(_)
      | TVarEntry(_)
      | LivelitEntry(_) => false
      };
    div(
      ~attrs,
      [
        div_name([text(name)]),
        div_c("seperator", [text(":")]),
        view_type(~of_constructor, typ),
      ],
    );
  | TVarEntry(tvar_entry) => div(~attrs, view_tvar_entry(tvar_entry))
  | LivelitEntry({ name, expansion_t, _ }) =>
    div(
      ~attrs=[
        Attr.on_click_js_of_ocaml(_ =>
          globals.inject_global(jump_to(entry))
        ),
        clss(["context-entry", "code", "livelit-entry"]),
      ],
      [
        div_name([text("^" ++ name)]),
        div_c("seperator", [text(":")]),
        view_type(expansion_t),
      ],
    )
  };
};

let ctx_sorts_view = (~globals, ctx: Language.Ctx.t): list(Node.t) => {
  let entries =
    (
      ctx
      |> Language.Ctx.filter_shadowed
      |> Language.Ctx.filter_stepper_filter_variables
    ).
      entries
    |> List.rev;
  let beside =
    CodeViewable.names_beside(~globals, ctx, types_of(ctx, entries));
  List.map(entries, ~f=context_entry_view(~globals, ~ctx, ~beside));
};

let ctx_view = (~globals, ctx: Language.Ctx.t): Node.t =>
  div_c("context-inspector", ctx_sorts_view(~globals, ctx));

let view = (~globals: Globals.t, ci: option(Language.Statics.Info.t)): Node.t => {
  let clss =
    clss(
      ["context-inspector"]
      @ (globals.settings.context_inspector ? ["visible"] : []),
    );
  switch (ci) {
  | Some(ci) when globals.settings.context_inspector =>
    div(~attrs=[clss], ctx_sorts_view(~globals, Language.Info.ctx_of(ci)))
  | _ => div([])
  };
};
