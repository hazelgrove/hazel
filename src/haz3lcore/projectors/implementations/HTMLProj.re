open Util;
open Virtual_dom.Vdom;
open ProjectorBase;
open Language;

/* The HTML projector draws an HTML value written in the program and makes
   it live. A handler's msg is a function from that HTML to new HTML, and
   firing it writes the result into the program in place of the old: Elm's
   architecture, with the program text as the model and update = apply.

   It draws its syntax, not the syntax's value: the program text is what a
   msg rewrites, so it is what the projector shows. A part that is computed
   rather than written out, such as Text(string_of_int(n)), draws as
   HazelDOM's marked hole until a msg writes it out.

   From livelits-mvp-core2's HTMLProj.re, its syntax commit only. */

let is_element = (name: string): bool =>
  List.mem(HazelDOM.element_names, name, ~equal=String.equal);

/* An HTML constructor applied, or Br, the one element that takes no
   argument: a bare Div is the name alone, as Alt+L finds it with the caret
   on the name, not the element. A test of the syntax alone, as init sees
   no types: a mistyped argument, as in Text(1), is for the statics to
   report, and the box says it cannot draw it (not_html). */
let is_html = (e: Exp.t): bool =>
  switch (HazelDOM.constructor_of(e)) {
  | Some((name, Some(_))) => is_element(name)
  | Some((name, None)) => String.equal(name, "Br")
  | None => false
  };

/* A recursive let binds its name in its own definition only after
   elaboration inserts FixF. A name in the raw syntax alone is therefore
   insufficient evidence that a rewritten handler may capture it. */
let unbound_names = (~statics, ~before: Exp.t, after: Exp.t): list(string) => {
  let free = Exp.free_vars(before);
  let allowed =
    switch (statics) {
    | Some(Info.InfoExp({ elab_term, ctx, _ })) =>
      let external_names = Exp.free_vars(elab_term);
      (
        name =>
          List.mem(external_names, name, ~equal=String.equal)
          && Option.is_some(Ctx.lookup_var(ctx, name))
      );
    /* Without expression statics only builtins can be verified. */
    | None
    | Some(_) => (_ => false)
    };
  let suspect =
    List.filter(Exp.free_vars(after), ~f=x =>
      !List.mem(free, x, ~equal=String.equal)
      || Option.is_none(Environment.lookup(Builtins.env_init, x))
      && !allowed(x)
    );
  /* Only a possible escape needs another statics pass. A retained
     recursive let binds its name on both sides of the rewrite. */
  switch (suspect, statics) {
  | ([], _) => []
  | (_, Some(Info.InfoExp({ ctx, _ }))) =>
    let (_, elaborated) = Statics.mk(CoreSettings.on, ctx, after);
    let external_names = Exp.free_vars(elaborated);
    List.filter(suspect, ~f=x =>
      List.mem(external_names, x, ~equal=String.equal)
    );
  /* Without an expression context there is no scope to recheck in.
     Keep the possible escape rather than write an unverified name. */
  | (_, _) => suspect
  };
};

/* Diagnose against the environment that actually ran the message,
   including any builtins removed because the program shadows them. */
let program_names = (env, msg: Exp.t): list(string) =>
  List.filter(Exp.free_vars(msg), ~f=x =>
    Option.is_none(Environment.lookup(env, x))
  );

/* Applying a message evaluates computed labels in the page argument,
   but creating a function does not run its body. Do not blame a name
   used only by a dormant handler. Keep the surrounding scopes intact
   for free_vars. A payload handler runs before it even receives a page. */
let page_names = (env, html) =>
  Exp.map_term(
    ~f_exp=
      (continue, e) =>
        switch (e.term) {
        | Fun(_)
        | TypFun(_) => {
            ...e,
            term: EmptyHole,
          }
        /* Only function bodies are opaque here. All other enclosing
           expressions must let the traversal reach nested functions. */
        | _ => continue(e)
        },
    html,
  )
  |> program_names(env);

let failure =
    (
      ~env=Builtins.env_init,
      ~html: option(Exp.t)=?,
      code: Exp.t,
      err: string,
    )
    : string =>
  switch (
    Util.ListUtil.dedup(
      program_names(env, code)
      @ Option.value_map(html, ~default=[], ~f=html => page_names(env, html)),
    )
  ) {
  | [] => err
  | names =>
    "handlers can use only builtins and their own parameters for now, not "
    ++ String.concat(~sep=", ", names)
  };

/* Ordinary Hazel string tokens keep line breaks literally. Converting a
   newline to backslash-n would change the value when the box redraws. */
let writable_strings = (html: Exp.t): result(Exp.t, string) => {
  let quoted = ref(None);
  Exp.map_term(
    ~f_exp=
      (continue, e) =>
        switch (e.term) {
        | Atom(String(s)) =>
          if (Option.is_none(quoted^) && String.contains(s, '"')) {
            quoted := Some(s);
          };
          e;
        /* Only string atoms supply literal text. Every other form, including
           future containers, must delegate so nested literals are checked. */
        | _ => continue(e)
        },
    html,
  )
  |> ignore;
  switch (quoted^) {
  | None => Ok(html)
  | Some(s) =>
    Error("a string literal cannot hold a double quote, as in " ++ s)
  };
};

/* A free name may exist in both environments. Running the builtin
   would silently change the meaning of the program. Check only the
   handler being fired, so other buttons remain independent. */
let builtin_issue = (statics, name) =>
  switch (Environment.lookup(Builtins.env_init, name)) {
  /* A name absent from the runtime cannot silently resolve to a builtin.
     The usual evaluator failure explains a missing program name. */
  | None => None
  | Some(_) =>
    switch (
      Option.bind(statics, ~f=ci => Ctx.lookup_var(Info.ctx_of(ci), name))
    ) {
    | Some({ id, _ }) when Id.equal(id, Id.invalid) => None
    | Some(_) =>
      Some(
        "this handler cannot use the program's definition of "
        ++ name
        ++ " in place of the builtin",
      )
    | None =>
      Some(
        "cannot check the binding of "
        ++ name
        ++ " until statics are available",
      )
    }
  };

/* All handlers here start as syntax. Elaborate only the one about to
   fire, before either a payload or the page is applied. Local aliases are
   resolved and recursive names bound by FixF before we inspect free names.
   Livelit handlers, by contrast, have already run through elaboration. */
let prepare_handler = (info: info, handler: Exp.t) => {
  let ctx =
    switch (info.statics) {
    | Some(ci) => Info.ctx_of(ci)
    | None => Builtins.ctx_init(Some(Int))
    };
  /* The page is a syntax value, so don't insert casts around its
     destructuring patterns. Only a local type alias or a recursive
     binding needs the elaborated form of its scope. */
  let elaborated = lazy(fst(Statics.mk(CoreSettings.on, ctx, handler)));
  let prepare = e =>
    switch (Statics.Map.lookup_exp(Exp.rep_id(e), Lazy.force(elaborated))) {
    | Some(ci) => ci.elab_term
    | None => e
    };
  let prepared =
    Exp.map_term(
      ~f_exp=
        (continue, e) =>
          switch (e.term) {
          | TyAlias(_) => prepare(e)
          | Let(_) =>
            /* Statics marks a recursive definition by inserting FixF.
               A nonrecursive let can still contain bindings to prepare. */
            let scope = prepare(e);
            switch (Exp.strip_value_wrappers(scope).term) {
            | Let(_, { term: FixF(_), _ }, _) => scope
            /* Only an inserted fixpoint calls for the elaborated let. */
            | _ => continue(e)
            };
          | Parens(_)
          | Projector(_)
          | Invalid(_)
          | EmptyHole
          | MultiHole(_)
          | DynamicErrorHole(_)
          | Deferral(_)
          | Undefined
          | Atom(_)
          | DrvQuote(_)
          | ListLit(_)
          | Constructor(_)
          | Fun(_)
          | TypFun(_)
          | Tuple(_)
          | LabelLit(_)
          | Dot(_)
          | LivelitName(_)
          | Var(_)
          | Theorem(_)
          | ProofObject(_)
          | Forall(_)
          | FixF(_)
          | Use(_)
          | Ap(_)
          | TypAp(_)
          | DeferredAp(_)
          | If(_)
          | Seq(_)
          | Test(_)
          | HintedTest(_)
          | Filter(_)
          | Closure(_)
          | Cons(_)
          | ListConcat(_)
          | UnOp(_)
          | BinOp(_)
          | BuiltinFun(_)
          | Match(_)
          | TupleExtension(_)
          | Asc(_)
          | Module(_)
          | ModuleExp(_) => continue(e)
          },
      handler,
    );

  switch (
    List.find_map(Exp.free_vars(prepared), ~f=name =>
      builtin_issue(info.statics, name)
    )
  ) {
  | Some(reason) => Error(reason)
  | None => Ok(prepared)
  };
};

/* Only this syntax projector lacks the enclosing runtime environment.
   A livelit evaluating a program definition needs that definition's
   lexical environment and must not inherit this builtin-only fallback.

   A computed label runs while the page argument is evaluated. Remove
   shadowed builtins from that environment. A dormant handler may refer
   to one without reading it, so its neighbour can still fire. */
let page_env = (statics, html) => {
  let hidden =
    List.filter(Exp.free_vars(html), ~f=name =>
      Option.is_some(builtin_issue(statics, name))
    );
  switch (hidden) {
  | [] => Builtins.env_init
  | _ =>
    Environment.to_list(Builtins.env_init)
    |> List.filter(~f=((name, _)) =>
         !List.mem(hidden, name, ~equal=String.equal)
       )
    |> Environment.of_list
  };
};

/* Init accepts incomplete source for editing. A rewrite must also draw
   at the root. Reuse the renderer with inert callbacks so its acceptance
   rules stay in sync, including its marked holes for individual children. */
let drawable = result =>
  Option.is_some(
    HazelDOM.read(
      {
        inject: _ => Effect.Ignore,
        no_msg: (_, _) => Effect.Ignore,
        prepare_handler: h => Ok(h),
        restore_syntax: _ => Fn.id,
      },
      result,
    ),
  );

/* Evaluation removes nested projectors. A part the handler returns still
   has its source id until evaluation gives the result fresh ids. Carry its
   wrappers with it, even if it moved. An equal literal written elsewhere
   is a different part and must not acquire that projector. */
let restore_projectors = sources => {
  let wrappers = ref(Id.Map.empty);
  List.iter(sources, ~f=source =>
    Exp.map_term(
      ~f_exp=
        (continue, e) => {
          switch (e.term) {
          | Projector(_) =>
            let inner = Exp.strip_wrappers(e);
            let key = Exp.rep_id(inner);
            if (!Id.Map.mem(wrappers^, key)) {
              wrappers := Id.Map.set(wrappers^, ~key, ~data=e);
            };
          /* Only a projector supplies a wrapper to carry over. */
          | _ => ()
          };
          continue(e);
        },
      source,
    )
    |> ignore
  );
  if (Id.Map.is_empty(wrappers^)) {
    Fn.id;
  } else {
    Exp.map_term(
      ~f_exp=
        (continue, e) =>
          switch (e.term) {
          /* Evaluation did not enter a dormant handler body. */
          | Projector(_) => e
          /* Restore only unchanged values originating in a wrapper. */
          | _ =>
            switch (Id.Map.find(wrappers^, Exp.rep_id(e))) {
            | Some(source) when Exp.fast_equal_ignoring_list_types(source, e) => source
            | Some(_)
            | None => continue(e)
            }
          },
      _,
    );
  };
};

/* A captured recursive function may have been substituted into a new
   handler. Its internal fixpoint cannot be written as a source variable.
   The fixpoint on a let definition stays in scope and prints as that let. */
let escaped_fixpoints = html => {
  let names = ref([]);
  Exp.map_term(
    ~f_exp=
      (continue, e) =>
        switch (e.term) {
        | FixF(p, _, _) =>
          names := Pat.bound_vars(p) @ names^;
          e;
        | Let(p, { term: FixF(bound, def, _), _ }, body)
            when
              Printed.equal.pat(
                StaticsBase.without_inserted_casts(p),
                StaticsBase.without_inserted_casts(bound),
              ) =>
          continue({
            ...e,
            term: Let(p, def, body),
          })
        /* All other expressions may contain a captured function. */
        | _ => continue(e)
        },
    html,
  )
  |> ignore;
  Util.ListUtil.dedup(names^);
};

let commit = (~statics=?, msg: Exp.t, html: Exp.t): result(Exp.t, string) => {
  let env = page_env(statics, html);
  switch (
    HazelDOM.msg_of(
      ~env,
      /* Applying a payload gives its returned function fresh IDs. Both
         that function and the current page can supply surviving widgets. */
      ~before_freshen=restore_projectors([msg, html]),
      msg,
      html,
    )
  ) {
  | Ok(result) when is_html(result) =>
    switch (
      escaped_fixpoints(result)
      @ unbound_names(~statics, ~before=html, result)
    ) {
    | [] when !drawable(result) =>
      Error("it made HTML the projector cannot draw")
    | [] => writable_strings(result)
    | names =>
      Error(
        "the HTML it made uses names nothing defines there: "
        ++ String.concat(~sep=", ", names),
      )
    }
  /* Written back, it would no longer be the projector's to draw: the edit
     would take the projector off. */
  | Ok(_) => Error("it made something other than HTML")
  | Error(err) => Error(failure(~env, ~html, msg, err))
  };
};

/* Why syntax init took can still not be drawn: it has an HTML
   constructor's name, but its argument is not written out (computed, as in
   Text(string_of_int(3)), or a hole), or it is a constructor of the
   program's own named like HTML's. The syntax alone cannot tell which. */
let not_html = (html: Exp.t): string =>
  switch (HazelDOM.constructor_of(html)) {
  | Some((name, _)) =>
    "This "
    ++ name
    ++ " cannot be drawn: its argument is not written out, or it is not HTML's "
    ++ name
  | None => "This is not HTML, so it cannot be drawn"
  };

/* The HTML the projector holds. Its syntax always makes a term, since an
   edit that breaks it takes the projector off; None only if a
   non-expression got here. */
let html_of = (info: info): option(Exp.t) =>
  Option.bind(info.utility.seg_to_term(info.syntax), ~f=Any.is_exp);

/* Why the box draws no HTML, or why the last msg wrote nothing. */
let message = (text: string): Node.t =>
  Node.div(
    ~attrs=[Attr.classes(["html-proj-error"]), Attr.title(text)],
    [Node.text(text)],
  );

module M: Projector = {
  /* Why the last msg wrote nothing, which the box shows until a msg
     writes: None while there is no such reason to show, as when the box is
     new or the last msg wrote. */
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type model = option(string);
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type action =
    | Refused(string)
    | Written;

  let init = (any: Any.t): option(model) =>
    switch (Any.is_exp(any)) {
    | Some(e) when is_html(e) => Some(None)
    | Some(_)
    | None => None
    };

  let focusable = Focusable.non;
  let elaborate_syntax = false;
  let error = (_, _): option(ProjectorBase.error) => None;

  /* A fixed box, core2's default size. core2 resized it by dragging, which
     needs the editor's cell size; dev's View.args doesn't carry that. */
  let placeholder = (_, _) =>
    ProjectorCore.Shape.{
      horizontal: 40,
      vertical: Block(11),
    };

  let update = (_, _, action: action): model =>
    switch (action) {
    | Refused(why) => Some(why)
    | Written => None
    };

  let view =
      ({ model, info, local, parent, _ }: View.args(model, action)): View.t =>
    switch (html_of(info)) {
    | None => View.mk(Node.none)
    | Some(html) =>
      /* All listeners from one drawing share the writes they have sent.
         A child and a parent may both handle one click before the next
         drawing. Even two effects constructed together must read the
         current HTML in dispatch order, when each effect runs. */
      let current = ref(html);
      let marked = ref(Option.is_some(model));
      let refuse = why =>
        Effect.lazy_(
          lazy(
            {
              marked := true;
              local(
                Refused("The handler put nothing in the program: " ++ why),
              );
            }
          ),
        );
      let inject = msg =>
        Effect.lazy_(
          lazy(
            switch (commit(~statics=?info.statics, msg, current^)) {
            | Ok(new_html) =>
              let write =
                parent(
                  SetSyntax(
                    info.utility.exp_to_syntax(~inline=true, new_html),
                  ),
                );
              current := new_html;
              if (marked^) {
                marked := false;
                Effect.Many([local(Written), write]);
              } else {
                write;
              };
            | Error(why) => refuse(why)
            }
          ),
        );
      /* A payload handler is applied before its msg is: one that fails
         there says why in the box too. */
      let dom = {
        HazelDOM.inject,
        prepare_handler: prepare_handler(info),
        restore_syntax: handler => restore_projectors([handler]),
        no_msg: (handler, err) => refuse(failure(handler, err)),
      };
      switch (HazelDOM.read(dom, html)) {
      | Some(drawn) =>
        View.mk(
          ~error=Option.is_some(model),
          Node.div(
            ~attrs=[Attr.classes(["html-proj-wrapper"]), HazelDOM.keep_keys],
            Option.to_list(Option.map(model, ~f=message)) @ [drawn],
          ),
        )
      | None =>
        View.mk(
          ~error=true,
          Node.div(
            ~attrs=[Attr.classes(["html-proj-wrapper"])],
            [message(not_html(html))],
          ),
        )
      };
    };
};
