open Util;
open Virtual_dom.Vdom;
open ProjectorBase;
open Language;

/* The term-shape helpers are in their own unsealed module so tests can
   reach them; M below is sealed by the Projector signature. */
module Shape = {
  /* The one definition of what a livelit application looks like: its name,
     its model, and how to rebuild the term around another model.

     The statics at the projector's id describe the Projector node itself,
     and a slide's ^^livelit(...) invoke adds a Parens layer, so look
     through both (Exp.split_wrappers) and put them back when rebuilding. */
  let split_livelit_app =
      (e: Exp.t): option((string, Exp.t, Exp.t => Exp.t)) => {
    let (core, rewrap) = Exp.split_wrappers(e);
    switch (core.term) {
    | Ap(dir, { term: LivelitName(llname), _ } as name, model) =>
      let with_model = new_model =>
        rewrap({
          ...core,
          term: Ap(dir, name, new_model),
        });
      Some((llname, model, with_model));
    | Ap(_)
    /* The peel above never leaves a Parens or a Projector on top; they are
       listed only so the match is exhaustive. */
    | Parens(_)
    | Projector(_)
    | Splice(_)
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
    | Let(_)
    | Theorem(_)
    | ProofObject(_)
    | Forall(_)
    | FixF(_)
    | TyAlias(_)
    | Use(_)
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
    | ModuleExp(_) => None
    };
  };

  /* `(code)`, a splice's text form, as that splice in its parens: each
     parenthesized value in a use's model, a field's, a list item's or the
     model's own. The parens of a tuple are looked into, not spliced. Parens
     around a splice already are left, so a use made again keeps its
     splices. [seg] is the use, `^name(model)`. None if no value is new to
     splice. */
  let splice_parens = (seg: Base.segment): option(Base.segment) => {
    let made = ref(false);
    let is_tuple = (inner: Base.segment) =>
      !List.is_empty(snd(Segment.split_at_commas(inner)))
      || Option.is_some(TableCore.split_at_label_sep(inner));
    let rec value = (v: Base.segment): Base.segment => {
      let (lead, core, trail) = TableCore.split_outer_secondary(v);
      let around = (t: Base.tile, inner: Base.segment) =>
        lead
        @ [
          Base.Tile({
            ...t,
            children: [inner],
          }),
        ]
        @ trail;
      switch (core) {
      | [Base.Tile({ children: [inner], _ } as t)]
          when Tile.has_label(t, ["(", ")"]) =>
        switch (TableCore.split_outer_secondary(inner)) {
        | (_, [], _)
        | (_, [Base.Splice(_)], _) => v
        | _ when is_tuple(inner) => around(t, groups(inner))
        | _ =>
          made := true;
          around(t, [Piece.mk_splice(inner)]);
        }
      | [Base.Tile({ children: [inner], _ } as t)]
          when Tile.has_label(t, ["[", "]"]) =>
        around(t, groups(inner))
      | _ => v
      };
    }
    and groups = (inner: Base.segment): Base.segment =>
      TableCore.map_comma_groups(field, inner)
    and field = (f: Base.segment): Base.segment =>
      switch (TableCore.split_at_label_sep(f)) {
      | Some((prefix, v)) => prefix @ value(v)
      | None => value(f)
      };
    /* The application's parens, after the livelit's name. */
    let seg =
      List.mapi(seg, ~f=(i, p: Base.piece) =>
        switch (p) {
        | Tile({ children: [arg], _ } as t)
            when i > 0 && Tile.has_label(t, ["(", ")"]) =>
          Base.Tile({
            ...t,
            children: [groups(arg)],
          })
        | _ => p
        }
      );
    made^ ? Some(seg) : None;
  };

  let livelit_app = (e: Exp.t): option((string, Exp.t)) =>
    Option.map(split_livelit_app(e), ~f=((llname, model, _)) =>
      (llname, model)
    );

  let replace_in_exp =
      (updated_model_term: TermBase.Exp.t, exp: TermBase.Exp.t)
      : option(TermBase.Exp.t) =>
    Option.map(split_livelit_app(exp), ~f=((_, _, with_model)) =>
      with_model(updated_model_term)
    );

  let replace_model_term =
      (updated_model_term: TermBase.Exp.t, start_term: TermBase.Any.t)
      : TermBase.Any.t =>
    switch (start_term) {
    | Exp(exp) =>
      switch (replace_in_exp(updated_model_term, exp)) {
      | Some(exp) => Exp(exp)
      | None =>
        print_endline(
          "Warning - LivelitProj.replace_model_term: not a livelit application",
        );
        start_term;
      }
    | Pat(_)
    | Typ(_)
    | Rul(_)
    | TPat(_)
    | Mod(_)
    | Sig(_)
    | MPat(_)
    | Label(_)
    | Drv(_)
    | Any () =>
      print_endline("Warning - LivelitProj.replace_model_term: not an Exp");
      start_term;
    };
};

module M: Projector = {
  open Shape;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  /* The last failed write belongs to this box, not the program. */
  type model = option(string);
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type action = option(string);

  /* The statics at the projector, if they are an expression's. */
  let exp_info = (info: info): option(Info.exp) =>
    switch (info.statics) {
    | Some(InfoExp(exp)) => Some(exp)
    | Some(InfoDrv(_))
    | Some(InfoPat(_))
    | Some(InfoTyp(_))
    | Some(InfoTPat(_))
    | Some(InfoMod(_))
    | Some(InfoSig(_))
    | Some(InfoMPat(_))
    | Some(InfoLabel(_))
    | Some(Secondary(_))
    | None => None
    };

  /* A defined livelit's use's parenthesized values are its splices
     (Shape.splice_parens). A built-in's model has none: its OCaml reads it
     as written. */
  let init = (any: Language.Any.t, seg: Base.segment) =>
    switch (any) {
    | Exp(e) =>
      switch (livelit_app(e)) {
      | Some((name, _)) =>
        let builtin =
          List.exists(Livelit.livelits, ~f=(ll: LivelitCtx.raw_livelit) =>
            String.equal(ll.name, name)
          );
        let override = builtin ? None : splice_parens(seg);
        Some((None, Option.map(override, ~f=s => Syntax(s))));
      | None => None
      }
    | Pat(_)
    | Typ(_)
    | Rul(_)
    | TPat(_)
    | Mod(_)
    | Sig(_)
    | MPat(_)
    | Label(_)
    | Drv(_)
    | Any () => None
    };

  module F = IdTagged.FreshGrammar;

  /* The value a splice's code has in the run: the latest sample of it, if
     it is probed, or else its code run as a definition is, with the lets
     it depends on (UserLivelitEval.splice_value). None if it has none. */
  let splice_value = (info: info, id: string, code: Exp.t): option(Exp.t) =>
    switch (Id.of_string(id)) {
    | None => None
    | Some(splice) =>
      let sampled =
        Option.bind(info.dynamics_at(splice), ~f=samples =>
          List.max_elt(samples, ~compare=(a: Sample.t, b: Sample.t) =>
            Int.compare(a.seq, b.seq)
          )
        );
      switch (sampled) {
      | Some(s) => Some(s.value)
      | None =>
        UserLivelitEval.splice_value(
          ~statics_at=info.statics_at,
          ~splice,
          code,
        )
        |> Result.ok
      };
    };

  /* A model whose refs hold their splices' values in the run, or holes, as
     a view is given it. */
  let with_splice_values = (info: info, model: Exp.t): Exp.t =>
    SpliceStore.map_refs(
      (id, code) =>
        switch (splice_value(info, id, code)) {
        | Some(value) => value
        | None => F.Exp.empty_hole()
        },
      model,
    );

  /* How a view's splice commands are answered (Sec. 3.2.3). A ref holds the
     value its splice had in the run, or a hole where it has none: editor
     draws the splice in its sub-editor (HTML Splice, which HazelDOM draws
     through the box's splice_view), result_view the value, and
     eval_splice gives the value. */
  let view_handlers: UserLivelitEval.view_handlers = {
    let ctr = (name, arg) =>
      F.Exp.ap(Operators.Forward, F.Exp.constructor(name, None), arg);
    let none = F.Exp.constructor("None", None);
    let value_of = r =>
      switch (UserLivelitEval.of_splice_ref(r)) {
      | Some((_, value)) =>
        switch (DHExp.strip_value_wrappers(value).term) {
        | EmptyHole => None
        /* Only the empty hole signals that this run supplied no value.
           Pass every other result through without interpreting it. */
        | _ => Some(value)
        }
      | None => None
      };
    let is_ref = r => Option.is_some(UserLivelitEval.of_splice_ref(r));
    let expects = name => Error(name ++ " expects a SpliceRef");
    {
      eval_splice: r =>
        switch (is_ref(r), value_of(r)) {
        | (false, _) => expects("eval_splice")
        | (true, Some(v)) => Ok(ctr("Some", ctr("Val", v)))
        | (true, None) => Ok(none)
        },
      editor: (r, _) =>
        is_ref(r) ? Ok(ctr("Splice", r)) : expects("editor"),
      result_view: (r, _) =>
        switch (is_ref(r), value_of(r)) {
        | (false, _) => expects("result_view")
        | (true, Some(_)) => Ok(ctr("Some", ctr("SpliceResult", r)))
        | (true, None) => Ok(none)
        },
    };
  };

  /* (^ticket(694), ^ticket(714), ^ticket(715); from #2817) hazel-jit: with
     Compiled views on (HazelJitValue.enabled), a livelit's definition, with
     the lets it depends on (UserLivelitEval.closed_definition), is compiled
     to JS once, and its view and update run as that JS. Anything it does
     not compile, or a run that fails, falls back to the interpreter as
     before, and the console says why, once. */
  let jit_warned: Stdlib.Hashtbl.t(string, unit) = Stdlib.Hashtbl.create(16);
  let jit_warn = (why: string): unit =>
    if (!Stdlib.Hashtbl.mem(jit_warned, why)) {
      Stdlib.Hashtbl.add(jit_warned, why, ());
      Js_of_ocaml.Console.console##warn(
        Js_of_ocaml.Js.string("hazel-jit: " ++ why),
      );
    };
  /* The definition, closed, when hazel-jit is on */
  let jit_closed = (info: info, ~binder: Id.t, def: Exp.t): option(Exp.t) =>
    if (! HazelJitValue.enabled^) {
      None;
    } else {
      switch (
        UserLivelitEval.closed_definition(
          ~statics_at=info.statics_at,
          ~binder,
          def,
        )
      ) {
      | Ok(closed) => Some(closed)
      | Error(why) =>
        jit_warn("a livelit runs on the interpreter: " ++ why);
        None;
      };
    };
  /* The compiled view's command on a model, carried back as Hazel and
     walked to its HTML */
  /* A mounted surface can reinstall its callback when the compiled
     definition changes, including an undo that reuses a cached definition. */
  let revisions = Stdlib.Hashtbl.create(8);
  let compiled_view_html =
      (~use, closed: Exp.t, model: Exp.t): option(result(Exp.t, string)) =>
    switch (HazelJitValue.view_of_def(~env=Builtins.env_init, closed)) {
    | Error(why) =>
      jit_warn("a livelit's view runs on the interpreter: " ++ why);
      HazelJitValue.count(~why, "view on the interpreter");
      None;
    | Ok(v) =>
      switch (
        HazelJitValue.with_budget(() => HazelJitValue.call_view_why(v, model))
      ) {
      /* this model could not go into JS: the next may, so the definition
         stays compiled */
      | Error(Model(why)) =>
        HazelJitValue.count(~why, "view on the interpreter");
        None;
      | Error(Call(why)) =>
        HazelJitValue.give_up(closed, why);
        jit_warn("a livelit's view runs on the interpreter: " ++ why);
        HazelJitValue.count(~why, "view on the interpreter");
        None;
      | Ok(js) =>
        switch (HazelJitValue.answer_of(v, js)) {
        | Ok(cmd) =>
          UserLivelitEval.remember(
            revisions,
            use,
            HazelJitValue.revision(v),
          );
          HazelJitValue.count("view compiled");
          Some(
            UserLivelitEval.view_of_command(~handlers=view_handlers, cmd),
          );
        | Error(why) =>
          HazelJitValue.give_up(closed, why);
          jit_warn("a livelit's view runs on the interpreter: " ++ why);
          None;
        }
      }
    };
  /* The last compiled view per use, by the use's id: the closed definition
     and the model it was given, and what it answered. A redraw asks for a
     use's drawing twice, for its box's size and for the box, and the
     compiled view runs once, as the interpreter's does (UserLivelitEval.view):
     the answer is reused while both read the same (Exp.fast_equal). At most
     64 uses are kept; one past that empties the table. */
  let compiled_viewed:
    Stdlib.Hashtbl.t(Id.t, (Exp.t, Exp.t, option(result(Exp.t, string)))) =
    Stdlib.Hashtbl.create(8);
  let lookup_compiled = UserLivelitEval.view_lookup(compiled_viewed);
  let compiled_view_once =
      (~use: Id.t, closed: Exp.t, model: Exp.t)
      : option(result(Exp.t, string)) =>
    switch (lookup_compiled(use)) {
    | Some((c, m, html))
        when Exp.fast_equal(c, closed) && Exp.fast_equal(m, model) => html
    | Some(_)
    | None =>
      let html = compiled_view_html(~use, closed, model);
      UserLivelitEval.remember(compiled_viewed, use, (closed, model, html));
      html;
    };
  /* A compiled update stages foreign writes until the editor accepts the model.
     Unsupported commands fall back before anything is committed. */
  let compiled_update =
      (closed: Exp.t, model: Exp.t, action: Exp.t)
      : option((Exp.t, unit => unit)) =>
    switch (HazelJitValue.view_of_def(~env=Builtins.env_init, closed)) {
    | Error(_) => None
    | Ok(v) =>
      switch (
        HazelJitValue.with_budget(() =>
          HazelJitValue.prepare_update(v, model, action)
        )
      ) {
      | Ok(m) =>
        HazelJitValue.count("update compiled");
        Some(m);
      | Error(why) =>
        jit_warn("an update runs on the interpreter: " ++ why);
        HazelJitValue.count(~why, "update on the interpreter");
        None;
      }
    };

  /* A defined livelit's use (LivelitCtx.Defined): its interpreter fallback,
     the model as the statics elaborated it (as its expansion is given it),
     and the HTML view answers for that model with its splices' values
     (UserLivelitEval); or why the use can't be drawn. */
  let defined_drawing =
      (
        info: info,
        ~binder: Id.t,
        ~ctx,
        ~model_t,
        ~elab_term: Exp.t,
        def: option(Exp.t),
        model: Exp.t,
      )
      : result((Lazy.t(result(Exp.t, string)), Exp.t, Exp.t), string) =>
    switch (def) {
    /* The statics' own message for the definition: it gives no members to
       run. */
    | None =>
      let (words, code) = UserLivelit.not_module_message;
      Error(words ++ code);
    | Some(def) =>
      /* UserLivelit.expansion passes the entire elaborated model to
         expand. For a single SpliceRef the source id belongs to the
         code inside the generated reference, so looking up that id
         would pass the code alone to view and update. */
      switch (Exp.strip_wrappers(elab_term).term) {
      | Ap(_, _, model_elab)
          when
            !
              UserLivelit.closed_model(
                ~elaborated=model_elab,
                ~ctx,
                ~model_t,
                model,
              ) =>
        Error(Language.UserLivelit.closed_model_message)
      | Ap(_, _, model_elab) =>
        let view =
          UserLivelitEval.view(~handlers=view_handlers, ~use=info.id);
        let viewed = with_splice_values(info, model_elab);
        /* A compiled view and update do not need an interpreter closure.
           Running the same dependencies first in the interpreter can
           exhaust its budget before compiled code gets a chance to run. */
        let fallback =
          lazy(
            UserLivelitEval.definition(
              ~statics_at=info.statics_at,
              ~binder,
              def,
            )
          );
        let compiled =
          Option.bind(jit_closed(info, ~binder, def), ~f=closed =>
            compiled_view_once(~use=info.id, closed, viewed)
          );
        let html =
          switch (compiled) {
          | Some(Ok(_) as html) => html
          | Some(Error(_))
          | None =>
            Result.bind(Lazy.force(fallback), ~f=value =>
              view(value, viewed)
            )
          };
        Result.map(html, ~f=html => (fallback, model_elab, html));
      /* Only an application carries the argument of expand. Refuse
         any other form instead of guessing which term is the model. */
      | _ =>
        Error(
          "Expected the elaborated livelit expansion to be an application.",
        )
      }
    };

  /* The widest a box saying why a use can't be drawn gets, in columns,
     before its message wraps. */
  let error_columns = 60;

  /* A box that holds err whole: as wide as its words need, up to
     error_columns, with a column of padding each side, and as many rows as
     they fill at that width, wrapped at spaces as its CSS wraps them. A
     word wider than the box is broken across rows. */
  let error_shape = (err: string): ProjectorCore.Shape.t => {
    let lines =
      List.fold(
        String.split(err, ~on=' '),
        ~init=[],
        ~f=(lines, word) => {
          let width = Unicode.Width.columns_of_string(word);
          switch (lines) {
          | [line, ...rest] when line + 1 + width <= error_columns => [
              line + 1 + width,
              ...rest,
            ]
          | _ => [width, ...lines]
          };
        },
      );
    let rows =
      List.sum((module Int), lines, ~f=line =>
        max(1, (line + error_columns - 1) / error_columns)
      );
    let widest = min(error_columns, List.fold(lines, ~init=0, ~f=Int.max));
    ProjectorCore.Shape.{
      horizontal: widest + 2,
      vertical: rows <= 1 ? Inline : Block(rows - 1),
    };
  };

  /* Says no rows for its splices, which its view draws where it puts
     them. */
  let splice_rows = (_, _, _) => Util.Id.Map.empty;
  /* Has no splices to give a context menu items for. */
  let context_actions = (_, _, ~splice as _) => [];
  let placeholder = (failure, info, _): ProjectorCore.Shape.t => {
    /* Default size */
    let default = ProjectorCore.Shape.inline(32);
    switch (exp_info(info)) {
    | None => default
    | Some({ ctx, user_term, elab_term, _ }) =>
      switch (livelit_app(user_term)) {
      | None => default
      | Some((llname, model)) =>
        switch (Ctx.lookup_livelit(ctx, llname)) {
        | None => default
        | Some({ impl: LivelitCtx.Builtin(_), size, _ }) => size
        | Some({
            impl: LivelitCtx.Defined(def),
            model_t,
            id: binder,
            size,
            _,
          }) =>
          switch (
            defined_drawing(
              info,
              ~binder,
              ~ctx,
              ~model_t,
              ~elab_term,
              def,
              model,
            )
          ) {
          | Ok((_, _, html)) =>
            let size =
              Option.value(HazelDOM.block_size(html), ~default=size);
            switch (failure) {
            | None => size
            | Some(reason) =>
              let message = error_shape(reason);
              let rows = (s: ProjectorCore.Shape.t) =>
                switch (s.vertical) {
                | Inline => 1
                | Tab(n)
                | Block(n) => n + 1
                };
              ProjectorCore.Shape.{
                horizontal: max(size.horizontal, message.horizontal),
                vertical: Block(rows(size) + rows(message) - 1),
              };
            };
          | Error(err) => error_shape(err)
          }
        }
      }
    };
  };

  let update = (_, _, failure: action): model => failure;

  /* Evaluation substitutes captured values into returned functions. Check
     what would actually be written, including names inside those functions. */
  let writable = (value: Exp.t) =>
    switch (
      List.find(Exp.free_vars(value), ~f=name =>
        Option.is_none(Environment.lookup(Builtins.env_init, name))
      )
    ) {
    | Some(name) =>
      Error(
        "The model still refers to " ++ name ++ ". It needs a closed value.",
      )
    | None when !UserLivelit.runtime_model_value(value) =>
      Error("The update did not return a value.")
    | None => Ok(value)
    };

  let focusable =
    Focusable.{
      pointer: Some(FocusEffect.schedule),
      keyboard: None,
    };

  let elaborate_syntax = false;
  let error = (_, _): option(ProjectorBase.error) => None;

  let error_view = (err: string): Node.t =>
    Node.div(
      ~attrs=[Attr.classes(["livelit-error"]), Attr.title(err)],
      [Node.text(err)],
    );

  let view =
      (
        {
          model: failure,
          info,
          parent,
          local,
          view_seg,
          splice_view,
          splices,
          _,
        }:
          View.args(model, action),
      )
      : View.t =>
    switch (exp_info(info)) {
    | None => View.mk(Node.text("No livelit found"))
    | Some({ ctx, user_term, elab_term, _ }) =>
      switch (livelit_app(user_term)) {
      | None => View.mk(Node.text("No livelit found"))
      | Some((ll_name, model)) =>
        /* Writes a new model into the program in place of the use's. */
        let refuse = reason => local(Some("Model unchanged. " ++ reason));
        let write = (new_model: Exp.t) => {
          let syntax =
            try(
              info.utility.lift_syntax(
                ~inline=true,
                replace_model_term(new_model),
                info.syntax,
              )
            ) {
            | _ => None
            };
          switch (syntax) {
          | Some(s) =>
            let send = parent(SetSyntax(s));
            switch (failure) {
            | None => send
            | Some(_) => Effect.Many([local(None), send])
            };
          | None => refuse("The new model could not be converted to code.")
          };
        };
        /* Writes a new model into the use as a term, which keeps the code of
           each splice the use already has (SetTerm). */
        let write_term = (new_model: Exp.t) =>
          switch (info.utility.seg_to_term(info.syntax)) {
          | Some(term) =>
            Effect.Many([
              local(None),
              parent(SetTerm(replace_model_term(new_model, term), true)),
            ])
          | None => refuse("The model could not be read.")
          };
        /* A splice of this use, by the id its ref names: its sub-editor, or
           the value it had, drawn as the projector draws a term. */
        let editor_ids =
          lazy(
            List.fold(
              splices, ~init=Maps.StringMap.empty, ~f=(ids, s: Base.splice) =>
              Maps.StringMap.set(ids, ~key=Id.to_string(s.id), ~data=s.id)
            )
          );
        let render_splice = (~allowed, id: string, value: option(Exp.t)) =>
          switch (value) {
          | Some(v) =>
            let seg = info.utility.exp_to_seg(~inline=true, v);
            Some(view_seg(Sort.Exp, seg));
          | None when !Hash_set.mem(allowed, id) => None
          | None =>
            Maps.StringMap.find(Lazy.force(editor_ids), id)
            |> Option.map(~f=splice_view)
          };
        /* What the box draws, and its class: a built-in's name, which its
           CSS styles, but never a defined livelit's, as a name chosen in a
           program could be any class of the page. */
        let drawn =
          switch (Ctx.lookup_livelit(ctx, ll_name)) {
          | None => Ok((ll_name, Node.text("No livelit found")))
          | Some({ impl: LivelitCtx.Builtin({ update, view, _ }), _ }) =>
            let send = action => write(update(action, model));
            switch (view(model, send)) {
            | LivelitCtx.Vdom(node) => Ok((ll_name, node))
            /* An HTML value's handlers make actions. */
            | LivelitCtx.Html(html) =>
              Ok((
                ll_name,
                HazelDOM.render(
                  {
                    HazelDOM.inject: send,
                    /* on_payload has logged why. */
                    check_handler: _ => None,
                    no_msg: (_, err) => refuse(err),
                    splice_view: HazelDOM.no_splices,
                  },
                  html,
                ),
              ))
            };
          | Some({ impl: LivelitCtx.Defined(def), model_t, id: binder, _ }) =>
            defined_drawing(
              info,
              ~binder,
              ~ctx,
              ~model_t,
              ~elab_term,
              def,
              model,
            )
            |> Result.map(~f=((fallback, model_elab, html)) => {
                 /* The model an update answers, with the splices it makes
                    or sets written into the use (SpliceStore). */
                 let existing =
                   UserLivelit.model_splice_ids(~ctx, ~model_t, model);
                 let inject = action => {
                   let base = SpliceStore.blank_refs(model_elab);
                   let compiled =
                     Option.bind(def, ~f=def =>
                       Option.bind(jit_closed(info, ~binder, def), ~f=closed =>
                         compiled_update(closed, base, action)
                       )
                     );
                   /* Prepare first. Conversion can reject an otherwise successful
                      update, so publish only after the transaction commits. */
                   let finish = result =>
                     switch (result) {
                     /* Returning the unchanged ref publishes only the foreign
                        write. Refresh the box without rewriting its syntax. */
                     | (new_model, [])
                         when
                           List.is_empty(existing)
                           && Option.is_some(
                                UserLivelitEval.of_foreign_ref(base),
                              )
                           && Exp.fast_equal(base, new_model) =>
                       Ok(() => local(None))
                     | (new_model, []) when List.is_empty(existing) =>
                       Result.map(writable(new_model), ~f=(model, ()) =>
                         write(model)
                       )
                     | (new_model, effects) =>
                       Result.map(
                         SpliceStore.prepare_model(
                           ~ctx,
                           ~model_t,
                           ~parse=info.utility.string_to_exp,
                           ~effects,
                           ~existing,
                           new_model,
                         ),
                         ~f=(model, ()) =>
                         write_term(model)
                       )
                     };
                   switch (
                     switch (compiled) {
                     | Some((new_model, commit)) =>
                       Result.map(
                         finish((new_model, [])),
                         ~f=publish => {
                           commit();
                           publish;
                         },
                       )
                     | None =>
                       Result.bind(Lazy.force(fallback), ~f=value =>
                         UserLivelitEval.update_with(
                           ~finish,
                           value,
                           base,
                           action,
                         )
                       )
                     }
                   ) {
                   | Ok(publish) => publish()
                   | Error(err) => refuse(err)
                   };
                 };
                 (
                   "defined-livelit",
                   HazelDOM.render(
                     {
                       HazelDOM.inject,
                       check_handler: _ => None,
                       no_msg: (_, err) => refuse(err),
                       splice_view:
                         render_splice(
                           ~allowed=
                             Hash_set.of_list((module String), existing),
                         ),
                     },
                     html,
                   ),
                 );
               })
          };
        switch (drawn) {
        | Ok((cls, node)) =>
          let drawing =
            Node.div(
              ~attrs=[
                Attr.class_(cls),
                Attr.id(Id.cls(info.id)),
                switch (Stdlib.Hashtbl.find_opt(revisions, info.id)) {
                | Some(n) =>
                  Attr.create("data-livelit-revision", Int.to_string(n))
                | None => Attr.empty
                },
                HazelDOM.keep_keys,
              ],
              [node],
            );
          switch (failure) {
          | None => View.mk(drawing)
          | Some(reason) =>
            View.mk(
              ~error=true,
              Node.div(
                ~attrs=[Attr.class_("livelit-refused")],
                [error_view(reason), drawing],
              ),
            )
          };
        | Error(err) => View.mk(~error=true, error_view(err))
        };
      }
    };
};
