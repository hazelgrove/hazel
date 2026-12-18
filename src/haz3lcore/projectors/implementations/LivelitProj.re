open Util;
open Virtual_dom.Vdom;
open ProjectorBase;
open Language;

/* Bumped on every optimistic-table change. ProjectorView's ViewCache keys
   livelit entries on this (like AppBridge.version for apps): the underlying
   syntax only reaches the cache key via statics_map identity, which the
   statics debounce holds stale on the commit frame — without this bump the
   event-time optimistic view would sit invisible until the deferred statics
   refresh. */
let optimistic_version: ref(int) = ref(0);
/* (^ticket(722), the drag fast path, cut B) each livelit's own version, for ProjectorView's cache: a livelit is drawn
   again only when its own optimistic entry, or its answer from the slide's compiled run, changed; not every livelit
   at every event. The run's answers retired (HazelJitRun.retired) move every livelit at once, since each then draws
   from the run's samples again. optimistic_version still moves with any of them, for caches that hold many
   livelits (ScratchMode's cells). */
let livelit_versions: Hashtbl.t(string, int) = Hashtbl.create(64);
let version_of = (id: Id.t): int =>
  HazelJitRun.retired^
  + Option.value(
      ~default=0,
      Hashtbl.find_opt(livelit_versions, Id.to_string(id)),
    );
let touch_key = (k: string): unit => {
  Hashtbl.replace(
    livelit_versions,
    k,
    1 + Option.value(~default=0, Hashtbl.find_opt(livelit_versions, k)),
  );
  incr(optimistic_version);
};
let touch = (id: Id.t): unit => touch_key(Id.to_string(id));
/* An effect that runs [eff] after the browser's next paint: at the next animation frame, then a task after it */
let after_paint = (eff: Ui_effect.t(unit)): Ui_effect.t(unit) =>
  Ui_effect.of_sync_fun(
    () =>
      ignore(
        Js_of_ocaml.Dom_html.window##requestAnimationFrame(
          Js_of_ocaml.Js.wrap_callback(_ =>
            ignore(
              Js_of_ocaml.Dom_html.setTimeout(
                () =>
                  Virtual_dom.Vdom.Effect.Expert.handle_non_dom_event_exn(
                    eff,
                  ),
                0.,
              ),
            )
          ),
        ),
      ),
    (),
  );
/* (^report(50)'s next step 4) when the slide's compiled run retires its answers after the page has drawn (a program
   found changed otherwise, after the paint), the page draws again, so no livelit is left showing a stale answer */
let () =
  HazelJitRun.on_retire :=
    (
      () =>
        switch (AppBridge.livelit_repaint^) {
        | Some(f) =>
          Virtual_dom.Vdom.Effect.Expert.handle_non_dom_event_exn(f())
        | None => ()
        }
    );

/* Commit-vs-ephemeral decision for an event-time update result: a model
   persists to the program text only when it is checkpointable (carries no
   captured environment); otherwise it lives solely in the optimistic table
   and the syntax commit is skipped (see opt_ephemeral below). */
let commit_decision =
    (new_model: TermBase.Exp.t)
    : [
        | `Commit
        | `Ephemeral
      ] =>
  MvuShape.is_checkpointable(new_model) ? `Commit : `Ephemeral;

/* --- Splices in a livelit's model ---------------------------------
 *
 * A splice is a region of the CLIENT's program held inside the widget:
 * edited in place, and typed in the surrounding scope, since splices
 * are transparent to statics. new_splice is the only command that makes
 * one (Sec. 3.2.1); the program text is where it lives. The commit
 * (SpliceStore.write_model) writes each ref in a committed model as its
 * splice, in PARENS, at the ref's position:
 *
 *     ^color((r = (0), g = (0), b = (0), a = (100)))
 *     ^cells((orient = Row, refs = [(?), (3)]))
 *
 * The parens are the durable form, and they have to be, because a splice
 * piece prints as nothing but its content and a slide loads from text --
 * so a splice cannot round-trip by itself, and `init` below rebuilds each
 * one from its parens on every load. The client's code stays INSIDE the
 * parens, which is what makes the rewrap idempotent.
 *
 * Eligible: a labeled field whose value is exactly one parenthesized
 * expression, or a list literal whose elements are. Which of those are
 * refs is decided later, by the Model type (UserLivelit.expose_splice_refs);
 * a splice anywhere else is simply the client's code in that place. */

/* Split a segment into (leading secondary, core, trailing secondary). */
let split_outer_secondary =
    (seg: Base.segment): (Base.segment, Base.segment, Base.segment) => {
  let (lead, rest) = Segment.take_while_secondary(seg);
  let (rev_trail, rev_core) = Segment.take_while_secondary(List.rev(rest));
  (lead, List.rev(rev_core), List.rev(rev_trail));
};

/* Split a field at its tuple-label separator, returning the prefix
 * through the "=" tile and the value pieces after it. */
let split_at_label_sep =
    (field: Base.segment): option((Base.segment, Base.segment)) => {
  let rec go = (prefix, ps: Base.segment) =>
    switch (ps) {
    | [] => None
    | [Base.Tile(t) as eq, ...rest] when Tile.label(t) == ["="] =>
      Some((List.rev([eq, ...prefix]), rest))
    | [p, ...rest] => go([p, ...prefix], rest)
    };
  go([], field);
};

let map_comma_groups =
    (f: Base.segment => Base.segment, seg: Base.segment): Base.segment =>
  Segment.split_at_commas(seg)
  |> Aba.map_a(f)
  |> Aba.join(Fun.id, p => [p])
  |> List.concat;

/* A parenthesized expression: Convex on both sides. The application's
 * own argument tile carries the same ["(", ")"] label but a postfix
 * mold, so the nibs are what tell them apart. */
let as_parens = (p: Base.piece): option((Base.tile, Base.segment)) =>
  switch (p) {
  /* The Parens family is op-shaped (convex both sides) by construction;
     the application family that shares its label is a distinct family. */
  | Tile({form: Form.Compound(Parens), children: [inner], _} as t) =>
    Some((t, inner))
  | _ => None
  };

/* `(<code>)` -> `(<splice code>)`. None when [seg] is not exactly one
 * parenthesized expression, or already holds a splice. */
let wrap_parens = (seg: Base.segment): option(Base.segment) => {
  open OptUtil.Syntax;
  let (lead, core, trail) = split_outer_secondary(seg);
  let* (t, inner) =
    switch (core) {
    | [p] => as_parens(p)
    | _ => None
    };
  let (ilead, icore, itrail) = split_outer_secondary(inner);
  /* `(code : T)`: a splice with its declared type. Only the code is
     spliced; the ascription stays outside it, so the splice editor shows
     the client's code alone. Only when the ascription is the ROOT of the
     parens' content: it binds tighter than `*`, so `x * 10 : Int` is
     `x * (10 : Int)`, and splitting at its `:` would change the term. It
     is the root when no top-level operator before it binds more loosely
     (a higher Precedence number) than it does. Compound typed code is
     written `((x * 10) : Int)` (SpliceStore.mk_typed_splice). */
  let looser_than_asc = (p: Base.piece) =>
    switch (p) {
    | Tile(t) =>
      let (l, r) = Tile.mold(t).nibs;
      List.exists(
        (n: Nib.t) =>
          switch (n.shape) {
          | Concave(prec) => prec > Precedence.asc
          | Convex => false
          },
        [l, r],
      );
    | _ => false
    };
  let rec last_colon = (i, found, ps: Base.segment) =>
    switch (ps) {
    | [] => found
    | [Base.Tile(t), ...rest] when Tile.label(t) == [":"] =>
      last_colon(i + 1, Some(i), rest)
    | [_, ...rest] => last_colon(i + 1, found, rest)
    };
  let (code, typed) =
    switch (last_colon(0, None, icore)) {
    | Some(k)
        when
          k > 0
          && !List.exists(looser_than_asc, fst(ListUtil.split_n(k, icore))) =>
      let (code, typed) = ListUtil.split_n(k, icore);
      let (clead, ccore, ctrail) = split_outer_secondary(code);
      (clead @ ccore, ctrail @ typed);
    | _ => (icore, [])
    };
  let (clead, ccore, _) = split_outer_secondary(code);
  switch (ccore) {
  | [Base.Splice(_)] => None /* idempotent: already spliced */
  | _ =>
    let inner' = ilead @ clead @ [Piece.mk_splice(ccore)] @ typed @ itrail;
    Some(
      lead
      @ [
        Base.Tile({
          ...t,
          children: [inner'],
        }),
      ]
      @ trail,
    );
  };
};

let as_list_lit = (p: Base.piece): option((Base.tile, Base.segment)) =>
  switch (p) {
  | Tile({children: [inner], _} as t) when Tile.label(t) == ["[", "]"] =>
    Some((t, inner))
  | _ => None
  };

/* `lo=(0)` -> `lo=(<splice 0>)`, and `refs=[(1), (2)]` -> each element
 * spliced. Returns None when the field is not marked, or is already
 * spliced. */
let wrap_marked_field = (field: Base.segment): option(Base.segment) => {
  open OptUtil.Syntax;
  let* (label_prefix, value) = split_at_label_sep(field);
  switch (wrap_parens(value)) {
  | Some(value') => Some(label_prefix @ value')
  | None =>
    let (lead, core, trail) = split_outer_secondary(value);
    let* (t, inner) =
      switch (core) {
      | [p] => as_list_lit(p)
      | _ => None
      };
    let wrapped = ref(false);
    let inner' =
      map_comma_groups(
        el =>
          switch (wrap_parens(el)) {
          | Some(el') =>
            wrapped := true;
            el';
          | None => el
          },
        inner,
      );
    wrapped^
      ? Some(
          label_prefix
          @ lead
          @ [
            Base.Tile({
              ...t,
              children: [inner'],
            }),
          ]
          @ trail,
        )
      : None;
  };
};

/* `Live((0))` -> `Live((<splice 0>))`: a constructor's parenthesized
 * arguments, each spliced as a marked field's value is, for a Model like
 * `+ Frozen(Int, SpliceRef) + Live(SpliceRef)`. None when none is. */
let wrap_ctor_args = (arg: Base.segment): option(Base.segment) => {
  let (lead, core, trail) = split_outer_secondary(arg);
  let is_ctor = (c: string) =>
    String.length(c) > 0
    && Char.uppercase_ascii(c.[0]) == c.[0]
    && Char.lowercase_ascii(c.[0]) != c.[0];
  switch (core) {
  | [Base.Tile(c_t) as ctor, Base.Tile({children: [inner], _} as ap)]
      when
        Tile.arity(c_t) == 1
        && is_ctor(Tile.token(c_t, 0))
        && Tile.label(ap) == ["(", ")"] =>
    let wrapped = ref(false);
    let inner' =
      map_comma_groups(
        el =>
          switch (wrap_parens(el)) {
          | Some(el') =>
            wrapped := true;
            el';
          | None => el
          },
        inner,
      );
    wrapped^
      ? Some(
          lead
          @ [
            ctor,
            Base.Tile({
              ...ap,
              children: [inner'],
            }),
          ]
          @ trail,
        )
      : None;
  | _ => None
  };
};

/* Rewrite the model tuple's marked fields. [seg] is the whole
 * invocation: the `^name` tile followed by the application's
 * argument tile. Returns None when nothing was marked, so an
 * unmarked livelit installs no syntax override at all. */
/* Under Modules II a livelit's definition is analyzed against the
   `Livelit` signature at a coercion site, so its elaboration ascribes the
   module to the signature -- Asc(Module, Sig), under the definition's
   type and value parameters and helper bindings -- and evaluated, that
   seals the module to the signature's members: init, update, view and
   expand. The members the projector reads besides them (shape,
   params_from_model, init_from_params) are then gone. To read those,
   evaluate the definition with that ascription removed. */
let rec unsealed = (d: TermBase.Exp.t): TermBase.Exp.t => {
  let re = (term: TermBase.Exp.term): TermBase.Exp.t => {
    ...d,
    term,
  };
  switch (d.term) {
  | Asc({term: Module(_), _} as m, {term: Sig(_), _}) => m
  | Ap(dir, f, args) => re(Ap(dir, unsealed(f), args))
  | TypAp(f, ty) => re(TypAp(unsealed(f), ty))
  | TypFun(tp, body, name) => re(TypFun(tp, unsealed(body), name))
  | Fun(p, body, closure, name) =>
    re(Fun(p, unsealed(body), closure, name))
  | Let(p, def, body) => re(Let(p, def, unsealed(body)))
  | TyAlias(tp, t, body) => re(TyAlias(tp, t, unsealed(body)))
  | Parens(inner) => re(Parens(unsealed(inner)))
  | _ => d
  };
};

/* A livelit's `shape` member computed from its parameters -- not a
   literal, so UserLivelit.shape_of cannot read it statically, and not a
   function of the model (M.model_shape) -- by evaluating the use's applied
   definition. ^choice counts the rows its buttons take this way. None
   when the member is absent, a function, or not a shape once evaluated. */
let evaluated_shape = (def_elab: TermBase.Exp.t): option(ProjectorShape.t) =>
  switch (MvuShape.safe_evaluate_open(unsealed(def_elab))) {
  | Error(_) => None
  | Ok(record) =>
    switch (MvuShape.record_field_open(record, "shape")) {
    | Some(f) =>
      switch (MvuShape.strip_wrappers(f).term) {
      | Fun(_)
      | FixF(_) => None
      | _ => UserLivelit.shape_of(MvuShape.close_value(f))
      }
    | None => None
    }
  };

let splice_marked_fields = (seg: Base.segment): option(Base.segment) => {
  let wrapped = ref(0);
  let wrap = (field: Base.segment) =>
    switch (wrap_marked_field(field)) {
    | Some(field') =>
      incr(wrapped);
      field';
    | None => field
    };
  /* `^name((a=1, b=(2)))` puts the tuple's own parens inside the
   * application's, so descend one layer when there is one. */
  let rewrite_arg = (arg: Base.segment): Base.segment =>
    switch (wrap_ctor_args(arg)) {
    | Some(arg') =>
      incr(wrapped);
      arg';
    | None =>
      switch (arg) {
      | [p] =>
        switch (as_parens(p)) {
        | Some((t, inner)) => [
            Base.Tile({
              ...t,
              children: [map_comma_groups(wrap, inner)],
            }),
          ]
        | None => map_comma_groups(wrap, arg)
        }
      | _ => map_comma_groups(wrap, arg)
      }
    };
  let seg' =
    List.map(
      (p: Base.piece) =>
        switch (p) {
        | Tile({children: [arg], _} as t)
            when
              Tile.label(t) == ["(", ")"] && Option.is_none(as_parens(p)) =>
          Base.Tile({
            ...t,
            children: [rewrite_arg(arg)],
          })
        | _ => p
        },
      seg,
    );
  wrapped^ > 0 ? Some(seg') : None;
};

/* (^report(51)) how many times a livelit's shape function was evaluated,
   for the check's "view: projectors' views" mark */
let shapes_evaluated = ref(0);
/* (^report(51)) how many times a use's livelit was applied to its type
   and arguments anew, not found in lookup_use's memo */
let applied_anew = ref(0);
/* (^report(51)) the shape cache's checks: its definitions compared, and
   its model values compared that were not the very same value */
let shape_def_ms = ref(0.);
let shape_value_ms = ref(0.);
let shape_values_walked = ref(0);

/* (^ticket(994)) how a livelit's subscription messages enter (see
   ensure_subs): set by a link, ?ticks=commit or ?ticks=transient (DeepLink) */
let tick_gesture: ref(HazelDOM.gesture) = ref(HazelDOM.Transient);

/* (^ticket(1018)) livelits subscribed, ever, and the subscription messages
   delivered to them, ever: WorkerClient holds the page's first request until
   a subscribed livelit's first message, its first frame */
let subscribed = ref(0);
let delivered = ref(0);

/* (^ticket(994)) a use whose state is aside: its shape from the stored
   state, not from the placeholder in the text (set inside M, where the
   store is) */
let aside_shape_hook:
  ref((TermBase.Exp.t, TermBase.Exp.t) => option(option(ProjectorShape.t))) =
  ref((_, _) => None);

module M: Projector = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type model = unit;
  [@deriving (show({with_path: false}), sexp, yojson)]
  type action = unit;

  /* The statics at the projector's id describe the Projector node itself,
     and a slide's ^^livelit(...) invoke adds a Parens layer — look through
     both to find the application. */
  let rec strip_wrappers = (term: TermBase.Exp.term): TermBase.Exp.term =>
    switch (term) {
    | Parens({term, _})
    /* A use showing its syntax holds it as one splice (show_syntax). */
    | Splice({term, _})
    | Projector(_, {term, _}) => strip_wrappers(term)
    | term => term
    };

  /* A use's livelit name, its type argument and parameters if it is a
     direct use with them (`^a(args)(model)`, `^a@<T>(args)(model)`), and
     its model. */
  let get_use = (info: info) =>
    switch (info.statics) {
    | Some(InfoExp({user_term, elab_term, _})) =>
      /* The name is the head's key: `^f` is "f", a module member
         `Lib.^f` is "Lib.f" (UserLivelit.head_key). */
      switch (strip_wrappers(user_term.term)) {
      | Ap(_dir, head, model) when UserLivelit.head_key(head) != None =>
        Some((Option.get(UserLivelit.head_key(head)), None, None, model))
      | Ap(_dir, fn, model) =>
        let fn = {
          ...fn,
          term: strip_wrappers(fn.term),
        };
        switch (UserLivelit.ap_head(fn), fn.term) {
        | (Some((key, ty)), Ap(_, _, args)) =>
          /* the arguments as statics elaborated them, when the use's
             elaboration has `^a(args)` (it is the use's runtime): a
             constructor written in them then compares equal to the same
             one in the model, as it does through an abbreviation */
          let args =
            Option.value(
              ~default=args,
              Option.bind(
                Exp.find_by_id(Exp.rep_id(fn), elab_term),
                UserLivelit.ap_arg,
              ),
            );
          Some((key, ty, Some(args), model));
        | _ => None
        };
      | _ => None
      }
    | _ => None
    };

  /* The livelit a use is of: the one its name finds, applied to the use's
     parameters when it gives them. The arguments are the use's own terms;
     they are closed, as statics requires, so they mean here what they
     mean there. */
  /* (^report(51)) the livelits applied to uses' arguments, by the
     livelit's name: a use with arguments gets the very livelit it got
     last time while its livelit, type and arguments are the same, where
     each lookup applied it anew, and one with a type argument, like
     `Drawing.^choice@<Hair>(..)`, had its whole definition instantiated
     anew. The caches keyed on a definition (a shape's, a view's) then
     find it by identity, not by a walk of two equal copies. The arguments
     are a use's own few terms. */
  let applied:
    Hashtbl.t(
      string,
      list(
        (
          LivelitCtx.raw_livelit,
          option(Typ.t),
          TermBase.Exp.t,
          option(LivelitCtx.raw_livelit),
        ),
      ),
    ) =
    Hashtbl.create(16);
  let apply_use =
      (ctx: Ctx.t, ll: LivelitCtx.raw_livelit, llname: string, ty, args) => {
    /* `^a@<T>(args)`: ^a at T, then applied; at run time the same,
       reached through ^a's own runtime reference (instantiate drops
       it) */
    let head =
      switch (ty) {
      | Some(ty) =>
        (TypAp(UserLivelit.runtime_ref(ll), ty): TermBase.Exp.term)
        |> Exp.fresh
      | None => UserLivelit.runtime_ref(ll)
      };
    Option.bind(
      UserLivelit.at_type(
        ~name=llname,
        ~id=ll.id,
        ~ty=Option.map(Typ.normalize(ctx), ty),
        ll,
      ),
      ll =>
      UserLivelit.apply_args(
        ~name=llname,
        ~id=ll.id,
        ~args,
        ~runtime=IdTagged.FreshGrammar.Exp.ap(Operators.Forward, head, args),
        ll,
      )
    );
  };
  let lookup_use = (ctx: Ctx.t, llname: string, ty, args) =>
    switch (Ctx.lookup_livelit(ctx, llname), args) {
    | (Some(ll), None) => Some(ll)
    | (Some(ll), Some(args)) =>
      let ty_n = Option.map(Typ.normalize(ctx), ty);
      let same_head = ((ll', ty', _, _)) =>
        ll' === ll && Option.equal(Typ.fast_equal, ty', ty_n);
      let seen =
        Option.value(~default=[], Hashtbl.find_opt(applied, llname));
      /* the use's very arguments first, a pointer each; then equal ones,
         as after an edit remakes the terms. A document can use one
         livelit many times (the Witch: ^slider 29 times, ^choice 18), so
         the list keeps up to 64 and drops only its oldest; at 16, and
         emptied when full, build 32 applied 38 to 43 of the Witch's 53
         anew at each pass. */
      let hit =
        switch (
          List.find_opt(
            ((_, _, args', _) as e) => args' === args && same_head(e),
            seen,
          )
        ) {
        | Some(e) => Some(e)
        | None =>
          List.find_opt(
            ((_, _, args', _) as e) =>
              same_head(e) && Exp.fast_equal_with_lexemes(args', args),
            seen,
          )
        };
      switch (hit) {
      | Some((_, _, args', found)) when args' === args => found
      | Some((_, _, _, found) as e) =>
        /* found by a walk: the new arguments stand for the old, at the
           front, so the next look finds them by pointer */
        Hashtbl.replace(
          applied,
          llname,
          [(ll, ty_n, args, found), ...List.filter(e' => e' !== e, seen)],
        );
        found;
      | None =>
        incr(applied_anew);
        let found = apply_use(ctx, ll, llname, ty, args);
        Hashtbl.replace(
          applied,
          llname,
          [
            (ll, ty_n, args, found),
            ...List.filteri((i, _) => i < 63, seen),
          ],
        );
        found;
      };
    | (None, _) => None
    };

  let init = (any: Language.Any.t, seg: Base.segment) => {
    /* A use, `^f(model)` or `Lib.^f(model)`, or a direct use with
       parameters, `^a(args)(model)`, possibly parenthesized. */
    let rec is_use = (e: Exp.t) =>
      switch (e.term) {
      | Parens(e) => is_use(e)
      | Ap(_, head, _) =>
        UserLivelit.head_key(head) != None
        || UserLivelit.ap_head_key(head) != None
      | _ => false
      };
    switch (any) {
    | Exp(e) when is_use(e) =>
      Some(((), splice_marked_fields(seg) |> Option.map(s => Syntax(s))))
    | _ => None
    };
  };

  /* Shape analogue of last_good_view: if statics info or the livelit
     entry is transiently unavailable (mid-commit), falling back to the
     default inline shape would collapse a Block-sized placeholder and
     jump the layout. Reuse the last known shape instead. */
  let last_good_shape: Hashtbl.t(Id.t, ProjectorCore.Shape.t) =
    Hashtbl.create(16);

  /* Widen the author's declared shape by what its splices actually hold.
     The author sizes the widget for its controls; the client decides how
     much code is in a splice, and only the editor knows that. Getting
     this wrong is not cosmetic: `.livelit > *:not(svg)` sets overflow
     hidden, so an undersized box does not overlap, it CLIPS -- content
     becomes invisible and unclickable while keyboard navigation still
     enters it, leaving an invisible caret. Over-reserving only wastes
     space, so err that way.

     BOTH axes. Columns for a long expression, and rows for one that
     spans lines: press Enter inside a splice and its content needs a
     second row, which an Inline shape does not have. That clipped the
     whole widget -- slider included -- into a sliver you could no longer
     edit.

     Promoting Inline to Block does move the surrounding text down, which
     is why this was left out at first. That was the wrong call: reflowing
     is a visible, recoverable consequence of what you typed, and clipping
     the widget out of existence is neither. */
  /* A use showing its own syntax holds it as one splice (show_syntax, the
     `_syntax` invoke suffix); its model's splices are inside that one. */
  let syntax_splice = (syntax: Base.segment): option(Base.splice) =>
    switch (syntax) {
    | [Splice(s)] => Some(s)
    | _ => None
    };

  /* The rows the syntax pane takes below the GUI: one per line of the
     syntax, at least as wide as its longest line. */
  let with_syntax_pane =
      (size: Util.Point.t, shape: ProjectorCore.Shape.t)
      : ProjectorCore.Shape.t => {
    let rows = size.row + 1;
    {
      /* Seven columns past the longest line: the box's padding and border
         take about one (sized to the line alone, the pane scrolled and the
         scroll bar hid the model), and the panel labels at the right edge
         take about four, which would otherwise sit on the code. */
      horizontal: max(shape.horizontal, size.col + 7),
      vertical:
        switch (shape.vertical) {
        /* An inline use hangs its pane below its row, as a Tab: the rest
           of the row stays on it, so two uses on one line keep their
           alignment with an eye open. As a Block, everything after the
           use on its line dropped to the pane's last row. */
        | Inline => Tab(rows)
        | Block(n) => Block(n + rows)
        | Tab(n) => Tab(n + rows)
        },
    };
  };

  /* (^ticket(1074)) the splice pieces inside a ForeignRef's value: in a use's text the ref carries its first
     value, ForeignRef(id, (board = 0., ...)), whose parenthesized groups are Splice pieces though no code of the
     program's is edited there. The GUI is not widened for them (Pinball's block was 333 columns wide, its
     table out of sight to the right). */
  let foreign_value_splices = (model: TermBase.Exp.t): list(Id.t) => {
    let found = ref([]);
    let collect = (e: TermBase.Exp.t) =>
      ignore(
        TermBase.Exp.map_term(
          ~f_exp=
            (continue, x: TermBase.Exp.t) => {
              switch (x.term) {
              | Splice(_) => found := [Exp.rep_id(x), ...found^]
              | _ => ()
              };
              continue(x);
            },
          e,
        ),
      );
    ignore(
      TermBase.Exp.map_term(
        ~f_exp=
          (continue, x: TermBase.Exp.t) =>
            switch (x.term) {
            | Ap(_, {term: Constructor("ForeignRef", _), _}, arg) =>
              collect(arg);
              x;
            | _ => continue(x)
            },
        model,
      ),
    );
    found^;
  };

  let widen_for_splices =
      (
        ~skip: list(Id.t)=[],
        syntax: Base.segment,
        splice_size: View.splice_size,
        shape: ProjectorCore.Shape.t,
      ) => {
    let (extra_cols, extra_rows) =
      List.fold_left(
        ((cols, rows), s: Base.splice) => {
          let size: Util.Point.t = splice_size(s.id);
          /* segment_bbox reports `row` as the greatest row INDEX, not a
             count: single-line content is 0, two lines is 1. So the
             value already IS the number of rows beyond the first. */
          (cols + size.col, max(rows, size.row));
        },
        (0, 0),
        List.filter(
          (s: Base.splice) => !List.mem(s.id, skip),
          Segment.direct_splices(syntax),
        ),
      );
    let vertical: ProjectorCore.Shape.vertical =
      extra_rows <= 0
        ? shape.vertical
        : (
          switch (shape.vertical) {
          | Inline => Block(extra_rows)
          | Block(n) => Block(n + extra_rows)
          | Tab(n) => Tab(n + extra_rows)
          }
        );
    extra_cols == 0 && extra_rows <= 0
      ? shape
      : {
        horizontal: shape.horizontal + extra_cols,
        vertical,
      };
  };

  /* A livelit may make its footprint a function of its model --
     `let shape = fun m : Model -> ...` -- when its layout depends on it,
     as a row of splices that grows does. Evaluated with the use's latest
     model sample, and cached per projector on that sample. None for a
     constant shape (read statically: UserLivelit.shape_of), and before any
     sample exists; the static shape stands in then. */
  /* (^report(51)) kept by the definition and the model's value, not the
     sample's number: each run of the worker numbers its samples anew, so
     at each answer every livelit's shape function was evaluated again for
     the same model, and a number seen before could hold another value (the projectors' shapes 3 to 29 ms at an answer on
     the Witch, run 42775688527) */
  /* (^report(51)) and whether the shape read the model at all: only a
     `shape` that is a function of it does. One that does not is kept by
     its definition alone, as a model's value can be large (one Witch
     livelit's took 8 to 13 ms to compare, at each frame of a drag on build
     33); and a value walked and found equal stands for the old, so the
     next look finds it by pointer */
  let shape_samples:
    Hashtbl.t(
      Id.t,
      (TermBase.Exp.t, TermBase.Exp.t, option(ProjectorShape.t), bool),
    ) =
    Hashtbl.create(16);
  let rec model_shape =
          (info: info, def_elab: TermBase.Exp.t, model: TermBase.Exp.t)
          : option(ProjectorShape.t) =>
    switch (aside_shape_hook^(def_elab, model)) {
    | Some(shape) => shape
    | None => model_shape_of_sample(info, def_elab, model)
    }
  and model_shape_of_sample =
      (info: info, def_elab: TermBase.Exp.t, model: TermBase.Exp.t)
      : option(ProjectorShape.t) => {
    let latest =
      switch (info.dynamics_at(Exp.rep_id(model))) {
      | None => None
      | Some(samples) =>
        List.fold_left(
          (acc, s: Sample.t) =>
            switch (acc) {
            | Some(best: Sample.t) when best.seq >= s.seq => acc
            | _ => Some(s)
            },
          None,
          samples,
        )
      };
    switch (latest) {
    | None => None
    | Some(s) =>
      let same_def = d => {
        let t = Util.BenchMarks.now();
        let r = d === def_elab || Exp.fast_equal(d, def_elab);
        shape_def_ms := shape_def_ms^ +. (Util.BenchMarks.now() -. t);
        r;
      };
      let same_value = v =>
        v === s.value
        || {
          incr(shape_values_walked);
          let t = Util.BenchMarks.now();
          let r = Exp.fast_equal(v, s.value);
          shape_value_ms := shape_value_ms^ +. (Util.BenchMarks.now() -. t);
          r;
        };
      switch (Hashtbl.find_opt(shape_samples, info.id)) {
      | Some((d, _, shape, false)) when same_def(d) => shape
      | Some((d, v, shape, true)) when same_def(d) && same_value(v) =>
        if (v !== s.value) {
          Hashtbl.replace(
            shape_samples,
            info.id,
            (def_elab, s.value, shape, true),
          );
        };
        shape;
      | _ =>
        incr(shapes_evaluated);
        let (shape, by_model) =
          switch (MvuShape.safe_evaluate_open(unsealed(def_elab))) {
          | Error(_) => (None, false)
          | Ok(record) =>
            switch (MvuShape.record_field_open(record, "shape")) {
            | Some(f) =>
              switch (MvuShape.strip_wrappers(f).term) {
              | Fun(_)
              | FixF(_) =>
                switch (
                  MvuShape.safe_evaluate(
                    IdTagged.FreshGrammar.Exp.ap(
                      Forward,
                      f,
                      MvuShape.close_value(s.value),
                    ),
                  )
                ) {
                | Ok(v) => (UserLivelit.shape_of(v), true)
                | Error(_) => (None, true)
                }
              | _ => (None, false)
              }
            | None => (None, false)
            }
          };
        Hashtbl.replace(
          shape_samples,
          info.id,
          (def_elab, s.value, shape, by_model),
        );
        shape;
      };
    };
  };

  /* Whether the use's livelit defines both params members, so the pane
     has a params line (params_panel, below). */
  let has_params_panel = (info: ProjectorBase.info): bool =>
    switch (get_use(info), info.statics) {
    | (Some((llname, ty, args, _)), Some(InfoExp(exp))) =>
      switch (lookup_use(exp.ctx, llname, ty, args)) {
      | Some({user_def: Some(def_elab), _}) =>
        switch (MvuShape.safe_evaluate_open(unsealed(def_elab))) {
        | Ok(record) =>
          Option.is_some(
            MvuShape.record_field_open(record, "params_from_model"),
          )
          && Option.is_some(
               MvuShape.record_field_open(record, "init_from_params"),
             )
        | Error(_) => false
        }
      | _ => false
      }
    | _ => false
    };

  /* A livelit may also compute a constant footprint from its parameters,
     which UserLivelit.shape_of cannot read as a literal: ^choice counts
     the rows its buttons take, `let shape = Block(36, rows(cases))`. The
     use's applied definition is evaluated for it, with no model sample
     needed, and cached per projector until the definition changes. Only
     tried when the static reading gave the default, so a literal shape
     costs nothing. */
  let computed_shapes:
    Hashtbl.t(Id.t, (TermBase.Exp.t, option(ProjectorShape.t))) =
    Hashtbl.create(16);
  let computed_shape =
      (info: info, def_elab: TermBase.Exp.t): option(ProjectorShape.t) =>
    switch (Hashtbl.find_opt(computed_shapes, info.id)) {
    | Some((d, shape)) when Exp.fast_equal(d, def_elab) => shape
    | _ =>
      let shape = evaluated_shape(def_elab);
      Hashtbl.replace(computed_shapes, info.id, (def_elab, shape));
      shape;
    };

  /* The GUI's own footprint: the definition's shape, widened for its
     splices, before any syntax pane is added. */
  let gui_shape = (info, splice_size): ProjectorCore.Shape.t => {
    let looked_up =
      switch (get_use(info), info.statics) {
      | (Some((llname, ty, args, model)), Some(InfoExp(exp))) =>
        switch (lookup_use(exp.ctx, llname, ty, args)) {
        | Some(ll) =>
          let dynamic =
            switch (ll.user_def) {
            | Some(def_elab) =>
              switch (model_shape(info, def_elab, model)) {
              | Some(shape) => Some(shape)
              | None when ll.shape == UserLivelit.default_shape =>
                computed_shape(info, def_elab)
              | None => None
              }
            | None => None
            };
          Some(Option.value(dynamic, ~default=ll.shape));
        | None => None
        }
      | _ => None
      };
    let shape =
      switch (looked_up) {
      | Some(shape) =>
        Hashtbl.replace(last_good_shape, info.id, shape);
        shape;
      | None =>
        switch (Hashtbl.find_opt(last_good_shape, info.id)) {
        | Some(shape) => shape
        | None => ProjectorCore.Shape.inline(32)
        }
      };
    let skip =
      switch (get_use(info)) {
      | Some((_, _, _, model)) => foreign_value_splices(model)
      | None => []
      };
    switch (syntax_splice(info.syntax)) {
    | None => widen_for_splices(~skip, info.syntax, splice_size, shape)
    /* Widened for the model's splices as before, which are inside the
       syntax splice. */
    | Some(s) => widen_for_splices(~skip, s.content, splice_size, shape)
    };
  };

  let params_min_cols = 37; /* + with_syntax_pane's 7: 44 */
  let head_min_cols = 17; /* `^slider(1, 12)` and the line's label */

  /* Columns at the livelit's left for its syntax toggle (the eye, or the
     Colors slide's other looks), inside the livelit rather than hanging in
     the margin to its left, where it covered the code there: the `=` of
     `let x = ^^livelit(...)`, or a tuple's `(`. proj-livelit.css puts the
     toggle in them and moves the GUI right by as much. */
  let toggle_cols = 2;

  let placeholder = (_model, info, splice_size) => {
    let shape = gui_shape(info, splice_size);
    let shape = {
      ...shape,
      horizontal: shape.horizontal + toggle_cols,
    };
    switch (syntax_splice(info.syntax)) {
    | None => shape
    /* Given the pane's rows, and one more for a params line. */
    | Some(s) =>
      let size: Util.Point.t = splice_size(s.id);
      /* The params line is an input whose text is only known once the
         view evaluates params_from_model; 44 columns hold a few labelled
         fields (Kids' Choice's face: `(smile=85, brow=92, sickness=0)`)
         and the panel's label, and a longer one scrolls in its input. */
      let size =
        has_params_panel(info)
          ? Util.Point.{
              row: size.row + 1,
              col: max(size.col, params_min_cols),
            }
          : size;
      /* and one more row for the head line, `^name(args)`, which every
         user livelit has (use_head_panel) */
      let size =
        Util.Point.{
          row: size.row + 1,
          col: max(size.col, head_min_cols),
        };
      with_syntax_pane(size, shape);
    };
  };

  let replace_model_term =
      (updated_model_term: TermBase.Exp.t, start_term: TermBase.Any.t)
      : TermBase.Any.t => {
    /* The model is the argument of the outermost application, under any
       parens and, while the use shows its syntax, its splice. For a
       direct use with parameters, `^a(args)(model)`, that outer
       application is the one holding the model. */
    let rec replace = (e: TermBase.Exp.t): option(TermBase.Exp.t) =>
      switch (e.term) {
      | Ap(dir, name, _model) =>
        Some({
          ...e,
          term: Ap(dir, name, updated_model_term),
        })
      | Parens(inner) =>
        Option.map(
          inner =>
            {
              ...e,
              term: (Parens(inner): TermBase.Exp.term),
            },
          replace(inner),
        )
      | Splice(inner) =>
        Option.map(
          inner =>
            {
              ...e,
              term: (Splice(inner): TermBase.Exp.term),
            },
          replace(inner),
        )
      | _ => None
      };
    switch (start_term) {
    | Exp(e) =>
      switch (replace(e)) {
      | Some(e) => Exp(e)
      | None =>
        print_endline("Warning - LivelitProj.replace_model_term: not an Ap");
        start_term;
      }
    | _ =>
      print_endline("Warning - LivelitProj.replace_model_term: not an Ap");
      start_term;
    };
  };
  let splice_rows = (_, _, _) => Id.Map.empty;
  let update = (_model, _info, action) =>
    switch (action) {
    | _ => print_endline("Warning - LivelitProj.update: No action")
    };

  /* Absent when the projector isn't drawn at the code site (docked to the
     sidebar, or culled from the viewport) */
  /* Focus the container — but never steal focus from a control INSIDE
     the livelit: its own GUI (a text input keeps focus across the click),
     or the pane under it while its syntax shows, whose params line commits
     on every keystroke and would otherwise lose focus after the first. */
  let focus_pointer = (id: Id.t) =>
    switch (JsUtil.get_elem_by_id_opt(Id.cls(id))) {
    | None => ()
    | Some(el) =>
      /* the whole livelit: the GUI and, while its syntax shows, the pane */
      let root: Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element) =
        switch (
          Js_of_ocaml.Js.Opt.to_option(
            Js_of_ocaml.Js.Unsafe.meth_call(
              el,
              "closest",
              [|
                Js_of_ocaml.Js.Unsafe.inject(
                  Js_of_ocaml.Js.string(".livelit-with-syntax"),
                ),
              |],
            ),
          )
        ) {
        | Some(r) => r
        | None => el
        };
      let inside =
        switch (
          Js_of_ocaml.Js.Opt.to_option(
            Js_of_ocaml.Dom_html.document##.activeElement,
          )
        ) {
        | Some(active) =>
          Js_of_ocaml.Js.to_bool(
            Js_of_ocaml.Js.Unsafe.meth_call(
              root,
              "contains",
              [|Js_of_ocaml.Js.Unsafe.inject(active)|],
            ),
          )
        | None => false
        };
      if (!inside) {
        el##focus;
      };
    };

  let focusable =
    Focusable.{
      pointer: Some(focus_pointer),
      keyboard: None,
    };

  /* Running a view is TWO steps now. `view` returns a ViewCmd, so the
     evaluator builds the command tree and ViewCmdRunner performs it down to
     the Html. Both of this module's view sites go through here so the two
     steps cannot drift apart. */
  /* Not finished: a view's handlers close over the whole livelit, and
     finishing copied all of it into each, every render. */
  /* A view is evaluated again after each change of its model, mostly
     making the same calls with the same arguments as last time: those
     give what they gave (CallMemo), shared by every view on the page. */
  let view_calls = lazy(CallMemo.create());
  /* (^ticket(694), hazel-jit) With the setting on (Compiled views, on by
     default), a definition's view runs as JS compiled from its Hazel,
     compiled once per definition: the model goes in as JS and the command
     comes back as a Hazel value, for ViewCmdRunner as before. A view
     hazel-jit cannot compile, or whose answer it cannot carry back, runs
     on the interpreter, and the console says why, once for each reason. */
  let jit_warned: Hashtbl.t(string, unit) = Hashtbl.create(4);
  let jit_warn = (why: string) =>
    if (!Hashtbl.mem(jit_warned, why)) {
      Hashtbl.add(jit_warned, why, ());
      Js_of_ocaml.Firebug.console##warn(
        Js_of_ocaml.Js.string(
          "hazel-jit: a livelit's view runs on the interpreter: " ++ why,
        ),
      );
    };
  /* (^ticket(714), ^report(45)'s next step 1) A view's answer, two ways: the
     Hazel Html the app has always drawn, made only when something asks for
     it (Lazy); and, when the view ran compiled, the JS its compiled code
     answered with, which HazelJitDOM draws straight into the virtual DOM,
     never making it Hazel (about a third of the time). */
  type view_answer = {
    html: Lazy.t(result(DHExp.t, string)),
    js: option((Js_of_ocaml.Js.Unsafe.any, HazelJitValue.types)),
  };
  /* view_fn: the definition's view, asked for only when the interpreter
     runs it (evaluating the definition is part of that cost) */
  let eval_view_answer =
      (
        ~def_elab: option(DHExp.t)=?,
        view_fn: unit => result(DHExp.t, string),
        model: DHExp.t,
      )
      : view_answer => {
    let call_memo = Lazy.force(view_calls);
    let interpreted = () =>
      switch (
        switch (view_fn()) {
        | Error(_) as err => err
        | Ok(view_fn) =>
          MvuShape.safe_evaluate_open(
            ~call_memo,
            IdTagged.FreshGrammar.Exp.ap(Forward, view_fn, model),
          )
        }
      ) {
      | Error(_) as err => err
      | Ok(cmd) => ViewCmdRunner.run(~call_memo, cmd)
      };
    let compiled =
      switch (def_elab) {
      | Some(d) when HazelJitValue.enabled^ && HazelJitValue.view_on^ =>
        switch (HazelJitValue.view_of_def(~env=Builtins.env_init, d)) {
        | Error(why) =>
          jit_warn(why);
          HazelJitValue.count(~why, "view on the interpreter");
          None;
        | Ok(v) =>
          switch (HazelJitValue.call_view_why(v, model)) {
          | Ok(js) =>
            HazelJitValue.count("view compiled");
            Some((d, v, js));
          /* (this model could not go into JS: a view drawn before the
             program's run has its splices' code in its model, not their
             values. The next model may go in, so the definition stays
             compiled; only a failure of its own code gives it up) */
          | Error(Model(why)) =>
            jit_warn(why);
            HazelJitValue.count(~why, "view on the interpreter");
            None;
          | Error(Call(why)) =>
            HazelJitValue.give_up(d, why);
            jit_warn(why);
            HazelJitValue.count(~why, "view on the interpreter");
            None;
          }
        }
      | _ => None
      };
    switch (compiled) {
    | Some((d, v, js)) => {
        js: Some((js, v.types)),
        html:
          lazy(
            switch (HazelJitValue.answer_of(v, js)) {
            | Ok(cmd) => ViewCmdRunner.run(~call_memo, cmd)
            | Error(why) =>
              HazelJitValue.give_up(d, why);
              jit_warn(why);
              interpreted();
            }
          ),
      }
    | None => {
        js: None,
        html: Lazy.from_val(interpreted()),
      }
    };
  };
  /* A view's answer drawn: straight from its JS when it has one, and every
     form in it is one HazelJitDOM draws; otherwise its Hazel Html, by
     HazelDOM, as before (and the console says why, once) */
  /* (^ticket(760)) in a probe drawer's stepper over one of its samples (info.stepping), never from JS: that view is
     the stepped sample's, from the interpreter, step by step, not the compiled run's latest answer. (The main stepper,
     StepperView, evaluates by the interpreter's own steps; hazel-jit runs only for livelits' views and events.) */
  let draw_answer =
      (~stepping=false, mvu: HazelDOM.t, a: view_answer)
      : result(Virtual_dom.Vdom.Node.t, string) => {
    let through_hazel = () =>
      switch (Lazy.force(a.html)) {
      | Ok(html) when MvuShape.is_html(html) =>
        Ok(HazelDOM.go(~elide_errors=true, mvu, html))
      | Ok(_) => Error("livelit view did not produce HTML")
      | Error(_) as err => err
      };
    switch (a.js) {
    | Some((js, types))
        when HazelJitValue.enabled^ && HazelJitValue.view_on^ && !stepping =>
      switch (HazelJitDOM.go(mvu, types, js)) {
      | node =>
        HazelJitValue.count("drawn from JS");
        Ok(node);
      | exception (HazelJit.Unsupported(why)) =>
        jit_warn("drawn through Hazel: " ++ why);
        HazelJitValue.count(~why, "drawn through Hazel");
        through_hazel();
      }
    | _ =>
      HazelJitValue.count("drawn through Hazel");
      through_hazel();
    };
  };

  /* Dynamics on: the view fold-in (Statics' Projector case) samples the
     live HTML of a user-defined livelit at this projector's id */
  let dynamics = true;
  let elaborate_syntax = false;
  let error = (_, _): option(ProjectorBase.error) => None;
  let context_actions = (_, _, ~splice as _) => [];

  /* The projector's sample stream carries both the view's HTML and the
     use's own value; the live view is the latest HTML-shaped sample.
     Samples are mid-run values — close_value, not strip_wrappers, so the
     HTML's handlers keep their definitions. */
  let live_html = (info: ProjectorBase.info): option(TermBase.Exp.t) =>
    switch (info.dynamics) {
    | None => None
    | Some({samples, _}) =>
      List.fold_left(
        (acc, s: Sample.t) => {
          let v = MvuShape.close_value(s.value);
          /* The fold-in samples `view(model)`, which is a ViewCmd now, so
             a sample has to be RUN before it can be recognised as Html.
             A sample that is already Html is left alone: the stream also
             carries the use's own value, and running is only meaningful
             for the ones that are commands. */
          let v =
            switch (ViewCmdRunner.run(v)) {
            | Ok(html) => html
            | Error(_) => v
            };
          if (MvuShape.is_html(v)) {
            switch (acc) {
            | Some((best, _)) when best >= s.seq => acc
            | _ => Some((s.seq, v))
            };
          } else {
            acc;
          };
        },
        None,
        samples,
      )
      |> Option.map(snd)
    };

  let record_field = MvuShape.record_field_open;

  /* A splice anywhere in a model term: a field whose value the run gives */
  let has_splice = (model: TermBase.Exp.t): bool => {
    let found = ref(false);
    let _ =
      TermBase.Exp.map_term(
        ~f_exp=
          (continue, e: TermBase.Exp.t) =>
            switch (e.term) {
            | Splice(_) =>
              found := true;
              e;
            | _ => continue(e)
            },
        model,
      );
    found^;
  };

  /* The latest sampled value at some id (e.g. the model argument) */
  let latest_value = (samples: list(Sample.t)): option(TermBase.Exp.t) =>
    List.fold_left(
      (acc, s: Sample.t) =>
        switch (acc) {
        | Some((best, _)) when best >= s.seq => acc
        | _ => Some((s.seq, s.value))
        },
      None,
      samples,
    )
    |> Option.map(((_, v)) => MvuShape.close_value(v));

  /* An action from a handler. With the model's live value in hand, commit
     the TRANSITION — ^name.update(model, action) — as the new argument:
     the main evaluation normalizes it, so the last interaction stays in the
     program where update's probes (and the stepper) can see it, and the
     next commit collapses it to its value again. Without a sampled model
     value (dynamics off), fall back to evaluating update here, at event
     time, in the builtin environment, and committing the result. */
  /* Optimistic rendering for discrete actions. The authoritative
     pipeline (SetSyntax -> statics -> worker eval -> fresh sample) takes
     on the order of a second; the next model and its view are computable
     at event time in milliseconds, since update/view evaluate in the
     builtin env. Each action commits to the syntax immediately (every
     discrete action is its own history step) while the widget renders
     the optimistic view NOW, with handlers bound to the optimistic model
     so rapid successive actions chain correctly. The entry yields to the
     authoritative sample when the sample's content converges with it —
     guaranteed while definitions are closed, because both sides evaluate
     the same view on the same model — and is dropped whenever the syntax
     model stops matching what we committed (external edit, undo). An
     update result that cannot be checkpointed skips the commit entirely
     and lives only here (see opt_ephemeral below). */
  type optimistic_entry = {
    opt_model: TermBase.Exp.t, /* the newest local model, already a value */
    /* view(opt_model), evaluated at event time: drawn from its JS when it
       ran compiled, its Hazel Html made only to compare with a sample
       (^ticket(714)) */
    opt_view: view_answer,
    /* Squished prints of every syntax state that is legitimately "ours"
       while commits are in flight: the pre-burst base, then each commit,
       oldest first. During a rapid burst the syntax lags the local model
       by several commits, so renders may see ANY of these. Printed text
       is the identity: the syntax literally came from printing the
       committed terms, and structural comparison trips over
       print/reparse asymmetries (LivelitName vs Var, evaluated negative
       atoms vs unary minus). */
    opt_outstanding: list(string),
    /* Highest outstanding index observed in the syntax; a later render
       matching an EARLIER index means the syntax rewound (undo), which
       drops the entry. */
    mutable opt_matched: int,
    /* Transient (gesture) updates or an uncommittable model have changed
       the model since the last commit; the next committing event must
       flush even if its own update is a no-op. */
    opt_dirty: bool,
    /* The model is not checkpointable, so it never committed: this entry
       is the state's only home. Never yield it to sample convergence
       (samples keep coming from the unchanged stale syntax); undo and
       external edits still drop it — inherent, nothing to restore from. */
    opt_ephemeral: bool,
  };
  let optimistic: Hashtbl.t(Id.t, optimistic_entry) = Hashtbl.create(16);

  /* One console warning per projector id: an unserializable model is a
     standing property of the definition, not per-event news. */
  let warned_ephemeral: Hashtbl.t(Id.t, unit) = Hashtbl.create(4);
  let warn_ephemeral = (~id: Id.t, ~ll_name: string) =>
    if (!Hashtbl.mem(warned_ephemeral, id)) {
      Hashtbl.add(warned_ephemeral, id, ());
      Js_of_ocaml.Firebug.console##warn(
        Js_of_ocaml.Js.string(
          "livelit ^"
          ++ ll_name
          ++ ": model is not serializable; state will not persist to the program text",
        ),
      );
    };

  let squish = str =>
    String.to_seq(str)
    |> Seq.filter(c => c != ' ' && c != '\n' && c != '\t')
    |> String.of_seq;

  let event_inject =
      (
        ~stepping: bool,
        ~id: Id.t,
        ~print_term: TermBase.Exp.t => string,
        ~ll_name: string,
        ~def_elab: TermBase.Exp.t,
        ~model: TermBase.Exp.t,
        ~model_value: option(TermBase.Exp.t),
        ~commit_model:
           (~effects: list(SpliceStore.effect), TermBase.Exp.t) =>
           Ui_effect.t(unit),
        ~repaint: unit => Ui_effect.t(unit),
        gesture: HazelDOM.gesture,
        action: TermBase.Exp.t,
      )
      : Ui_effect.t(unit) => {
    let fail = msg => {
      print_endline("LivelitProj: " ++ msg);
      Ui_effect.Ignore;
    };
    HazelJitRun.answered_for := None;
    let ap = IdTagged.FreshGrammar.Exp.ap;
    /* Base model for this action. The optimistic entry wins over the
       handler's captured model: a rapid successor event fires from a DOM
       still showing the PREVIOUS render, whose handlers close over the
       pre-commit model — composing from there would silently stomp the
       in-flight action. The optimistic table is the newest local truth. */
    let base_value =
      switch (Hashtbl.find_opt(optimistic, id)) {
      | Some(e) => Some(e.opt_model)
      | None => model_value
      };
    let base = Option.value(base_value, ~default=model);
    /* ~committed=None: an ephemeral store — the syntax is not changing
       (uncommittable model), so like a transient event it leaves the
       set of "ours" syntax states alone. */
    /* (^ticket(715)) the definition, evaluated only when something needs it
       on the interpreter: its view (the optimistic render of a view that
       does not run compiled), or its update */
    let definition = lazy(MvuShape.safe_evaluate_open(def_elab));
    let view_fn = () =>
      switch (Lazy.force(definition)) {
      | Error(e) => Error("livelit definition error: " ++ e)
      | Ok(record) =>
        switch (record_field(record, "view")) {
        | None => Error("livelit definition is missing view")
        | Some(f) => Ok(f)
        }
      };
    let store_entry = (new_model, ~committed) => {
      let answer = eval_view_answer(~def_elab, view_fn, new_model);
      Option.is_some(answer.js)
      || (
        switch (Lazy.force(answer.html)) {
        | Ok(html) => MvuShape.is_html(html)
        | Error(_) => false
        }
      )
        ? {
          let prior = Hashtbl.find_opt(optimistic, id);
          /* Transient and ephemeral events change nothing in the syntax,
             so the set of syntax states that count as "ours" is
             unchanged; only committing events append their commit. */
          let outstanding =
            switch (committed, gesture, prior) {
            | (None, _, Some(e))
            | (Some(_), HazelDOM.Transient, Some(e)) => e.opt_outstanding
            | (None, _, None)
            | (Some(_), HazelDOM.Transient, None) => [
                squish(print_term(model)),
              ]
            | (Some(c), HazelDOM.Commit, Some(e)) =>
              e.opt_outstanding @ [squish(print_term(c))]
            | (Some(c), HazelDOM.Commit, None) => [
                squish(print_term(model)),
                squish(print_term(c)),
              ]
            };
          /* cap the ring; a burst outrunning this many in-flight
             commits falls back to the authoritative path */
          let outstanding = {
            let n = List.length(outstanding);
            n > 64
              ? List.filteri((i, _) => i >= n - 64, outstanding)
              : outstanding;
          };
          /* (^ticket(722)) the slide's run, compiled, with this new model
             as its parameter: every livelit's view answer, for each to be
             drawn from (below) before the worker's run comes back. Its own
             failures only leave the samples to draw, as before. */
          /* (^ticket(760)) not in a probe drawer's stepper, which shows its sample's own steps */
          if (!stepping) {
            ignore(HazelJitRun.step(~projector=id, ~model=new_model));
          };
          /* this livelit, and each whose answer from the run changed */
          touch(id);
          if (!stepping) {
            List.iter(touch_key, HazelJitRun.changed^);
          };
          Hashtbl.replace(
            optimistic,
            id,
            {
              opt_model: new_model,
              opt_view: answer,
              opt_outstanding: outstanding,
              opt_matched:
                switch (prior) {
                | Some(e) => e.opt_matched
                | None => 0
                },
              opt_dirty:
                Option.is_none(committed) || gesture == HazelDOM.Transient,
              opt_ephemeral: Option.is_none(committed),
            },
          );
        }
        : (
          if (Hashtbl.mem(optimistic, id)) {
            touch(id);
            Hashtbl.remove(optimistic, id);
          }
        );
    };
    /* Event-time evaluation of the next model (and, best-effort, its
       view for the optimistic entry). `Skip: the update was a no-op, so
       neither commit nor store — without this, the click the browser
       fires after every drag (and any handler returning the model
       unchanged) would pollute history with identity steps. A committing
       no-op still flushes when transient updates left the entry dirty. */
    let next_of = updated =>
      switch (updated) {
      | Error(e) => `Error("update error: " ++ e)
      | Ok((new_model, _)) when commit_decision(new_model) == `Ephemeral =>
        /* The model carries a closure, so it cannot live in the
           syntax tree. Degrade gracefully instead of wedging: keep
           the widget running off the optimistic entry and skip the
           syntax commit. Warned once; undo/external edits drop
           the ephemeral state. */
        warn_ephemeral(~id, ~ll_name);
        store_entry(new_model, ~committed=None);
        `Ephemeral;
      | Ok((new_model, effects)) =>
        /* A splice effect is a change even when the model is not:
           set_splice rewrites the client's code, not the refs. */
        let unchanged =
          effects == []
          && squish(print_term(new_model)) == squish(print_term(base));
        let dirty_prior =
          switch (Hashtbl.find_opt(optimistic, id)) {
          | Some(e) => e.opt_dirty
          | None => false
          };
        if (unchanged && (gesture == HazelDOM.Transient || !dirty_prior)) {
          `Skip;
        } else {
          /* What goes in the syntax is the performed update's VALUE.
             It used to be a redex, ^name.update((value, action)), left
             in the text so probes and the stepper could see the last
             transition; but update returns a command now, so that redex
             would hold a command tree where a model belongs. The cost:
             the transition is no longer visible in the text, and a
             definition that is not closed -- which used to fall back
             to the redex and the program's own run -- now fails at the
             event instead. */
          let committed = new_model;
          store_entry(new_model, ~committed=Some(committed));
          `Ok((committed, effects));
        };
      };
    /* (^ticket(715), ^report(45)'s next step 2) With Compiled views on, the
       update runs compiled too: when it answers Pure(new model), the new
       model comes back as a diff against the model it was given, and the
       definition is not evaluated for it. Anything else runs on the
       interpreter, as before. */
    let compiled_update =
      HazelJitValue.enabled^ && HazelJitValue.update_on^
        ? switch (HazelJitValue.view_of_def(~env=Builtins.env_init, def_elab)) {
          | Error(_) => None
          | Ok(v) =>
            switch (HazelJitValue.call_update(v, base, action)) {
            | Ok(m) =>
              HazelJitValue.count("update compiled");
              Some(m);
            | Error(why) =>
              jit_warn("an update on the interpreter: " ++ why);
              HazelJitValue.count(~why, "update on the interpreter");
              None;
            }
          }
        : None;
    let next_model =
      switch (compiled_update) {
      | Some(new_model) => next_of(Ok((new_model, [])))
      | None =>
        switch (Lazy.force(definition)) {
        | Error(e) => `Error("definition error: " ++ e)
        | Ok(record) =>
          switch (record_field(record, "update")) {
          | None => `Error("definition is missing update")
          | Some(update_fn) =>
            /* Curried, as Figure 3 curries it, and the result is a
               command: `update(m)(a)` describes the transition and
               UpdateCmdRunner performs it. */
            let applied = ap(Forward, ap(Forward, update_fn, base), action);
            next_of(
              switch (MvuShape.safe_evaluate(applied)) {
              | Error(_) as err => err
              | Ok(cmd) => UpdateCmdRunner.run(cmd)
              },
            );
          }
        }
      };
    switch (gesture, next_model) {
    | (_, `Skip) => Ui_effect.Ignore
    | (_, `Ephemeral) =>
      /* Nothing committed; repaint so the optimistic view shows. */
      repaint()
    | (Transient, `Ok(_)) =>
      /* Live preview only: the optimistic entry above is the whole
         effect; a quiet non-historic action makes the frame repaint. */
      repaint()
    | (Transient, `Error(e)) => fail(e)
    | (Commit, `Ok(committed, effects)) =>
      /* (^report(50)'s next step 2) When the slide's compiled run has
         answered this event, every livelit can be drawn from its answers
         now, as a drag's input is (cut A): so the page draws first, and
         the edit that writes the model into the program, with its
         statics, syntax and whole-slide view (123 ms before the paint on
         the Witch, build 8), is made after the browser has painted. */
      switch (AppBridge.livelit_repaint^, HazelJitRun.answered_for^) {
      | (Some(_), Some(p)) when p == Id.to_string(id) =>
        Ui_effect.Many([
          repaint(),
          after_paint(commit_model(~effects, committed)),
        ])
      | _ => commit_model(~effects, committed)
      }
    | (Commit, `Error(e)) => fail(e)
    };
  };

  /* User-defined livelit: render the view, a Hazel HTML value, via
     HazelDOM. Preferred source is the live sample the view fold-in recorded
     during the main evaluation; without one (dynamics off, or not yet
     evaluated) the captured definition is evaluated here instead, which
     requires it to be closed. Actions run through update and commit to the
     syntax, so each use's model lives in its own Ap argument, like builtin
     livelits. */
  /* Last successfully rendered view per projector instance. After a
     commit, until the main evaluation delivers a fresh sample, the
     render-time fallback has only the surface model, whose splices are
     their code rather than refs (eval_splice needs a ref), so the view
     would flash an error. Instead, show the last
     good render, dimmed and inert (its handlers close over the stale
     model, so letting clicks through could silently drop the in-flight
     edit). Display-only cache; entries overwrite on every successful
     render. */
  let last_good_view: Hashtbl.t(Id.t, Node.t) = Hashtbl.create(16);

  /* Each use's last evaluated view: its definition, the model value it was
     drawn from, and the Html. A view is a function of those two -- a
     splice's value rides in the model as SpliceRef(id, value), so a changed
     splice is a changed model -- and every redraw evaluated every use's
     view: on a Kids' Choice slider release, the views of all its sliders,
     toggles and the face, for one changed model, 57% of the release. The
     definition is compared by identity first (it is the same object while
     its item's statics are reused), then structurally; the model
     structurally. */
  /* (^ticket(714)) the answer kept, both ways: its JS, and its Hazel Html
     once made. One that failed is not kept. */
  let view_memo:
    Hashtbl.t(Id.t, (TermBase.Exp.t, TermBase.Exp.t, view_answer)) =
    Hashtbl.create(16);
  let memo_view =
      (
        ~id: Id.t,
        ~def_elab: TermBase.Exp.t,
        ~view_model: TermBase.Exp.t,
        compute: unit => view_answer,
      )
      : view_answer =>
    switch (Hashtbl.find_opt(view_memo, id)) {
    | Some((d, m, a))
        when
          (d === def_elab || Exp.fast_equal(d, def_elab))
          && (m === view_model || Exp.fast_equal(m, view_model)) =>
      /* (^ticket(887)) found equal but not the very objects: kept with
         these, so that the next look finds them by identity; else every
         later look compares the whole model again, a picture's 9 to 13 ms
         a frame, for as long as the memo holds the older objects */
      if (d !== def_elab || m !== view_model) {
        Hashtbl.replace(view_memo, id, (def_elab, view_model, a));
      };
      a;
    | _ =>
      let a = compute();
      if (Option.is_some(a.js)
          || (
            switch (Lazy.force(a.html)) {
            | Ok(_) => true
            | Error(_) => false
            }
          )) {
        Hashtbl.replace(view_memo, id, (def_elab, view_model, a));
      } else {
        Hashtbl.remove(view_memo, id);
      };
      a;
    };

  /* (^ticket(994)) A livelit's subscriptions: its optional `subs` member,
     Model -> Sub.T, as an MVU app's (SubManager), so a livelit can tick
     each animation frame and hear the document's keys. Subscribed once per
     use, from its model's first value, and kept while the definition is the
     same; a message enters as an event of the use through the newest inject,
     refreshed at every draw, so it never composes from a stale model. A use
     not drawn for a second (its slide left, the use deleted) is
     unsubscribed at its next message. How a tick enters is the experiment:
     ?ticks=commit commits each one to the syntax (the model in the AST, as
     a livelit's state always is); ?ticks=transient (the default) keeps them
     in the optimistic table, beside the AST, until a gesture commits. */
  let subs_active: Hashtbl.t(Id.t, (TermBase.Exp.t, SubManager.active_subs)) =
    Hashtbl.create(8);
  let subs_inject:
    Hashtbl.t(
      Id.t,
      ((HazelDOM.gesture, DHExp.t) => Ui_effect.t(unit), float),
    ) =
    Hashtbl.create(8);
  /* what each message cost, synchronously (the update, the view, the
     compiled run), for globalThis.hazelLivelitTicks */
  let tick_count = ref(0);
  let tick_ms = ref(0.);
  let tick_max_ms = ref(0.);
  let publish_ticks = () =>
    Js_of_ocaml.Js.Unsafe.set(
      Js_of_ocaml.Js.Unsafe.global,
      "hazelLivelitTicks",
      Js_of_ocaml.Js.Unsafe.obj([|
        ("n", Js_of_ocaml.Js.Unsafe.inject(tick_count^)),
        ("ms", Js_of_ocaml.Js.Unsafe.inject(tick_ms^)),
        ("max", Js_of_ocaml.Js.Unsafe.inject(tick_max_ms^)),
        (
          "commit",
          Js_of_ocaml.Js.Unsafe.inject(tick_gesture^ == HazelDOM.Commit),
        ),
      |]),
    );
  /* whether the use is still drawn: its view is wrapped in an element that
     names it (subs_frame), so a use whose slide was left, or which was
     deleted, is found gone at its next message. (Not a timer: a page busy
     evaluating for a second or two would look like a use that is gone.) */
  let subs_missing: Hashtbl.t(Id.t, float) = Hashtbl.create(8);
  let on_page = (id: Id.t): bool =>
    Js_of_ocaml.Js.Opt.test(
      Js_of_ocaml.Dom_html.document##querySelector(
        Js_of_ocaml.Js.string(
          "[data-livelit-subs=\"" ++ Id.to_string(id) ++ "\"]",
        ),
      ),
    );
  let subs_frame = (id: Id.t, node: Node.t): Node.t =>
    Hashtbl.mem(subs_active, id)
      ? Node.div(
          ~attrs=[Attr.create("data-livelit-subs", Id.to_string(id))],
          [node],
        )
      : node;
  let unsubscribe = (id: Id.t) => {
    switch (Hashtbl.find_opt(subs_active, id)) {
    | Some((_, handles)) => SubManager.cleanup(handles)
    | None => ()
    };
    Hashtbl.remove(subs_active, id);
    Hashtbl.remove(subs_inject, id);
  };
  let ensure_subs =
      (
        ~id: Id.t,
        ~def_elab: TermBase.Exp.t,
        ~model_value: option(TermBase.Exp.t),
        ~inject: (HazelDOM.gesture, DHExp.t) => Ui_effect.t(unit),
      )
      : unit => {
    Hashtbl.replace(subs_inject, id, (inject, Util.BenchMarks.now()));
    switch (Hashtbl.find_opt(subs_active, id), model_value) {
    | (Some((d, _)), _) when d === def_elab || Exp.fast_equal(d, def_elab) =>
      ()
    | (_, None) => ()
    | (prev, Some(m)) =>
      incr(subscribed);
      Option.iter(((_, hs)) => SubManager.cleanup(hs), prev);
      let deliver = (msg: DHExp.t): Ui_effect.t(unit) =>
        switch (Hashtbl.find_opt(subs_inject, id)) {
        | Some(_) when !on_page(id) =>
          /* not on the page: skipped, and dropped once it has been missing
             for three seconds (a first tick can come before the view that
             subscribed is mounted) */
          let now = Util.BenchMarks.now();
          switch (Hashtbl.find_opt(subs_missing, id)) {
          | None => Hashtbl.replace(subs_missing, id, now)
          | Some(since) when now -. since > 3000. =>
            Hashtbl.remove(subs_missing, id);
            unsubscribe(id);
          | Some(_) => ()
          };
          Ui_effect.Ignore;
        | Some((inj, _)) =>
          Hashtbl.remove(subs_missing, id);
          let t0 = Util.BenchMarks.now();
          let e = inj(tick_gesture^, msg);
          let dt = Util.BenchMarks.now() -. t0;
          incr(tick_count);
          incr(delivered);
          tick_ms := tick_ms^ +. dt;
          if (dt > tick_max_ms^) {
            tick_max_ms := dt;
          };
          publish_ticks();
          e;
        | None => Ui_effect.Ignore
        };
      let handles =
        switch (MvuShape.safe_evaluate_open(unsealed(def_elab))) {
        | Error(why) =>
          /* (^ticket(1018)) said, not silent: a definition the interpreter
             cannot evaluate here (Gnome World's, in the browser pane) left
             its use with no ticks and nothing in the console */
          print_endline("LivelitProj: subs: the definition: " ++ why);
          [];
        | Ok(record) =>
          switch (MvuShape.record_field_open(record, "subs")) {
          | None => []
          | Some(f) =>
            switch (
              MvuShape.safe_evaluate(
                IdTagged.FreshGrammar.Exp.ap(
                  Forward,
                  f,
                  MvuShape.close_value(m),
                ),
              )
            ) {
            | Ok(sub) => SubManager.subscribe({inject: deliver}, sub)
            | Error(why) =>
              print_endline("LivelitProj: subs: " ++ why);
              [];
            }
          }
        };
      Hashtbl.replace(subs_active, id, (def_elab, handles));
    };
  };

  /* (^ticket(994); docs/livelits-aside.md) A use whose model is written
     aside("<key>", snapshot) keeps its state aside: not in the syntax, but
     in this table, keyed by that string (a UUID written in the slide). The
     text never changes as the state does, so no event commits,
     and no edit re-runs the statics, the elaboration or the worker; the state
     starts from the definition's init, is stepped by its update and drawn by
     its view, each compiled (hazel-jit) or interpreted as ?jit_update and
     ?jit_view say, and is kept as the last step left it: a JS value after a
     compiled update, a Hazel value after an interpreted one, carried across
     only when the other side needs it. What `aside` means to the program is
     the program's (the slide defines it, fun (key, snapshot) -> snapshot):
     the worker's run cannot see this table, and the program sees the state
     only at checkpoints (requested_period, below). */
  type aside_state =
    | AsJs(Js_of_ocaml.Js.Unsafe.any)
    | AsHazel(DHExp.t);
  let aside_store: Hashtbl.t(string, aside_state) = Hashtbl.create(4);
  /* (Cyrus, 2026-12-11: "aside" is renamed "foreign", as in foreign data)
     the function a use is written with, foreign or aside, by key: a
     checkpoint that writes the text writes the name the use already has */
  let foreign_names: Hashtbl.t(string, string) = Hashtbl.create(4);
  /* (Matthew and Cyrus, 2026-12-16) A use whose model is a ForeignRef: the
     ref's id is its key, allocated by foreign_new in the livelit's init,
     and the store starts from the model in the text (the ref and the value
     it carries), not from init, which would allocate another id. The use
     written as an application of `foreign` is still read, until the games'
     slides are moved over. */
  let foreign_text: Hashtbl.t(string, TermBase.Exp.t) = Hashtbl.create(4);
  /* (^ticket(1070)) the id of the first ForeignRef a model holds: the model
     itself, or inside its tuples, labeled fields and constructors' arguments.
     A ref's own value is not searched, and neither is a splice. */
  let rec foreign_ref_id = (e: TermBase.Exp.t): option(string) => {
    let rec bare = (e: TermBase.Exp.t) =>
      switch (e.term) {
      | Parens(e) => bare(e)
      | _ => e
      };
    switch (bare(e).term) {
    | Ap(_, {term: Constructor("ForeignRef", _), _}, arg) =>
      switch (bare(arg).term) {
      | Tuple([k, ..._]) =>
        switch (bare(k).term) {
        | Atom(String(k)) => Some(k)
        | _ => None
        }
      | _ => None
      }
    | Ap(_, {term: Constructor(_), _}, arg) => foreign_ref_id(arg)
    | Tuple(es) => List.find_map(foreign_ref_id, es)
    | TupLabel(_, x) => foreign_ref_id(x)
    | _ => None
    };
  };
  let rec aside_key = (model: TermBase.Exp.t): option(string) =>
    switch (model.term) {
    | Parens(e) => aside_key(e)
    | Ap(_, {term: Var(("foreign" | "aside") as name), _}, arg) =>
      switch (arg.term) {
      | Atom(String(k))
      | Parens({term: Atom(String(k)), _})
      | Tuple([{term: Atom(String(k)), _}, ..._])
      | Parens({term: Tuple([{term: Atom(String(k)), _}, ..._]), _}) =>
        Hashtbl.replace(foreign_names, k, name);
        Some(k);
      | _ => None
      }
    | _ =>
      switch (foreign_ref_id(model)) {
      | Some(k) =>
        if (!Hashtbl.mem(foreign_text, k)) {
          Hashtbl.replace(foreign_text, k, model);
        };
        Some(k);
      | None => None
      }
    };
  /* what the side's update and view cost, for globalThis.hazelLivelitAside */
  let aside_updates = ref(0);
  let aside_update_ms = ref(0.);
  let aside_views = ref(0);
  let aside_view_ms = ref(0.);
  let aside_convert_ms = ref(0.);
  /* checkpoints: by a step of the compiled run (the text untouched), or
     written into the text when the run could not; and the steps' time */
  let aside_steps = ref(0);
  let aside_commits = ref(0);
  let aside_step_ms = ref(0.);
  let aside_untyped = ref(0);
  /* the type names the compiled definition knows, for a check to read */
  let aside_types = ref("");
  let publish_aside = () =>
    Js_of_ocaml.Js.Unsafe.set(
      Js_of_ocaml.Js.Unsafe.global,
      "hazelLivelitAside",
      Js_of_ocaml.Js.Unsafe.obj([|
        ("updates", Js_of_ocaml.Js.Unsafe.inject(aside_updates^)),
        ("update_ms", Js_of_ocaml.Js.Unsafe.inject(aside_update_ms^)),
        ("views", Js_of_ocaml.Js.Unsafe.inject(aside_views^)),
        ("view_ms", Js_of_ocaml.Js.Unsafe.inject(aside_view_ms^)),
        ("convert_ms", Js_of_ocaml.Js.Unsafe.inject(aside_convert_ms^)),
        ("checkpoint_steps", Js_of_ocaml.Js.Unsafe.inject(aside_steps^)),
        ("checkpoint_commits", Js_of_ocaml.Js.Unsafe.inject(aside_commits^)),
        ("checkpoint_step_ms", Js_of_ocaml.Js.Unsafe.inject(aside_step_ms^)),
        ("checkpoint_untyped", Js_of_ocaml.Js.Unsafe.inject(aside_untyped^)),
        (
          "types",
          Js_of_ocaml.Js.Unsafe.inject(Js_of_ocaml.Js.string(aside_types^)),
        ),
        (
          "update_compiled",
          Js_of_ocaml.Js.Unsafe.inject(
            HazelJitValue.enabled^ && HazelJitValue.update_on^,
          ),
        ),
        (
          "view_compiled",
          Js_of_ocaml.Js.Unsafe.inject(
            HazelJitValue.enabled^ && HazelJitValue.view_on^,
          ),
        ),
      |]),
    );
  let timed = (r: ref(float), f: unit => 'a): 'a => {
    let t0 = Util.BenchMarks.now();
    let x = f();
    r := r^ +. (Util.BenchMarks.now() -. t0);
    x;
  };
  /* the compiled definition, when the switches let it be used */
  let aside_compiled = (def_elab: TermBase.Exp.t, on: bool) =>
    if (HazelJitValue.enabled^ && on) {
      switch (HazelJitValue.view_of_def(~env=Builtins.env_init, def_elab)) {
      | Ok(v) => Some(v)
      | Error(why) =>
        jit_warn(why);
        None;
      };
    } else {
      None;
    };
  let aside_defs: Hashtbl.t(string, TermBase.Exp.t) = Hashtbl.create(4);
  /* (^ticket(994)) each aside use's Model type, from statics (the livelit's
     entry): the compiled definition's own table of type names is empty (the
     elaborated definition keeps no type members), and without the type a
     JS state carried back made each whole Float an Int (board = 0) */
  let aside_model_ts:
    Hashtbl.t(string, (TermBase.Typ.t, list((string, TermBase.Typ.t)))) =
    Hashtbl.create(4);
  let note_aside_model_t =
      (
        model: TermBase.Exp.t,
        t: TermBase.Typ.t,
        types: list((string, TermBase.Typ.t)),
      )
      : unit =>
    switch (aside_key(model)) {
    | Some(k) => Hashtbl.replace(aside_model_ts, k, (t, types))
    | None => ()
    };
  let model_type = (v: HazelJitValue.view) => {
    aside_types :=
      String.concat(
        " ",
        Hashtbl.fold((k, _, acc) => [k, ...acc], v.types.aliases, []),
      );
    Hashtbl.find_opt(v.types.aliases, "Model");
  };
  let as_hazel = (def_elab, st: aside_state): DHExp.t =>
    switch (st) {
    | AsHazel(e) => e
    | AsJs(js) =>
      timed(aside_convert_ms, ()
        /* (the compiled definition's type tables, whatever the switches say:
           a state left in JS by a compiled update must still come back when
           compiled views are turned off; it failed then) */
        =>
          switch (HazelJitValue.view_of_def(~env=Builtins.env_init, def_elab)) {
          | Ok(v) =>
            let from_statics =
              Hashtbl.fold(
                (k, d, acc) =>
                  acc == None && d === def_elab
                    ? Hashtbl.find_opt(aside_model_ts, k) : acc,
                aside_defs,
                None,
              );
            switch (from_statics) {
            | Some((t, types)) =>
              /* the compiled definition's tables, with the livelit's own
                 type names added, so Keys and Log are seen through */
              let aliases = Hashtbl.copy(v.types.aliases);
              List.iter(
                ((n, ty)) => Hashtbl.replace(aliases, n, ty),
                types,
              );
              HazelJitValue.of_js(
                {
                  ...v.types,
                  aliases,
                },
                Some(t),
                js,
              );
            | None => HazelJitValue.of_js(v.types, model_type(v), js)
            };
          | Error(why) =>
            failwith("aside: a JS state with no compiled definition: " ++ why)
          }
        )
    };
  let as_js = (st: aside_state): Js_of_ocaml.Js.Unsafe.any =>
    switch (st) {
    | AsJs(js) => js
    | AsHazel(e) => timed(aside_convert_ms, () => HazelJitValue.to_js(e))
    };
  /* (^ticket(994)) An aside model that holds splices (the history table's
     rows = (q.history)): its splices are the program's, so each get takes
     them from the latest run, and the rest of it (the zone) from the table.
     The latest run is the page's compiled run, which samples such a model
     under "<projector id>/model" (HazelJit.last_model_spliced); before any
     compiled run, the interpreter's model value. Either seeds the table too:
     init would make a fresh splice, not the one in the text. A model with no
     splice is never kept here, so a game's state costs nothing more. */
  let aside_runs: Hashtbl.t(string, TermBase.Exp.t) = Hashtbl.create(4);
  let aside_pids: Hashtbl.t(string, string) = Hashtbl.create(4);
  let rec aside_has_splice = (e: TermBase.Exp.t): bool =>
    UserLivelit.ref_id(e) != None
    || (
      switch (UserLivelit.strip_value(e).term) {
      | Tuple(es) => List.exists(aside_has_splice, es)
      | TupLabel(_, x) => aside_has_splice(x)
      | Ap(_, _, x) => aside_has_splice(x)
      | _ => false
      }
    );
  let rec with_run_splices =
          (stored: TermBase.Exp.t, run: TermBase.Exp.t): TermBase.Exp.t =>
    switch (UserLivelit.ref_id(run)) {
    | Some(_) => run
    | None =>
      let s = UserLivelit.strip_value(stored);
      let r = UserLivelit.strip_value(run);
      switch (s.term, r.term) {
      | (Tuple(a), Tuple(b)) when List.length(a) == List.length(b) => {
          ...s,
          term: Tuple(List.map2(with_run_splices, a, b)),
        }
      | (TupLabel(l, a), TupLabel(_, b)) => {
          ...s,
          term: TupLabel(l, with_run_splices(a, b)),
        }
      | (Ap(d, f, a), Ap(_, _, b)) => {
          ...s,
          term: Ap(d, f, with_run_splices(a, b)),
        }
      | _ => stored
      };
    };
  /* the same in JS, a state aside against the compiled run's model: a
     SpliceRef ({c: "SpliceRef", v}) the run's; a tuple (an array, its labels
     its own properties) or a constructor's argument, part by part */
  let js_with_run_splices:
    (Js_of_ocaml.Js.Unsafe.any, Js_of_ocaml.Js.Unsafe.any) =>
    Js_of_ocaml.Js.Unsafe.any =
    (s, r) =>
      Js_of_ocaml.Js.Unsafe.fun_call(
        Js_of_ocaml.Js.Unsafe.js_expr(
          {|(function merge(s, r) {
              const obj = x => x !== null && typeof x === "object";
              if (obj(r) && r.c === "SpliceRef") return r;
              if (Array.isArray(s) && Array.isArray(r) && s.length === r.length) {
                const out = s.map((x, i) => merge(x, r[i]));
                for (const k of Object.keys(s)) if (!/^[0-9]+$/.test(k)) {
                  const i = s.indexOf(s[k]); out[k] = i >= 0 ? out[i] : s[k];
                }
                return out;
              }
              if (obj(s) && obj(r) && "c" in s && s.c === r.c && "v" in s) return {c: s.c, v: merge(s.v, r.v)};
              return s;
            })|},
        ),
        [|s, r|],
      );
  let note_aside_run =
      (k: string, pid: string, model_value: option(TermBase.Exp.t)) => {
    Hashtbl.replace(aside_pids, k, pid);
    switch (model_value) {
    | Some(mv) when aside_has_splice(mv) =>
      Hashtbl.replace(aside_runs, k, mv)
    | _ => ()
    };
  };
  let run_model_js = (k: string): option(Js_of_ocaml.Js.Unsafe.any) =>
    switch (Hashtbl.find_opt(aside_pids, k)) {
    | Some(pid) => Hashtbl.find_opt(HazelJitRun.answers, pid ++ "/model")
    | None => None
    };
  /* (^ticket(1006), ^report(91)) A foreign store's first state, from the
     compiled definition's init, when it is Pure(model) and the model holds
     no splice (a fresh splice has no value until the program runs). On the
     interpreter, init_model evaluated the whole definition by substitution
     on the main thread: about 4 to 5 s of pinball's load, and most of the
     garbage collected during it (V8's log, 2026-12-11). */
  let js_has_splice: Js_of_ocaml.Js.Unsafe.any => bool =
    v =>
      Js_of_ocaml.Js.to_bool(
        Js_of_ocaml.Js.Unsafe.fun_call(
          Js_of_ocaml.Js.Unsafe.js_expr(
            {|(function (v) {
              const seen = new Set();
              const go = x => {
                if (x === null || typeof x !== "object" || seen.has(x)) return false;
                seen.add(x);
                if (typeof x.c === "string" && /Splice/.test(x.c)) return true;
                for (const k of Object.keys(x)) if (go(x[k])) return true;
                return false;
              };
              return go(v);
            })|},
          ),
          [|v|],
        ),
      );
  let aside_compiled_init =
      (def_elab: TermBase.Exp.t): option(Js_of_ocaml.Js.Unsafe.any) =>
    switch (aside_compiled(def_elab, HazelJitValue.update_on^)) {
    | None => None
    | Some(v) =>
      switch (HazelJitValue.get(v.members, "init")) {
      | init
          when
            HazelJitValue.typeof(init) == "object"
            && !HazelJitValue.is_null(init)
            && !HazelJitValue.has(init, "$missing")
            && HazelJitValue.has(init, "c")
            && Js_of_ocaml.Js.to_string(
                 Js_of_ocaml.Js.Unsafe.coerce(HazelJitValue.get(init, "c")),
               )
            == "Pure" =>
        let m = HazelJitValue.get(init, "v");
        js_has_splice(m) ? None : Some(m);
      | _ => None
      | exception exn =>
        jit_warn(Printexc.to_string(exn));
        None;
      }
    };
  let aside_get =
      (k: string, def_elab: TermBase.Exp.t): result(aside_state, string) => {
    let got =
      switch (
        {
          Hashtbl.replace(aside_defs, k, def_elab);
          Hashtbl.find_opt(aside_store, k);
        }
      ) {
      | Some(st) =>
        switch (Hashtbl.find_opt(aside_runs, k)) {
        | Some(run) when run_model_js(k) == None =>
          Ok(AsHazel(with_run_splices(as_hazel(def_elab, st), run)))
        | _ => Ok(st)
        }
      | None =>
        switch (Hashtbl.find_opt(aside_runs, k)) {
        | Some(run) => Ok(AsHazel(run))
        | None when Hashtbl.mem(foreign_text, k) =>
          Ok(AsHazel(Hashtbl.find(foreign_text, k)))
        | None =>
          switch (aside_compiled_init(def_elab)) {
          | Some(js) => Ok(AsJs(js))
          | None =>
            switch (UpdateCmdRunner.init_model(unsealed(def_elab))) {
            | Ok(m) => Ok(AsHazel(m))
            | Error(e) => Error(e)
            }
          }
        }
      };
    /* (a state that cannot be carried into JS, as init's, whose fresh
       splice has no value, gives way to the run's model) */
    let got =
      switch (got, run_model_js(k)) {
      | (Ok(st), Some(r)) =>
        switch (as_js(st)) {
        | js => Ok(AsJs(js_with_run_splices(js, r)))
        | exception _ => Ok(AsJs(r))
        }
      | _ => got
      };
    switch (got) {
    | Ok(st) => Hashtbl.replace(aside_store, k, st)
    | Error(_) => ()
    };
    got;
  };
  /* the shape of a use whose state is aside, from its stored state: the
     state carried to a Hazel value and the shape member applied, at most
     twice a second per use (the carrying is the cost) */
  let aside_shapes: Hashtbl.t(string, (float, option(ProjectorShape.t))) =
    Hashtbl.create(4);
  /* The definition's shape member, read once per definition (by identity):
     a literal shape kept for good, a function kept to be applied. Evaluating
     the definition for it at each look was the cost: pinball's, about
     150,000 nodes, took 130 to 420 ms on the laptop, twice a second, the
     long frames of the aside slide (2026-12-07). */
  /* (by key: one slot thrashed between two aside uses, pinball's and the
     history table's, and evaluated a definition at every look) */
  let aside_shape_members:
    Hashtbl.t(
      string,
      (TermBase.Exp.t, option(TermBase.Exp.t), option(ProjectorShape.t)),
    ) =
    Hashtbl.create(4);
  let aside_shape_member = (k: string, def_elab: TermBase.Exp.t) =>
    switch (Hashtbl.find_opt(aside_shape_members, k)) {
    | Some((d, f, literal)) when d === def_elab => (f, literal)
    | _ =>
      let (f, literal) =
        switch (MvuShape.safe_evaluate_open(unsealed(def_elab))) {
        | Error(_) => (None, None)
        | Ok(record) =>
          switch (MvuShape.record_field_open(record, "shape")) {
          | None => (None, None)
          | Some(f) =>
            switch (MvuShape.strip_wrappers(f).term) {
            | Fun(_)
            | FixF(_) => (Some(f), None)
            | _ => (None, UserLivelit.shape_of(MvuShape.close_value(f)))
            }
          }
        };
      Hashtbl.replace(aside_shape_members, k, (def_elab, f, literal));
      (f, literal);
    };
  let () =
    aside_shape_hook :=
      (
        (def_elab, model) =>
          switch (aside_key(model)) {
          | None => None
          | Some(k) =>
            switch (Hashtbl.find_opt(aside_store, k)) {
            | None => None
            | Some(st) =>
              switch (aside_shape_member(k, def_elab)) {
              | (None, literal) => Some(literal)
              | (Some(f), _) =>
                let now = Util.BenchMarks.now();
                switch (Hashtbl.find_opt(aside_shapes, k)) {
                | Some((at, shape)) when now -. at < 500. => Some(shape)
                | _ =>
                  let shape =
                    switch (
                      MvuShape.safe_evaluate(
                        IdTagged.FreshGrammar.Exp.ap(
                          Forward,
                          f,
                          MvuShape.close_value(as_hazel(def_elab, st)),
                        ),
                      )
                    ) {
                    | Ok(v) => UserLivelit.shape_of(v)
                    | Error(_) => None
                    };
                  Hashtbl.replace(aside_shapes, k, (now, shape));
                  Some(shape);
                };
              }
            }
          }
      );

  /* (^ticket(994)) How often the program asks to see a state aside: the
     variables bound by a let whose definition holds the use's key, applied
     to a number literal (score(2.)), the shortest of those periods, in
     seconds. Read from the program the page draws livelits from, once per
     program. None: no query, so the state stays aside and is never
     committed. */
  let periods:
    ref((option(TermBase.Exp.t), Hashtbl.t(string, option(float)))) =
    ref((None, Hashtbl.create(4)));
  let rec bare = (e: TermBase.Exp.t): TermBase.Exp.t =>
    switch (e.term) {
    | Parens(inner)
    | Asc(inner, _) => bare(inner)
    | _ => e
    };
  let requested_period = (key: string): option(float) =>
    switch (HazelJitRun.program_holding(key)) {
    | None => None
    | Some(prog) =>
      let (seen, table) = periods^;
      let table =
        switch (seen) {
        | Some(p) when p === prog => table
        | _ =>
          let t = Hashtbl.create(4);
          periods := (Some(prog), t);
          t;
        };
      switch (Hashtbl.find_opt(table, key)) {
      | Some(found) => found
      | None =>
        let holds_key = (def: TermBase.Exp.t): bool => {
          let found = ref(false);
          let _ =
            TermBase.Exp.map_term(
              ~f_exp=
                (continue, e: TermBase.Exp.t) =>
                  switch (e.term) {
                  | Atom(String(k)) when k == key =>
                    found := true;
                    e;
                  | _ => continue(e)
                  },
              def,
            );
          found^;
        };
        let names = ref([]);
        let _ =
          TermBase.Exp.map_term(
            ~f_exp=
              (continue, e: TermBase.Exp.t) =>
                switch (e.term) {
                | Let({term: Var(n), _}, def, _) when holds_key(def) =>
                  names := [n, ...names^];
                  continue(e);
                | _ => continue(e)
                },
            prog,
          );
        let best = ref(None);
        let note = (p: float) =>
          if (p > 0.) {
            best :=
              (
                switch (best^) {
                | Some(b) when b <= p => best^
                | _ => Some(p)
                }
              );
          };
        let _ =
          TermBase.Exp.map_term(
            ~f_exp=
              (continue, e: TermBase.Exp.t) =>
                switch (e.term) {
                | Ap(_, f, arg) =>
                  switch (bare(f).term, bare(arg).term) {
                  | (Var(x), Atom(Float(p))) when List.mem(x, names^) =>
                    note(p)
                  | (Var(x), Atom(Int(i))) when List.mem(x, names^) =>
                    note(Bigint.to_float(i))
                  | _ => ()
                  };
                  continue(e);
                | _ => continue(e)
                },
            prog,
          );
        Hashtbl.replace(table, key, best^);
        best^;
      };
    };
  /* when each state aside was last committed, by key */
  let checkpoints: Hashtbl.t(string, float) = Hashtbl.create(4);
  /* the program each key's last checkpoint ran against, and the run's
     retirements then: a new program (an edit anywhere, a zone chosen in
     the history table) or retired answers are run with the literal in the
     text, the game's first state, so the next tick makes a checkpoint at
     once rather than at the period's end (Matthew's history table went
     blank for 4 s after each zone click, 2026-12-07) */
  let checkpoint_program: Hashtbl.t(string, (option(TermBase.Exp.t), int)) =
    Hashtbl.create(4);
  /* the program current when a checkpoint wrote the text, by key, until
     the program that write makes replaces it */
  let own_commits: Hashtbl.t(string, option(TermBase.Exp.t)) =
    Hashtbl.create(4);

  /* One action on the state aside, then a repaint: no commit */
  /* (^ticket(994)) for a check in a browser: the state under each key
     carried back to Hazel and printed, with the type names the compiled
     definition knows (globalThis.hazelAsideSnapshot()) */
  let () =
    Js_of_ocaml.Js.Unsafe.set(
      Js_of_ocaml.Js.Unsafe.global,
      "hazelAsideSnapshot",
      Js_of_ocaml.Js.wrap_callback(() =>
        Js_of_ocaml.Js.string(
          Hashtbl.fold(
            (k, def_elab, acc) =>
              switch (Hashtbl.find_opt(aside_store, k)) {
              | None => acc
              | Some(st) =>
                let printed =
                  switch (as_hazel(def_elab, st)) {
                  | e =>
                    let s = DHExp.show(e);
                    String.sub(s, 0, min(String.length(s), 4000000));
                  | exception exn => "failed: " ++ Printexc.to_string(exn)
                  };
                let types =
                  switch (aside_compiled(def_elab, true)) {
                  | Some(v) =>
                    ignore(model_type(v));
                    aside_types^;
                  | None => "(no compiled definition)"
                  };
                acc ++ k ++ "\ntypes: " ++ types ++ "\n" ++ printed ++ "\n";
              },
            aside_defs,
            "",
          ),
        )
      ),
    );
  /* (^ticket(1071)) A query answered from before its period ended noted when
     that is (hazel-jit's $R.query, hazelForeignDue): the program is run again
     then, so a context that asks every 5 seconds is brought up to date 5
     seconds on with no further click. One timer a key. */
  let foreign_timers: Hashtbl.t(string, unit) = Hashtbl.create(4);
  let foreign_due_ms: unit => float =
    () =>
      Js_of_ocaml.Js.float_of_number(
        Js_of_ocaml.Js.Unsafe.fun_call(
          Js_of_ocaml.Js.Unsafe.js_expr(
            {|(function () {
              const d = globalThis.hazelForeignDue;
              globalThis.hazelForeignDue = undefined;
              return typeof d === "number" ? Math.max(0, d - Date.now()) : -1;
            })|},
          ),
          [||],
        ),
      );
  let rec foreign_follow =
          (~id: Id.t, ~key: string, ~repaint: unit => Ui_effect.t(unit))
          : unit => {
    let wait = foreign_due_ms();
    if (wait >= 0. && !Hashtbl.mem(foreign_timers, key)) {
      Hashtbl.replace(foreign_timers, key, ());
      ignore(
        Js_of_ocaml.Dom_html.setTimeout(
          () => {
            Hashtbl.remove(foreign_timers, key);
            switch (Hashtbl.find_opt(aside_store, key)) {
            | None => ()
            | Some(st) =>
              switch (
                timed(aside_step_ms, () =>
                  HazelJitRun.step_js(~projector=id, ~model=as_js(st))
                )
              ) {
              | Ok(_) =>
                incr(aside_steps);
                Hashtbl.replace(checkpoints, key, Util.BenchMarks.now());
                Hashtbl.replace(
                  checkpoint_program,
                  key,
                  (HazelJitRun.program^, HazelJitRun.retired^),
                );
                List.iter(touch_key, HazelJitRun.changed^);
                publish_aside();
                Virtual_dom.Vdom.Effect.Expert.handle_non_dom_event_exn(
                  repaint(),
                );
                foreign_follow(~id, ~key, ~repaint);
              | Error(_) => ()
              }
            };
          },
          wait +. 5.,
        ),
      );
    };
  };
  let aside_inject =
      (
        ~id: Id.t,
        ~key: string,
        ~commit_model:
           (~effects: list(SpliceStore.effect), TermBase.Exp.t) =>
           Ui_effect.t(unit),
        ~def_elab: TermBase.Exp.t,
        ~repaint: unit => Ui_effect.t(unit),
        _gesture: HazelDOM.gesture,
        action: DHExp.t,
      )
      : Ui_effect.t(unit) =>
    switch (aside_get(key, def_elab)) {
    | Error(e) =>
      print_endline("LivelitProj: aside: " ++ e);
      Ui_effect.Ignore;
    | Ok(st) =>
      let compiled =
        switch (aside_compiled(def_elab, HazelJitValue.update_on^)) {
        | None => None
        | Some(v) =>
          let update = HazelJitValue.get(v.members, "update");
          if (HazelJitValue.typeof(update) != "function"
              || HazelJitValue.has(update, "$missing")) {
            None;
          } else {
            let m = as_js(st);
            let a =
              timed(aside_convert_ms, () => HazelJitValue.to_js(action));
            switch (
              timed(aside_update_ms, () =>
                Js_of_ocaml.Js.Unsafe.fun_call(
                  Js_of_ocaml.Js.Unsafe.fun_call(update, [|m|]),
                  [|a|],
                )
              )
            ) {
            | cmd
                when
                  HazelJitValue.has(cmd, "c")
                  && Js_of_ocaml.Js.to_string(
                       Js_of_ocaml.Js.Unsafe.coerce(
                         HazelJitValue.get(cmd, "c"),
                       ),
                     )
                  == "Pure" =>
              Some(AsJs(HazelJitValue.get(cmd, "v")))
            /* (an update that reads and writes foreign data is a command
               tree, not Pure: its foreign commands are run in JS) */
            | cmd =>
              switch (
                timed(aside_update_ms, () => HazelJitDOM.run_update(cmd))
              ) {
              | m => Some(AsJs(m))
              | exception exn =>
                jit_warn(Printexc.to_string(exn));
                None;
              }
            | exception exn =>
              jit_warn(Printexc.to_string(exn));
              None;
            };
          };
        };
      let next =
        switch (compiled) {
        | Some(st') => Ok(st')
        | None =>
          switch (MvuShape.safe_evaluate_open(unsealed(def_elab))) {
          | Error(e) => Error(e)
          | Ok(record) =>
            switch (MvuShape.record_field_open(record, "update")) {
            | None => Error("no update")
            | Some(update_fn) =>
              let m = as_hazel(def_elab, st);
              timed(aside_update_ms, () =>
                switch (
                  MvuShape.safe_evaluate(
                    IdTagged.FreshGrammar.Exp.ap(
                      Forward,
                      IdTagged.FreshGrammar.Exp.ap(Forward, update_fn, m),
                      action,
                    ),
                  )
                ) {
                | Error(_) as err => err
                | Ok(cmd) =>
                  switch (UpdateCmdRunner.run(cmd)) {
                  | Ok((m', _)) => Ok(AsHazel(m'))
                  | Error(e) => Error(e)
                  }
                }
              );
            }
          }
        };
      switch (next) {
      | Ok(st') =>
        Hashtbl.replace(aside_store, key, st');
        incr(aside_updates);
        publish_aside();
        /* the use's view is cached by its version (version_of): bump it,
           or the repaint draws the cached view and the game shows only
           when something else redraws it */
        touch(id);
        /* a checkpoint, when the program asks to see this state and its
           period has passed (or the program is new): a step of the compiled
           run with the state as this use's model, or, when that run cannot be
           used, the state written into the use's text as aside(key, snapshot) */
        let now = Util.BenchMarks.now();
        let stale =
          switch (Hashtbl.find_opt(own_commits, key)) {
          /* the program our own text write made is not news: without this, a
             run that keeps failing wrote the text again at every tick */
          | Some(p0) =>
            if (HazelJitRun.program^ !== p0) {
              Hashtbl.remove(own_commits, key);
              Hashtbl.replace(
                checkpoint_program,
                key,
                (HazelJitRun.program^, HazelJitRun.retired^),
              );
            };
            false;
          | None =>
            switch (Hashtbl.find_opt(checkpoint_program, key)) {
            | Some((p, r)) =>
              !(
                r == HazelJitRun.retired^
                && (
                  switch (p, HazelJitRun.program^) {
                  | (Some(a), Some(b)) => a === b
                  | (None, None) => true
                  | _ => false
                  }
                )
              )
            | None => false
            }
          };
        switch (requested_period(key)) {
        | Some(p)
            when
              stale
              || now
              -. Option.value(
                   ~default=0.,
                   Hashtbl.find_opt(checkpoints, key),
                 )
              >= p
              *. 1000. =>
          Hashtbl.replace(checkpoints, key, now);
          Hashtbl.replace(
            checkpoint_program,
            key,
            (HazelJitRun.program^, HazelJitRun.retired^),
          );
          /* (Matthew, 2026-12-07: "those spikes seem like regular intervals";
             "make that fix") First, the slide's compiled run with the snapshot
             given to this use's parameter (aside(key, literal) is one: HazelJit's
             model_literal): every livelit's view answered again, the history
             table's included, in a few ms, the text untouched. A text edit
             here cost 210 to 290 ms on the laptop, about 100 in Firefox: the
             whole slide parsed, checked and run again every period. Only when
             the run cannot (compiled views off, a run that failed or did not
             compile) is the snapshot written into the text, as before. */
          switch (
            HazelJitValue.enabled^
              ? timed(aside_step_ms, () =>
                  HazelJitRun.step_js(~projector=id, ~model=as_js(st'))
                )
              : Error("compiled views are off")
          ) {
          | Ok(_) =>
            incr(aside_steps);
            List.iter(touch_key, HazelJitRun.changed^);
            publish_aside();
            foreign_follow(~id, ~key, ~repaint);
            repaint();
          /* written into the text only when every number can be given
             its type: a JS state carried back without its Model type made
             each whole Float an Int (board = 0), and the program then had
             type errors (seen 2026-12-07) */
          | Error(_)
              when
                switch (st') {
                | AsHazel(_) => false
                | AsJs(_) =>
                  /* untyped only when neither statics (the livelit's entry,
                     note_aside_model_t) nor the compiled definition names
                     the Model type */
                  !Hashtbl.mem(aside_model_ts, key)
                  && (
                    switch (aside_compiled(def_elab, true)) {
                    | Some(v) => model_type(v) == None
                    | None => true
                    }
                  )
                } =>
            incr(aside_untyped);
            publish_aside();
            repaint();
          | Error(_) =>
            let snapshot = as_hazel(def_elab, st');
            incr(aside_commits);
            publish_aside();
            Hashtbl.replace(own_commits, key, HazelJitRun.program^);
            let term =
              Hashtbl.mem(foreign_text, key)
                ? snapshot
                : IdTagged.FreshGrammar.Exp.ap(
                    Forward,
                    IdTagged.FreshGrammar.Exp.var(
                      Option.value(
                        ~default="foreign",
                        Hashtbl.find_opt(foreign_names, key),
                      ),
                    ),
                    IdTagged.FreshGrammar.Exp.tuple([
                      IdTagged.FreshGrammar.Exp.string(key),
                      snapshot,
                    ]),
                  );
            Ui_effect.Many([repaint(), commit_model(~effects=[], term)]);
          };
        | _ => repaint()
        };
      | Error(e) =>
        print_endline("LivelitProj: aside update: " ++ e);
        Ui_effect.Ignore;
      };
    };

  /* A use whose state is aside: drawn from the table, by the compiled view
     or the interpreter's, its events and ticks sent to aside_inject */
  let aside_view =
      (
        ~id: Id.t,
        ~key: string,
        ~commit_model:
           (~effects: list(SpliceStore.effect), TermBase.Exp.t) =>
           Ui_effect.t(unit),
        ~def_elab: TermBase.Exp.t,
        ~repaint: unit => Ui_effect.t(unit),
        ~view_term: TermBase.Exp.t => Node.t,
        ~splice_view_at: string => option(Node.t),
      )
      : Node.t => {
    let fail = msg =>
      Node.div(
        ~attrs=[Attr.classes(["livelit-user-error"])],
        [Node.text(msg)],
      );
    let inject = aside_inject(~id, ~key, ~commit_model, ~def_elab, ~repaint);
    let mvu: HazelDOM.t = {
      inject,
      view_term,
      splice_view: splice_view_at,
      commit: HazelDOM.State,
    };
    switch (aside_get(key, def_elab)) {
    | Error(e) => fail("aside: " ++ e)
    | Ok(st) =>
      /* (Matthew, 2026-12-16: the Foreign slide's answer fell back to the
         snapshot's, "1 rows", each time he revealed a livelit) A use the
         program asks about, drawn after its last checkpoint's answers were
         retired (an edit anywhere, a reveal): a checkpoint now, after this
         draw, from the store. aside_inject makes one only at the next
         action, which a game's ticks bring at once; a use that moves only
         on clicks showed the snapshot's answers until the next click. The
         record is moved first, so a draw asks once for each program. */
      let stale_here =
        !Hashtbl.mem(own_commits, key)
        && (
          switch (Hashtbl.find_opt(checkpoint_program, key)) {
          | Some((p, r)) =>
            !(
              r == HazelJitRun.retired^
              && (
                switch (p, HazelJitRun.program^) {
                | (Some(a), Some(b)) => a === b
                | (None, None) => true
                | _ => false
                }
              )
            )
          | None => false
          }
        );
      if (stale_here
          && HazelJitValue.enabled^
          && requested_period(key) != None) {
        Hashtbl.replace(
          checkpoint_program,
          key,
          (HazelJitRun.program^, HazelJitRun.retired^),
        );
        ignore(
          Js_of_ocaml.Dom_html.setTimeout(
            () =>
              switch (Hashtbl.find_opt(aside_store, key)) {
              | None => ()
              | Some(now_st) =>
                switch (
                  timed(aside_step_ms, () =>
                    HazelJitRun.step_js(~projector=id, ~model=as_js(now_st))
                  )
                ) {
                | Ok(_) =>
                  incr(aside_steps);
                  Hashtbl.replace(checkpoints, key, Util.BenchMarks.now());
                  Hashtbl.replace(
                    checkpoint_program,
                    key,
                    (HazelJitRun.program^, HazelJitRun.retired^),
                  );
                  List.iter(touch_key, HazelJitRun.changed^);
                  publish_aside();
                  Virtual_dom.Vdom.Effect.Expert.handle_non_dom_event_exn(
                    repaint(),
                  );
                  foreign_follow(~id, ~key, ~repaint);
                | Error(_) => ()
                }
              },
            0.,
          ),
        );
      };
      ensure_subs(
        ~id,
        ~def_elab,
        ~model_value=
          Hashtbl.mem(subs_active, id)
            ? None : Some(as_hazel(def_elab, st)),
        ~inject,
      );
      incr(aside_views);
      let compiled =
        switch (aside_compiled(def_elab, HazelJitValue.view_on^)) {
        | None => None
        | Some(v) =>
          switch (
            timed(aside_view_ms, () =>
              HazelJitDOM.go(
                mvu,
                v.types,
                Js_of_ocaml.Js.Unsafe.fun_call(v.fn, [|as_js(st)|]),
              )
            )
          ) {
          | node => Some(node)
          | exception exn =>
            jit_warn(Printexc.to_string(exn));
            None;
          }
        };
      let node =
        switch (compiled) {
        | Some(node) => Ok(node)
        | None =>
          switch (MvuShape.safe_evaluate_open(unsealed(def_elab))) {
          | Error(e) => Error(e)
          | Ok(record) =>
            switch (MvuShape.record_field_open(record, "view")) {
            | None => Error("no view")
            | Some(view_fn) =>
              let m = as_hazel(def_elab, st);
              timed(aside_view_ms, () =>
                switch (
                  MvuShape.safe_evaluate_open(
                    IdTagged.FreshGrammar.Exp.ap(Forward, view_fn, m),
                  )
                ) {
                | Error(_) as err => err
                | Ok(cmd) =>
                  switch (ViewCmdRunner.run(cmd)) {
                  | Ok(html) =>
                    Ok(HazelDOM.go(~elide_errors=true, mvu, html))
                  | Error(_) as err => err
                  }
                }
              );
            }
          }
        };
      publish_aside();
      switch (node) {
      | Ok(n) => n
      | Error(e) => fail("aside view: " ++ e)
      };
    };
  };

  let user_view =
      (
        ~stepping: bool,
        ~id: Id.t,
        ~print_term: TermBase.Exp.t => string,
        ~ll_name: string,
        ~def_elab: TermBase.Exp.t,
        ~model: TermBase.Exp.t,
        ~model_value: option(TermBase.Exp.t),
        ~commit_model:
           (~effects: list(SpliceStore.effect), TermBase.Exp.t) =>
           Ui_effect.t(unit),
        ~repaint: unit => Ui_effect.t(unit),
        ~view_term: TermBase.Exp.t => Node.t,
        ~splice_view_at: string => option(Node.t),
        ~live: option(TermBase.Exp.t),
      )
      : Node.t => {
    subs_frame(id) @@
    (
      switch (aside_key(model)) {
      | Some(key) =>
        note_aside_run(key, Id.to_string(id), model_value);
        switch (model_value) {
        | Some(mv)
            when
              Hashtbl.mem(foreign_text, key)
              && !Hashtbl.mem(aside_store, key) =>
          Hashtbl.replace(foreign_text, key, mv)
        | _ => ()
        };
        aside_view(
          ~id,
          ~key,
          ~commit_model,
          ~def_elab,
          ~repaint,
          ~view_term,
          ~splice_view_at,
        );
      | None =>
        let err = msg =>
          switch (Hashtbl.find_opt(last_good_view, id)) {
          | Some(node) =>
            Node.div(~attrs=[Attr.classes(["livelit-pending"])], [node])
          | None =>
            Node.div(
              ~attrs=[Attr.classes(["livelit-user-error"])],
              [Node.text(msg)],
            )
          };
        /* the last good view dimmed, or nothing yet to show */
        let err_or_pending = () =>
          Node.div(
            ~attrs=[Attr.classes(["livelit-pending"])],
            Option.to_list(Hashtbl.find_opt(last_good_view, id)),
          );
        let ok = (node: Node.t): Node.t => {
          Hashtbl.replace(last_good_view, id, node);
          node;
        };
        /* From the model in the SYNTAX -- `seed` shadows `model` below, and
           the optimistic path deliberately passes the evaluated value. */
        let seed = (~model, ~model_value): HazelDOM.t => {
          inject:
            event_inject(
              ~stepping,
              ~id,
              ~print_term,
              ~ll_name,
              ~def_elab,
              ~model,
              ~model_value,
              ~commit_model,
              ~repaint,
            ),
          view_term,
          splice_view: splice_view_at,
          commit: HazelDOM.State,
        };
        ensure_subs(
          ~id,
          ~def_elab,
          ~model_value,
          ~inject=
            event_inject(
              ~stepping,
              ~id,
              ~print_term,
              ~ll_name,
              ~def_elab,
              ~model,
              ~model_value,
              ~commit_model,
              ~repaint,
            ),
        );
        /* Optimistic entry: render it (interactive, full brightness) until
           the authoritative sample content-converges with it or the syntax
           model stops matching what we committed (external edit / undo). */
        let opt =
          switch (Hashtbl.find_opt(optimistic, id)) {
          | None => None
          | Some(entry) =>
            /* An ephemeral entry never converges: no commit is in flight, so
               the sample forever reflects the stale syntax — yielding to it
               would silently revert the state. Converging also needs the
               evaluated model: once the entry is gone, handlers compose from
               model_value, which is keyed by the model term's id, and every
               commit renews that id. Until the evaluator has run on the new
               text it is None, and an event in that gap composes from the
               SYNTAX model, whose splices are code rather than refs. A slow
               browser lands events in the gap. */
            /* Converged means the run has caught up with the optimistic
               MODEL, not only its picture: a transient step that changes
               nothing visible (a drag's Down, which only records that the
               pointer is held) draws the same HTML as the stale sample, and
               yielding to it then threw the step away -- the next MoveTo
               composed from the pre-drag model, and the drag did nothing. */
            /* the run has caught up with the optimistic model */
            let caught_up =
              switch (model_value) {
              | Some(mv) =>
                squish(print_term(mv))
                == squish(print_term(entry.opt_model))
              | None => false
              };
            /* (^ticket(722)) and so the compiled run's answers from this
               livelit's event are no longer ahead of the worker's: kept while
               the compiled run still holds for the page's program, else
               retired (HazelJitRun.caught_up), whether or not the entry
               converges (on a slide the run samples no view, so `live` is
               None and it never does) */
            if (caught_up) {
              HazelJitRun.caught_up(~projector=id);
            };
            let converged =
              !entry.opt_ephemeral
              && caught_up
              && (
                switch (live) {
                /* (made Hazel only here, once the models agree) */
                | Some(l) =>
                  switch (Lazy.force(entry.opt_view.html)) {
                  | Ok(html) => Exp.fast_equal(l, html)
                  | Error(_) => false
                  }
                | None => false
                }
              );
            let model_print = squish(print_term(model));
            /* The syntax's state among ours: first at or after the one matched
               last, and only then earlier (an undo). A step back to a value
               held before (28 to 30 and back to 28) is the commit just made,
               at the end of the list; the first match found the 28 the
               entry began from, took it for an undo and dropped the entry
               (^report(49), the steps back). */
            let idx = {
              let rec find = (~from, i, xs) =>
                switch (xs) {
                | [] => None
                | [x, ..._] when i >= from && x == model_print => Some(i)
                | [_, ...rest] => find(~from, i + 1, rest)
                };
              switch (find(~from=entry.opt_matched, 0, entry.opt_outstanding)) {
              | Some(i) => Some(i)
              | None => find(~from=0, 0, entry.opt_outstanding)
              };
            };
            let drop = () => {
              touch(id);
              Hashtbl.remove(optimistic, id);
              None;
            };
            switch (idx) {
            | _ when converged => drop()
            | None =>
              /* syntax shows something we never committed: external edit */
              drop()
            | Some(i) when i < entry.opt_matched =>
              /* syntax rewound to an earlier state: undo */
              drop()
            | Some(i) =>
              entry.opt_matched = i;
              Some(entry);
            };
          };
        /* (^ticket(722)) the compiled run's answer for this use, drawn
           straight from its JS, while the run still holds for the page's
           program (HazelJitRun.answer; ^report(50)'s next step 4: kept after
           the worker's run catches up) */
        let from_run =
          switch (opt) {
          | Some(_) => None
          | None =>
            switch (
              HazelJitRun.answer(
                ~fresh=src => Hashtbl.mem(optimistic, src),
                id,
              )
            ) {
            | None => None
            | Some((js, types)) =>
              switch (HazelJitDOM.go(seed(~model, ~model_value), types, js)) {
              | node =>
                HazelJitValue.count("drawn from the compiled run");
                Some(node);
              | exception (HazelJit.Unsupported(why)) =>
                jit_warn(
                  "the compiled run's answer drawn from the sample: " ++ why,
                );
                None;
              | exception exn =>
                jit_warn(
                  "the compiled run's answer drawn from the sample: "
                  ++ Printexc.to_string(exn),
                );
                None;
              }
            }
          };
        switch (opt, live) {
        | (Some(entry), _) =>
          switch (
            draw_answer(
              ~stepping,
              seed(
                ~model=entry.opt_model,
                ~model_value=Some(entry.opt_model),
              ),
              entry.opt_view,
            )
          ) {
          | Ok(node) => ok(node)
          | Error(e) => err(e)
          }
        | (None, _) when Option.is_some(from_run) =>
          ok(Option.get(from_run))
        | (None, Some(html)) =>
          HazelJitValue.count("drawn from the run's sample");
          ok(
            HazelDOM.go(
              ~elide_errors=true,
              seed(~model, ~model_value),
              html,
            ),
          );
        | (None, None) =>
          /* The run's model value when there is one: in the surface term
             a marked field is only its code, not the ref it becomes. The
             view is drawn from that value, but the handlers are seeded
             with the SYNTAX model, as on the live path: a transient
             event records the seed's print as the syntax state that is
             "ours", and the evaluated value prints its splices as
             SpliceRef(id, value) where the syntax prints their code. Seeded
             with the value, that record never matched, so every preview
             was dropped as an external edit -- and a drag, whose release
             is a no-op on the pre-drag model, was lost entirely.
             An unchanged definition and model draw what they drew last time,
             without evaluating either (view_memo). */
          let view_model = Option.value(model_value, ~default=model);
          let view_fn = () =>
            switch (MvuShape.safe_evaluate_open(def_elab)) {
            | Error(e) => Error("livelit definition error: " ++ e)
            | Ok(record) =>
              switch (record_field(record, "view")) {
              | None => Error("livelit definition is missing view")
              | Some(view_fn) => Ok(view_fn)
              }
            };
          let answer =
            memo_view(~id, ~def_elab, ~view_model, () =>
              eval_view_answer(~def_elab, view_fn, view_model)
            );
          /* (^report(46)'s next step 3) this view, again on the same model,
             both ways, for a check in a browser to time
             (globalThis.hazelJit.bench) */
          HazelJitValue.register_bench(
            /* (one entry for each use of the livelit, and apart from it the
               same use drawn before the program's first run, whose model
               still holds a splice's code, which stays on the interpreter) */
            ll_name
            ++ " "
            ++ String.sub(Id.to_string(id), 0, 8)
            ++ (model_value == None ? " (before the run)" : ""),
            ~compiled=
              () => {
                let a = eval_view_answer(~def_elab, view_fn, view_model);
                switch (
                  a.js,
                  draw_answer(~stepping, seed(~model, ~model_value), a),
                ) {
                | (Some(_), Ok(_)) => "compiled"
                | (None, Ok(_)) => "on the interpreter"
                | (_, Error(e)) => "error: " ++ e
                };
              },
            ~view_only=
              () =>
                switch (
                  HazelJitValue.view_of_def(~env=Builtins.env_init, def_elab)
                ) {
                | Ok(v) =>
                  switch (HazelJitValue.call_view(v, view_model)) {
                  | Ok(js) =>
                    ignore(HazelJitDOM.run(v.types, js));
                    "compiled";
                  | Error(why) => "not compiled: " ++ why
                  }
                | Error(why) => "not compiled: " ++ why
                },
            ~interpreted=
              () =>
                switch (
                  draw_answer(
                    ~stepping,
                    seed(~model, ~model_value),
                    eval_view_answer(view_fn, view_model),
                  )
                ) {
                | Ok(_) => "on the interpreter"
                | Error(e) => "error: " ++ e
                },
          );
          /* (the definition's own errors keep their words, as before) */
          let worded = e =>
            String.starts_with(~prefix="livelit definition", e)
            || String.starts_with(~prefix="livelit view did not", e)
              ? e : "livelit view error: " ++ e;
          switch (answer.js) {
          /* (^ticket(714)) ran compiled: drawn from its JS, or else through Hazel */
          | Some(_) =>
            switch (
              draw_answer(~stepping, seed(~model, ~model_value), answer)
            ) {
            | Ok(node) => ok(node)
            | Error(e) => err(worded(e))
            }
          | None =>
            let evaluated =
              switch (Lazy.force(answer.html)) {
              | Error(e) => Error(worded(e))
              | Ok(html) => Ok(html)
              };
            switch (evaluated) {
            /* (^ticket(620)) Not run yet, and the model holds a splice: in the
               syntax a splice is only its code, and the run is what turns it
               into the ref the view reads, so a view that reads one fails here
               until then. On a big slide that is the first many seconds. That
               is waiting, not an error. */
            | Error(_) when model_value == None && has_splice(model) =>
              err_or_pending()
            | Error(e) => err(e)
            | Ok(html) when MvuShape.is_html(html) =>
              ok(
                HazelDOM.go(
                  ~elide_errors=true,
                  seed(~model, ~model_value),
                  html,
                ),
              )
            | Ok(_) => err("livelit view did not produce HTML")
            };
          };
        };
      }
    );
  };

  /* The params panel, shown with the model panel while a use shows its
     syntax: EXPERIMENTAL, not in the paper. A livelit that defines
     params_from_model (Model -> Params) and init_from_params
     ((Params, Model) -> Model) gets a line holding its params as code;
     editing them re-runs init_from_params, and the model it makes
     replaces the current one. init_from_params is handed the old model
     too, so a livelit holding splices keeps them: a params edit rebuilds
     the livelit's own data and leaves the client's code in its cells
     alone. So it makes no splices, and is a plain function, not a
     command -- which also lets its body be checked: an optional member
     has no type from the signature, so a bare Pure in it would not know
     which command it built. Params are never stored: the text holds
     only the model, and the panel recomputes them from it. A livelit
     that defines neither has nothing here, its params being its model. */
  /* A commit re-renders the livelit and its pane, and the params input is
     made anew: the one being typed in is gone, and focus with it. After a
     live commit, give focus back to the input under [id], with the caret
     where it was. */
  let refocus_params = (id: string, caret: int) =>
    Js_of_ocaml.Js.Unsafe.eval_string(
      Printf.sprintf(
        /* One commit re-renders more than once (statics, then the run's
           result), each time with a new input. For a moment after it,
           whenever focus has fallen to the page, put it back on whichever
           input is current; stop as soon as focus is anywhere else, so a
           click away is never fought. */
        {|(function () {
          var n = 0;
          function go() {
            var el = document.getElementById(%S), a = document.activeElement;
            if (a && a !== document.body && a !== el) return;
            if (el && a !== el) {
              el.focus();
              try { el.setSelectionRange(%d, %d); } catch (e) {}
            }
            if (n++ < 60) setTimeout(go, 25);
          }
          setTimeout(go, 0);
        })()|},
        id,
        caret,
        caret,
      ),
    )
    |> ignore;

  /* The use's HEAD, the livelit applied minus its model: `^flag`,
     `^percent`, `^slider(1, 12)`. While the syntax shows, it is the
     editable line above the read-only model (docs/livelits.md, "Revealing
     a use's syntax"). A pause in typing, or leaving the line, fires [live]
     -- which acts only on text that names a livelit -- and Enter fires
     [enter], which may also turn the use back into code: a half-typed
     name must never do that. */
  let head_panel =
      (
        ~input_id: string,
        ~text: string,
        ~live: string => Ui_effect.t(unit),
        ~enter: string => Ui_effect.t(unit),
      )
      : Node.t => {
    let value_of = ev =>
      Js_of_ocaml.Js.to_string(
        Js_of_ocaml.Js.Unsafe.get(
          Js_of_ocaml.Js.Unsafe.get(ev, "target"),
          "value",
        ),
      );
    Node.div(
      ~attrs=[Attr.classes(["livelit-params", "livelit-head"])],
      [
        Node.input(
          ~attrs=[
            Attr.class_("livelit-head-input"),
            Attr.id(input_id),
            Attr.string_property("value", text),
            Attr.on_keyup(_ => Effect.Stop_propagation),
            Attr.on_pointerdown(_ => Effect.Stop_propagation),
            Attr.on_keydown(ev => {
              let key =
                Js_of_ocaml.Js.to_string(
                  Js_of_ocaml.Js.Unsafe.get(ev, "key"),
                );
              let typed = value_of(ev);
              Effect.Many([
                Effect.Stop_propagation,
                key == "Enter" && typed != text
                  ? enter(typed) : Ui_effect.Ignore,
              ]);
            }),
            Attr.on_input((ev, _) => {
              Js_of_ocaml.Js.Unsafe.fun_call(
                Js_of_ocaml.Js.Unsafe.js_expr(
                  {|(function (el) {
                      clearTimeout(el.__llHead);
                      el.__llHead = setTimeout(function () {
                        if (el.isConnected)
                          el.dispatchEvent(new Event('change', {bubbles: true}));
                      }, 250);
                    })|},
                ),
                [|Js_of_ocaml.Js.Unsafe.get(ev, "target")|],
              )
              |> ignore;
              Ui_effect.Ignore;
            }),
            /* fired by the pause timer, and by the browser on blur:
               either way only a swap, never back to code */
            Attr.on_change((ev, typed) =>
              if (typed == text) {
                Ui_effect.Ignore;
              } else {
                /* a swap re-renders the line: keep typing in it */
                let target = Js_of_ocaml.Js.Unsafe.get(ev, "target");
                if (Js_of_ocaml.Js.Unsafe.js_expr("document.activeElement")
                    == target) {
                  refocus_params(
                    input_id,
                    Js_of_ocaml.Js.Unsafe.get(target, "selectionStart"),
                  );
                };
                live(typed);
              }
            ),
          ],
          (),
        ),
        Node.span(
          ~attrs=[
            Attr.class_("livelit-panel-label"),
            Attr.title(
              "this use's livelit: name another to swap it, change its arguments, or, with Enter, anything else turns the use back into code",
            ),
          ],
          [Node.text("livelit")],
        ),
      ],
    );
  };

  /* The head line for one use: its text, and what an edit to it does.
     - A livelit's name, with the same livelit: its arguments changed, the
       model kept (SetTerm, which re-attaches the model's splices by id).
     - Another livelit: the use becomes a new use of it, starting from its
       init and with its marked fields spliced, as typing ^name and a space
       makes one.
     - On Enter, anything else: the use is turned back into code, its model
       left in its place (Unproject), as removing the projector would leave
       the whole use. */
  /* A livelit's name as a CSS class: a module member's key, "Lib.f",
     would be two classes' worth of selector, so its dots become dashes. */
  let css_name = (name: string) => String.map(c => c == '.' ? '-' : c, name);

  let use_head_panel =
      (
        ~info: ProjectorBase.info,
        ~ctx: Ctx.t,
        ~parent: ProjectorBase.external_action => Ui_effect.t(unit),
        ~print_term: TermBase.Exp.t => string,
        ~ll_name: string,
        ~ty: option(TermBase.Typ.t),
        ~args: option(TermBase.Exp.t),
        ~model: TermBase.Exp.t,
      )
      : Node.t => {
    module F = IdTagged.FreshGrammar;
    /* A name is a key (UserLivelit.head_key): "f" is `^f`, and a module
       member's "Lib.Inner.f" is `Lib.Inner.^f`, its path kept on a swap. */
    let head_of = (name: string) =>
      switch (String.split_on_char('.', name) |> List.rev) {
      | [base, ...rev_path] when rev_path != [] =>
        switch (List.rev(rev_path)) {
        | [first, ...rest] =>
          F.Exp.dot(
            List.fold_left(
              (acc, m) => F.Exp.dot(acc, F.Exp.label(m)),
              F.Exp.var(first),
              rest,
            ),
            F.Exp.livelit_name(base),
          )
        | [] => F.Exp.livelit_name(name)
        }
      | _ => F.Exp.livelit_name(name)
      };
    let head_text = (name: string) =>
      switch (String.rindex_opt(name, '.')) {
      | Some(i) =>
        String.sub(name, 0, i + 1)
        ++ "^"
        ++ String.sub(name, i + 1, String.length(name) - i - 1)
      | None => "^" ++ name
      };
    /* `^a@<T>`, when the use gives a type argument */
    let typed_head = (name, ty) =>
      switch (ty) {
      | Some(ty) =>
        (TypAp(head_of(name), ty): TermBase.Exp.term) |> Exp.fresh
      | None => head_of(name)
      };
    let head_term = (name, ty, args) =>
      switch (args) {
      | None => typed_head(name, ty)
      | Some(a) => F.Exp.ap(Operators.Forward, typed_head(name, ty), a)
      };
    let text =
      head_text(ll_name)
      ++ (
        switch (ty) {
        | Some(ty) => "@<" ++ Typ.pretty_print(ty) ++ ">"
        | None => ""
        }
      )
      ++ (
        switch (args) {
        | None => ""
        | Some(a) =>
          let p = print_term(a);
          String.length(p) > 0 && p.[0] == '(' ? p : "(" ++ p ++ ")";
        }
      );
    /* a typed head: `^f`, `^f(args)`, or `^f@<T>(args)` */
    let parse = (typed: string) =>
      switch (info.utility.string_to_exp(String.trim(typed))) {
      | Some(e) when UserLivelit.head_key(e) != None =>
        Some((Option.get(UserLivelit.head_key(e)), None, None))
      | Some(e) =>
        switch (UserLivelit.ap_head(e), UserLivelit.strip_parens(e).term) {
        | (Some((key, ty)), Ap(_, _, a)) => Some((key, ty, Some(a)))
        | _ => None
        }
      | None => None
      };
    let revealed = seg => [Piece.mk_splice(seg)];
    let swap = (typed: string): option(Ui_effect.t(unit)) => {
      open OptUtil.Syntax;
      let* (name, ty', args') = parse(typed);
      let* ll = lookup_use(ctx, name, ty', args');
      if (name == ll_name) {
        Some(
          parent(
            SetTerm(
              Exp(
                F.Exp.ap(
                  Operators.Forward,
                  head_term(name, ty', args'),
                  model,
                ),
              ),
              true,
            ),
          ),
        );
      } else {
        let* def = ll.user_def;
        let* model' =
          switch (UpdateCmdRunner.init_model(def)) {
          | Ok(m) => Some(m)
          | Error(_) => None
          };
        let seg =
          info.utility.term_to_seg(
            ~inline=true,
            Exp(
              F.Exp.ap(
                Operators.Forward,
                head_term(name, ty', args'),
                model',
              ),
            ),
          );
        let seg = Option.value(~default=seg, splice_marked_fields(seg));
        Some(parent(SetSyntax(revealed(seg))));
      };
    };
    head_panel(
      ~input_id="livelit-head-" ++ Id.to_string(info.id),
      ~text,
      ~live=typed => Option.value(~default=Ui_effect.Ignore, swap(typed)),
      ~enter=
        typed =>
          switch (swap(typed)) {
          | Some(e) => e
          | None =>
            parent(
              Unproject(info.utility.term_to_seg(~inline=true, Exp(model))),
            )
          },
    );
  };

  let params_panel =
      (
        ~input_id: string,
        ~def_elab: TermBase.Exp.t,
        ~base: TermBase.Exp.t,
        ~print_term: TermBase.Exp.t => string,
        ~parse: string => option(TermBase.Exp.t),
        ~commit_model:
           (~effects: list(SpliceStore.effect), TermBase.Exp.t) =>
           Ui_effect.t(unit),
      )
      : option(Node.t) => {
    let ap = IdTagged.FreshGrammar.Exp.ap;
    switch (MvuShape.safe_evaluate_open(unsealed(def_elab))) {
    | Error(_) => None
    | Ok(record) =>
      switch (
        record_field(record, "params_from_model"),
        record_field(record, "init_from_params"),
      ) {
      | (Some(from_model), Some(init_from)) =>
        let text =
          switch (MvuShape.safe_evaluate(ap(Forward, from_model, base))) {
          | Ok(params) => print_term(params)
          | Error(e) => "params_from_model error: " ++ e
          };
        /* [~quiet]: on each keystroke, text that does not parse yet is
           half-typed, not an error -- it commits nothing and is left as
           the reader is typing it. */
        let params_ok = typed =>
          switch (parse(typed)) {
          | Some(params) =>
            switch (MvuShape.safe_evaluate(params)) {
            | Ok(v) => Language.ValueChecker.is_value(v)
            | Error(_) => false
            }
          | None => false
          };
        let reinit = (~quiet=false, typed: string) =>
          switch (parse(typed)) {
          | None =>
            if (!quiet) {
              print_endline("LivelitProj: params do not parse: " ++ typed);
            };
            Ui_effect.Ignore;
          /* Params must be a value: text that parses but names something
             unbound, `x`, would otherwise run init_from_params around it
             and write the stuck code into the model. */
          | Some(params)
              when
                !(
                  switch (MvuShape.safe_evaluate(params)) {
                  | Ok(v) => Language.ValueChecker.is_value(v)
                  | Error(_) => false
                  }
                ) =>
            if (!quiet) {
              print_endline("LivelitProj: params are not a value: " ++ typed);
            };
            Ui_effect.Ignore;
          | Some(params) =>
            /* A plain function: it keeps the old model's splices rather
               than making new ones, so it needs no command. */
            switch (
              MvuShape.safe_evaluate(
                ap(
                  Forward,
                  init_from,
                  IdTagged.FreshGrammar.Exp.tuple([params, base]),
                ),
              )
            ) {
            | Ok(new_model) => commit_model(~effects=[], new_model)
            | Error(e) =>
              print_endline("LivelitProj: init_from_params error: " ++ e);
              Ui_effect.Ignore;
            }
          };
        Some(
          Node.div(
            ~attrs=[Attr.class_("livelit-params")],
            [
              Node.input(
                ~attrs=[
                  Attr.class_("livelit-params-input"),
                  Attr.id(input_id),
                  /* the property, so a commit shows its params even in an
                     input that has been typed in */
                  Attr.string_property("value", text),
                  Attr.on_keydown(_ => Effect.Stop_propagation),
                  Attr.on_keyup(_ => Effect.Stop_propagation),
                  Attr.on_pointerdown(_ => Effect.Stop_propagation),
                  /* Live: each edit that parses re-runs init_from_params
                     and the GUI follows as the params are typed (Cyrus,
                     docs/livelits.md, "Revealing a use's syntax"). */
                  /* Live, debounced: a pause in typing commits what
                     parses, and the GUI follows (Cyrus, docs/livelits.md,
                     "Revealing a use's syntax"). Each keystroke restarts
                     a short timer that fires this input's own change
                     event, so typing stays in one element -- a commit per
                     keystroke re-rendered the input mid-word, and keys
                     typed meanwhile were lost. */
                  Attr.on_input((ev, _) => {
                    let target = Js_of_ocaml.Js.Unsafe.get(ev, "target");
                    Js_of_ocaml.Js.Unsafe.fun_call(
                      Js_of_ocaml.Js.Unsafe.js_expr(
                        {|(function (el) {
                            clearTimeout(el.__llParams);
                            el.__llParams = setTimeout(function () {
                              if (el.isConnected)
                                el.dispatchEvent(new Event('change', {bubbles: true}));
                            }, 250);
                          })|},
                      ),
                      [|Js_of_ocaml.Js.Unsafe.inject(target)|],
                    )
                    |> ignore;
                    Ui_effect.Ignore;
                  }),
                  Attr.on_change((ev, typed) =>
                    if (typed == text) {
                      Ui_effect.Ignore;
                    } else {
                      let target = Js_of_ocaml.Js.Unsafe.get(ev, "target");
                      let focused: bool =
                        Js_of_ocaml.Js.Unsafe.js_expr(
                          "document.activeElement",
                        )
                        == target;
                      if (focused && params_ok(typed)) {
                        refocus_params(
                          input_id,
                          Js_of_ocaml.Js.Unsafe.get(target, "selectionStart"),
                        );
                      };
                      reinit(~quiet=focused, typed);
                    }
                  ),
                ],
                (),
              ),
              Node.span(
                ~attrs=[
                  Attr.class_("livelit-panel-label"),
                  Attr.title(
                    "params_from_model of the model; each edit that parses re-runs init_from_params, live",
                  ),
                ],
                [Node.text("params")],
              ),
            ],
          ),
        );
      | _ => None
      }
    };
  };

  let view =
      (
        {
          info,
          parent,
          local_quiet,
          view_seg,
          splices,
          splice_view,
          splice_size,
          _,
        }:
          View.args(model, action),
      ) => {
    let ctx =
      switch (info.statics) {
      | Some(InfoExp(exp)) => exp.ctx
      | _ => Ctx.empty
      };

    /* Set while drawing a user livelit's GUI, for the pane below. */
    let params = ref(None);
    let head = ref(None);
    let node =
      switch (get_use(info)) {
      | Some((ll_name, ty, args, model)) =>
        let ll = lookup_use(ctx, ll_name, ty, args);

        /* Write an updated model back into the Ap's argument position,
           with its splices: SpliceStore.write_model turns each SpliceRef
           in the value into the splice it names, and applies what
           new_splice and set_splice did. A model with no splices before
           or after keeps the original SetSyntax path. One with splices
           cannot: SetSyntax reprints the projector's whole segment, and a
           splice prints as nothing but its content, so the client's code
           would be flattened into the model. SetTerm regenerates the
           segment from the term and re-attaches existing splices by id.
           A splice the new model no longer reaches is not written back;
           that is deletion, implicit, as the paper has no command for it.
           The caret is not preserved on either path (SetTerm rebuilds the
           zipper from the root), so a widget action still evicts the
           caret from a splice being edited. */
        let commit_model =
            (~effects: list(SpliceStore.effect), new_model: TermBase.Exp.t) => {
          let existing = SpliceStore.splice_ids(model);
          let written =
            SpliceStore.write_model(
              ~effects,
              ~existing,
              ~declared=SpliceStore.declared_types(model),
              new_model,
            );
          /* An update cannot legitimately drop EVERY splice without an
             effect saying so; when it seems to, the model it started from
             held no refs (the syntax model, splices as code), and
             committing it would write each splice back as plain code.
             Drop that one event instead. */
          if (existing != []
              && effects == []
              && SpliceStore.splice_ids(written) == []) {
            print_endline(
              "Warning - LivelitProj: dropped a commit that would flatten "
              ++ string_of_int(List.length(existing))
              ++ " splices into code",
            );
            Ui_effect.Ignore;
          } else if (existing == [] && SpliceStore.splice_ids(written) == []) {
            /* (^ticket(721)) the old model's ids kept when the new one has
               its shape, as typing over a literal keeps its tile: the
               program's statics then still describe it, and a commit that
               changes only literals is patched in, not analyzed again
               (ModelIds, ModelPatch) */
            let written =
              Option.value(
                ~default=written,
                ModelIds.same_shape_ids(model, written),
              );
            switch (
              info.utility.lift_syntax(
                ~inline=true,
                replace_model_term(written),
                info.syntax,
              )
            ) {
            | Some(s) => parent(SetSyntax(s))
            | None =>
              print_endline("Warning - LivelitProj.view: lift_syntax failed");
              Ui_effect.Ignore;
            };
          } else {
            switch (info.utility.seg_to_term(info.syntax)) {
            | Some(t) =>
              parent(SetTerm(replace_model_term(written, t), true))
            | None =>
              print_endline("Warning - LivelitProj.view: seg_to_term failed");
              Ui_effect.Ignore;
            };
          };
        };

        switch (ll) {
        | Some({user_def: Some(def_elab), model_t, model_types, _}) =>
          /* (^ticket(722)) this use's definition, for the slide's compiled
             run to call view on where its expansion holds none (a macro's) */
          HazelJitRun.note_def(info.id, def_elab);
          note_aside_model_t(model, model_t, model_types);
          let view_term = term =>
            Exp(term)
            |> info.utility.term_to_seg(~inline=true)
            |> view_seg(~background=false, Exp);
          let model_value =
            Option.bind(info.dynamics_at(Exp.rep_id(model)), latest_value);
          /* Model terms contain no projectors or refractors, so trivial
             handlers suffice (the real ones live above this module in the
             dependency order). */
          let print_term = term =>
            Segment.to_string(
              ~refractor_seg_to_seg=(rs, seg) => (rs, seg),
              ~projector_to_segment=_ => [],
              info.utility.term_to_seg(~inline=true, Exp(term)),
            );
          if (Option.is_some(syntax_splice(info.syntax))) {
            head :=
              Some(
                use_head_panel(
                  ~info,
                  ~ctx,
                  ~parent,
                  ~print_term,
                  ~ll_name,
                  ~ty,
                  ~args,
                  ~model,
                ),
              );
            params :=
              params_panel(
                ~input_id="livelit-params-" ++ Id.to_string(info.id),
                ~def_elab,
                ~base=Option.value(model_value, ~default=model),
                ~print_term,
                ~parse=info.utility.string_to_exp,
                ~commit_model,
              );
          };
          Node.div(
            ~attrs=[
              Attr.classes([css_name(ll_name), "user-livelit"]),
              Attr.id(Id.cls(info.id)),
            ],
            [
              user_view(
                ~stepping=Option.is_some(info.stepping),
                ~id=info.id,
                ~ll_name,
                ~print_term,
                ~def_elab,
                ~model,
                ~model_value,
                ~commit_model,
                /* Non-historic Layout-level no-op: repaints the frame so a
                   transient (drag) update becomes visible without an edit. */
                /* (^ticket(722)) or, in the app, a redraw of the page with no
                   editor action at all (AppBridge.livelit_repaint) */
                ~repaint=
                  () =>
                    switch (AppBridge.livelit_repaint^) {
                    | Some(f) => f()
                    | None => local_quiet()
                    },
                ~view_term,
                /* Resolve a splice by the id its SpliceRef carries. Only
                   this livelit's own splices are reachable: a ref naming
                   someone else's, or a stale one, finds nothing and
                   renders as an error rather than another widget's hole. */
                ~splice_view_at=
                  id =>
                    List.find_opt(
                      (s: Base.splice) => Id.to_string(s.id) == id,
                      splices,
                    )
                    |> Option.map((s: Base.splice) => splice_view(s.id)),
                ~live=live_html(info),
              ),
            ],
          );
        | Some(ll) =>
          let action_callback = (action: LivelitCtx.action_exp) =>
            commit_model(~effects=[], ll.update(action, model));

          let list_contents = ll.view(model, action_callback);
          Node.div(
            ~attrs=[
              Attr.class_(css_name(ll_name)),
              Attr.id(Id.cls(info.id)),
            ],
            [list_contents],
          );
        | None =>
          print_endline("Warning - LivelitProj.view: not found in context");
          Node.text("No livelit found");
        };
      | None =>
        print_endline("Warning - LivelitProj.view: get is empty");
        Node.text("No livelit found");
      };

    /* The syntax toggle, at the livelit's top left, and while the use shows
       its syntax, that syntax as an editor in the rows below the GUI (see
       placeholder). An overlay, so the livelit's own markup, which CSS
       reaches as `.livelit > ...`, is left as it was. */
    let shown = syntax_splice(info.syntax);
    let toggle =
      Node.div(
        ~attrs=[
          Attr.classes(
            ["livelit-syntax-toggle"]
            @ (Option.is_some(shown) ? ["on"] : []),
          ),
          Attr.title(
            Option.is_some(shown)
              ? "hide this use's syntax" : "show this use's syntax, to edit",
          ),
          Attr.on_pointerdown(_ =>
            Effect.Many([
              Effect.Stop_propagation,
              Effect.Prevent_default,
              parent(ToggleSyntax),
            ])
          ),
        ],
        /* An eye (or a triangle: the Colors slide's livelit-reveal),
           hanging in the margin to the GUI's left like a hanging indent:
           it shows the use's syntax, which is its model. */
        [
          /* In its own span, so it can be dimmed and struck through
             without the tab behind it. The glyph itself is the Colors
             slide's choice, an eye or a disclosure triangle, drawn by
             proj-livelit.css from --livelit-reveal-closed/-open. */
          Node.span(~attrs=[Attr.class_("livelit-eye-glyph")], []),
        ],
      );
    /* Full screen for a picture (^ticket(401)): any view that draws an
       <svg> gets a button by the eye (proj-livelit.css shows it only then,
       by :has, so nothing here inspects the view). It asks the browser to
       show the view's largest <svg> full screen, which skips the backing
       shapes of livelits nested in its splices; Esc leaves, as for any
       full-screen element. */
    let fullscreen =
      Node.div(
        ~attrs=[
          Attr.class_("livelit-fullscreen"),
          Attr.title("show this picture full screen (Esc to leave)"),
          Attr.on_pointerdown(evt => {
            open Js_of_ocaml;
            let call = (o, m, args) => Js.Unsafe.meth_call(o, m, args);
            let s = x => Js.Unsafe.inject(Js.string(x));
            switch (Js.Opt.to_option(evt##.target)) {
            | Some(target) =>
              let proj = call(target, "closest", [|s(".projector")|]);
              if (Js.Opt.test(proj)) {
                let svgs =
                  call(
                    proj,
                    "querySelectorAll",
                    [|
                      s(":scope > :not(svg):not(.livelit-syntax-layer) svg"),
                    |],
                  );
                let best = ref(None);
                for (i in 0 to svgs##.length - 1) {
                  let el = call(svgs, "item", [|Js.Unsafe.inject(i)|]);
                  let r = call(el, "getBoundingClientRect", [||]);
                  let area =
                    Js.float_of_number(r##.width)
                    *. Js.float_of_number(r##.height);
                  switch (best^) {
                  | Some((a, _)) when a >= area => ()
                  | _ => best := Some((area, el))
                  };
                };
                switch (best^) {
                | Some((_, el)) =>
                  ignore(call(el, "requestFullscreen", [||]))
                | None => ()
                };
              };
            | None => ()
            };
            Effect.Many([Effect.Stop_propagation, Effect.Prevent_default]);
          }),
        ],
        [Node.text("⛶")],
      );
    let pane =
      switch (shown) {
      | Some(s) =>
        let size: Util.Point.t = splice_size(s.id);
        let lines =
          (Option.is_some(head^) ? 1 : 0) + (Option.is_some(params^) ? 1 : 0);
        let rows = size.row + 1 + lines;
        Some(
          Node.div(
            ~attrs=[
              Attr.classes(
                ["livelit-syntax"]
                @ (Option.is_some(params^) ? ["with-params"] : []),
              ),
              Attr.create(
                "style",
                Printf.sprintf(
                  "height: calc(%d * var(--row-height-px));",
                  rows,
                ),
              ),
            ],
            Option.to_list(head^)
            @ Option.to_list(params^)
            @ [
              Node.span(
                ~attrs=[
                  Attr.classes([
                    "livelit-panel-label",
                    "livelit-model-label",
                  ]),
                  Attr.create(
                    "style",
                    Printf.sprintf(
                      "top: calc(%d * var(--row-height-px));",
                      lines,
                    ),
                  ),
                  Attr.title(
                    "this use's model, read-only: change it with the livelit",
                  ),
                ],
                [Node.text("model")],
              ),
              splice_view(s.id),
            ],
          ),
        );
      | None => None
      };
    /* With the syntax shown, the GUI and the pane share the livelit's
       box, which the placeholder grew by the pane's rows: a column whose
       GUI part takes what is left, centered as before, and whose pane
       sits at the bottom. In flow rather than overlaid, because a Tab
       GUI hangs below the use's row in its own box, the tab extent, and
       centers in all of it: an overlay at a computed offset covered it. */
    let node =
      switch (pane) {
      | Some(pane) =>
        Node.div(
          ~attrs=[Attr.class_("livelit-with-syntax")],
          [Node.div(~attrs=[Attr.class_("livelit-gui")], [node]), pane],
        )
      | None => node
      };
    View.mk(
      ~overlay=
        Some(
          Node.div(
            ~attrs=[Attr.class_("livelit-syntax-layer")],
            [toggle, fullscreen],
          ),
        ),
      node,
    );
  };
};
