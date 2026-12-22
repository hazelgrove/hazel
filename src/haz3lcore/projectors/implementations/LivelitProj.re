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
/* The term-shape helpers are in their own unsealed module so tests can
   reach them; M below is sealed by the Projector signature. */
module Shape = {
  /* The statics at the projector's id describe the Projector node itself,
     and a slide's ^^livelit(...) invoke adds a Parens layer, so look
     through both to find the application. This is the single definition of
     what a livelit application looks like: get_model and init go through
     it, and replace_in_exp below matches the same shape. */
  let rec livelit_app =
          (term: TermBase.Exp.term): option((string, TermBase.Exp.t)) =>
    switch (term) {
    | Ap(_dir, { term: LivelitName(llname), _ }, model) =>
      Some((llname, model))
    | Parens({ term, _ })
    | Projector(_, { term, _ }) => livelit_app(term)
    | _ => None
    };

  /* Rebuild the term with the model replaced, keeping any Parens and
     Projector layers that livelit_app looked through. */
  let rec replace_in_exp =
          (updated_model_term: TermBase.Exp.t, exp: TermBase.Exp.t)
          : option(TermBase.Exp.t) =>
    switch (exp.term) {
    | Ap(dir, { term: LivelitName(_), _ } as name, _model) =>
      Some({
        ...exp,
        term: Ap(dir, name, updated_model_term),
      })
    | Parens(inner) =>
      switch (replace_in_exp(updated_model_term, inner)) {
      | Some(inner) =>
        Some({
          ...exp,
          term: (Parens(inner): TermBase.Exp.term),
        })
      | None => None
      }
    | Projector(data, inner) =>
      switch (replace_in_exp(updated_model_term, inner)) {
      | Some(inner) =>
        Some({
          ...exp,
          term: (Projector(data, inner): TermBase.Exp.term),
        })
      | None => None
      }
    | _ => None
    };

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
    | Drv(_)
    | Any () =>
      print_endline("Warning - LivelitProj.replace_model_term: not an Exp");
      start_term;
    };
};

/* The update redex an action commits, `^name.update(model, action)`: over
   the newest model value, or, while the syntax model is a commit still
   evaluating (`^toggle.update(true, Flip)`, no value yet), over that
   term. Updating the term here instead would come back stuck (its ^name
   is free outside the program) and commit `!^toggle.update(true, Flip)`. */
let update_redex =
    (
      ~ll_name: string,
      ~base_value: option(TermBase.Exp.t),
      ~model: TermBase.Exp.t,
      action: TermBase.Exp.t,
    )
    : option(TermBase.Exp.t) => {
  let over = mv =>
    MvuShape.is_checkpointable(mv) && MvuShape.is_checkpointable(action)
      ? Some(
          UserLivelit.mk_update_redex(
            ~name=ll_name,
            ~model_value=mv,
            ~action,
          ),
        )
      : None;
  switch (base_value) {
  | Some(mv) => over(mv)
  | None when !MvuShape.is_settled(model) => over(model)
  | None => None
  };
};

module M: Projector = {
  open Shape;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type model = unit;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type action = unit;

  let get_model = (info: info) =>
    switch (info.statics) {
    | Some(InfoExp({ user_term, _ })) => livelit_app(user_term.term)
    | Some(InfoDrv(_))
    | Some(InfoPat(_))
    | Some(InfoTyp(_))
    | Some(InfoTPat(_))
    | Some(InfoMod(_))
    | Some(InfoSig(_))
    | Some(InfoMPat(_))
    | Some(Secondary(_))
    | None => None
    };

  let init = (any: Language.Any.t) =>
    switch (any) {
    | Exp({ term, _ }) =>
      switch (livelit_app(term)) {
      | Some(_) => Some()
      | None => None
      }
    | Pat(_)
    | Typ(_)
    | Rul(_)
    | TPat(_)
    | Mod(_)
    | Sig(_)
    | MPat(_)
    | Drv(_)
    | Any () => None
    };

  /* Shape analogue of last_good_view: if statics info or the livelit
     entry is transiently unavailable (mid-commit), falling back to the
     default inline shape would collapse a Block-sized placeholder and
     jump the layout. Reuse the last known shape instead. */
  let last_good_shape: Stdlib.Hashtbl.t(Id.t, ProjectorCore.Shape.t) =
    Stdlib.Hashtbl.create(16);

  let placeholder = (_model, info) => {
    let looked_up =
      switch (get_model(info), info.statics) {
      | (Some((llname, _)), Some(InfoExp(exp))) =>
        switch (Ctx.lookup_livelit(exp.ctx, llname)) {
        | Some(ll) => Some(ll.shape)
        | None => None
        }
      | _ => None
      };
    switch (looked_up) {
    | Some(shape) =>
      Stdlib.Hashtbl.replace(last_good_shape, info.id, shape);
      shape;
    | None =>
      switch (Stdlib.Hashtbl.find_opt(last_good_shape, info.id)) {
      | Some(shape) => shape
      | None => ProjectorCore.Shape.inline(32)
      }
    };
  };

  let update = (_model, _info, action) =>
    switch (action) {
    | _ => print_endline("Warning - LivelitProj.update: No action")
    };

  /* Absent when the projector isn't drawn at the code site (docked to the
     sidebar, or culled from the viewport) */
  /* Focus the container — but never steal focus from a control INSIDE
     the livelit's own GUI (a text input keeps focus across the click). */
  let focus_pointer = (id: Id.t) =>
    switch (JsUtil.get_elem_by_id_opt(Id.cls(id))) {
    | None => ()
    | Some(el) =>
      let inside =
        switch (
          Js_of_ocaml.Js.Opt.to_option(
            Js_of_ocaml.Dom_html.document##.activeElement,
          )
        ) {
        | Some(active) =>
          Js_of_ocaml.Js.to_bool(
            Js_of_ocaml.Js.Unsafe.meth_call(
              el,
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

  /* Dynamics on: the view fold-in (Statics' Projector case) samples the
     live HTML of a user-defined livelit at this projector's id */
  let dynamics = true;
  let elaborate_syntax = false;
  let error = (_, _): option(ProjectorBase.error) => None;

  /* The projector's sample stream carries both the view's HTML and the
     use's own value; the live view is the latest HTML-shaped sample.
     Samples are mid-run values — close_value, not strip_wrappers, so the
     HTML's handlers keep their definitions. */
  let live_html = (info: ProjectorBase.info): option(TermBase.Exp.t) =>
    switch (info.dynamics) {
    | None => None
    | Some({ samples, _ }) =>
      List.fold(
        samples,
        ~init=None,
        ~f=(acc, s: Sample.t) => {
          let v = MvuShape.close_value(s.value);
          if (MvuShape.is_html(v)) {
            switch (acc) {
            | Some((best, _)) when best >= s.seq => acc
            | _ => Some((s.seq, v))
            };
          } else {
            acc;
          };
        },
      )
      |> Option.map(~f=snd)
    };

  /* Extract a member from the evaluated definition record: by label when
     labeled (modules desugar to labeled tuples, any size); positional only
     for a plain (init, update, view, expand) tuple */
  let record_field =
      (record: TermBase.Exp.t, label: string, index: int)
      : option(TermBase.Exp.t) =>
    switch (MvuShape.of_tuple(MvuShape.strip_wrappers(record))) {
    | Some(fs) =>
      switch (
        List.find_map(
          ~f=
            f =>
              switch (MvuShape.of_field(f)) {
              | Some((l, v)) when String.equal(l, label) => Some(v)
              | _ => None
              },
          fs,
        )
      ) {
      | Some(v) => Some(v)
      | None when List.length(fs) >= 4 =>
        let f = List.nth_exn(fs, index);
        switch (MvuShape.of_field(f)) {
        | Some((_, v)) => Some(v)
        | None => Some(f)
        };
      | None => None
      }
    | None => None
    };

  /* The latest sampled value at some id (e.g. the model argument) */
  let latest_value = (samples: list(Sample.t)): option(TermBase.Exp.t) =>
    List.fold(samples, ~init=None, ~f=(acc, s: Sample.t) =>
      switch (acc) {
      | Some((best, _)) when best >= s.seq => acc
      | _ => Some((s.seq, s.value))
      }
    )
    |> Option.map(~f=((_, v)) => MvuShape.close_value(v));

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
    opt_html: TermBase.Exp.t, /* view(opt_model), evaluated at event time */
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
  let optimistic: Stdlib.Hashtbl.t(Id.t, optimistic_entry) =
    Stdlib.Hashtbl.create(16);

  /* One console warning per projector id: an unserializable model is a
     standing property of the definition, not per-event news. */
  let warned_ephemeral: Stdlib.Hashtbl.t(Id.t, unit) =
    Stdlib.Hashtbl.create(4);
  let warn_ephemeral = (~id: Id.t, ~ll_name: string) =>
    if (!Stdlib.Hashtbl.mem(warned_ephemeral, id)) {
      Stdlib.Hashtbl.add(warned_ephemeral, id, ());
      Js_of_ocaml.Console.console##warn(
        Js_of_ocaml.Js.string(
          "livelit ^"
          ++ ll_name
          ++ ": model is not serializable; state will not persist to the program text",
        ),
      );
    };

  let squish = str =>
    String.filter(str, ~f=c => Char.(c != ' ' && c != '\n' && c != '\t'));

  /* A literal's view is editable, with Free room: its shape's size */
  let view_arg = (~takes_ctx, model) =>
    UserLivelit.view_arg(
      ~takes_ctx,
      ~editable=true,
      ~room=UserLivelit.Free,
      model,
    );

  let event_inject =
      (
        ~id: Id.t,
        ~print_term: TermBase.Exp.t => string,
        ~ll_name: string,
        ~view_takes_ctx: bool,
        ~def_elab: TermBase.Exp.t,
        ~model: TermBase.Exp.t,
        ~model_value: option(TermBase.Exp.t),
        ~commit_model: TermBase.Exp.t => Ui_effect.t(unit),
        ~repaint: unit => Ui_effect.t(unit),
        gesture: HazelDOM.gesture,
        action: TermBase.Exp.t,
      )
      : Ui_effect.t(unit) => {
    let fail = msg => {
      print_endline("LivelitProj: " ++ msg);
      Ui_effect.Ignore;
    };
    let ap = IdTagged.FreshGrammar.Exp.ap;
    /* Base model for this action. The optimistic entry wins over the
       handler's captured model: a rapid successor event fires from a DOM
       still showing the PREVIOUS render, whose handlers close over the
       pre-commit model — composing from there would silently stomp the
       in-flight action. The optimistic table is the newest local truth. */
    let base_value =
      switch (Stdlib.Hashtbl.find_opt(optimistic, id)) {
      | Some(e) => Some(e.opt_model)
      | None => model_value
      };
    let base = Option.value(base_value, ~default=model);
    /* What goes in the syntax: the update redex (keeps the interaction
       visible to probes and the stepper), independent of whether the
       optimistic path succeeds. */
    let redex = update_redex(~ll_name, ~base_value, ~model, action);
    /* ~committed=None: an ephemeral store — the syntax is not changing
       (uncommittable model), so like a transient event it leaves the
       set of "ours" syntax states alone. */
    let store_entry = (new_model, record, ~committed) =>
      switch (record_field(record, "view", 2)) {
      | Some(view_fn) =>
        switch (
          MvuShape.safe_evaluate(
            ap(
              Forward,
              view_fn,
              view_arg(~takes_ctx=view_takes_ctx, new_model),
            ),
          )
        ) {
        /* a stuck view (over a model with no value yet) is no newer
           truth to draw: drop the entry and wait for the sample */
        | Ok(html) when MvuShape.is_html(html) && MvuShape.is_settled(html) =>
          let prior = Stdlib.Hashtbl.find_opt(optimistic, id);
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
              ? List.filteri(~f=(i, _) => i >= n - 64, outstanding)
              : outstanding;
          };
          incr(optimistic_version);
          Stdlib.Hashtbl.replace(
            optimistic,
            id,
            {
              opt_model: new_model,
              opt_html: html,
              opt_outstanding: outstanding,
              opt_matched:
                switch (prior) {
                | Some(e) => e.opt_matched
                | None => 0
                },
              opt_dirty:
                Option.is_none(committed)
                || Poly.equal(gesture, HazelDOM.Transient),
              opt_ephemeral: Option.is_none(committed),
            },
          );
        | _ =>
          if (Stdlib.Hashtbl.mem(optimistic, id)) {
            incr(optimistic_version);
            Stdlib.Hashtbl.remove(optimistic, id);
          }
        }
      | None => ()
      };
    /* Event-time evaluation of the next model (and, best-effort, its
       view for the optimistic entry). `Skip: the update was a no-op, so
       neither commit nor store — without this, the click the browser
       fires after every drag (and any handler returning the model
       unchanged) would pollute history with identity steps. A committing
       no-op still flushes when transient updates left the entry dirty. */
    let next_model =
      switch (MvuShape.safe_evaluate(def_elab)) {
      | Error(e) => `Error("definition error: " ++ e)
      | Ok(record) =>
        switch (record_field(record, "update", 1)) {
        | None => `Error("definition is missing update")
        | Some(update_fn) =>
          let applied =
            ap(
              Forward,
              update_fn,
              IdTagged.FreshGrammar.Exp.tuple([base, action]),
            );
          switch (MvuShape.safe_evaluate(applied)) {
          | Error(e) => `Error("update error: " ++ e)
          | Ok(new_model)
              when Poly.equal(commit_decision(new_model), `Ephemeral) =>
            /* The model carries a closure, so it cannot live in the
               syntax tree. Degrade gracefully instead of wedging: keep
               the widget running off the optimistic entry and skip the
               syntax commit (including the redex — its value could not
               persist either). Warned once; undo/external edits drop
               the ephemeral state. */
            warn_ephemeral(~id, ~ll_name);
            store_entry(new_model, record, ~committed=None);
            `Ephemeral;
          | Ok(new_model) =>
            let unchanged =
              String.equal(
                squish(print_term(new_model)),
                squish(print_term(base)),
              );
            let dirty_prior =
              switch (Stdlib.Hashtbl.find_opt(optimistic, id)) {
              | Some(e) => e.opt_dirty
              | None => false
              };
            if (unchanged
                && (Poly.equal(gesture, HazelDOM.Transient) || !dirty_prior)) {
              `Skip;
            } else {
              let committed =
                switch (redex) {
                | Some(r) => r
                | None => new_model
                };
              store_entry(new_model, record, ~committed=Some(committed));
              `Ok(committed);
            };
          };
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
    | (Commit, `Ok(committed)) => commit_model(committed)
    | (Commit, `Error(_)) when Option.is_some(redex) =>
      /* The redex commit does not need the event-time evaluation to have
         succeeded (e.g. a definition that is not closed still works via
         the program's own evaluation). */
      commit_model(Option.value_exn(redex))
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
     commit, the syntax model is briefly an unevaluated update-transition
     that the render-time fallback cannot resolve (its ^name reference is
     free in the builtin env), so until the main evaluation delivers a
     fresh sample the view would flash an error. Instead, show the last
     good render, dimmed and inert (its handlers close over the stale
     model, so letting clicks through could silently drop the in-flight
     edit). Display-only cache; entries overwrite on every successful
     render. */
  let last_good_view: Stdlib.Hashtbl.t(Id.t, Node.t) =
    Stdlib.Hashtbl.create(16);

  let user_view =
      (
        ~id: Id.t,
        ~print_term: TermBase.Exp.t => string,
        ~ll_name: string,
        ~view_takes_ctx: bool,
        ~def_elab: TermBase.Exp.t,
        ~model: TermBase.Exp.t,
        ~model_value: option(TermBase.Exp.t),
        ~commit_model: TermBase.Exp.t => Ui_effect.t(unit),
        ~repaint: unit => Ui_effect.t(unit),
        ~view_term: TermBase.Exp.t => Node.t,
        ~live: option(TermBase.Exp.t),
      )
      : Node.t => {
    let err = msg =>
      switch (Stdlib.Hashtbl.find_opt(last_good_view, id)) {
      | Some(node) =>
        Node.div(~attrs=[Attr.classes(["livelit-pending"])], [node])
      | None =>
        Node.div(
          ~attrs=[Attr.classes(["livelit-user-error"])],
          [Node.text(msg)],
        )
      };
    let ok = (node: Node.t): Node.t => {
      Stdlib.Hashtbl.replace(last_good_view, id, node);
      node;
    };
    let seed = (~model, ~model_value): HazelDOM.t => {
      inject:
        event_inject(
          ~id,
          ~print_term,
          ~ll_name,
          ~view_takes_ctx,
          ~def_elab,
          ~model,
          ~model_value,
          ~commit_model,
          ~repaint,
        ),
      view_term,
      commit: HazelDOM.State,
    };
    /* Optimistic entry: render it (interactive, full brightness) until
       the authoritative sample content-converges with it or the syntax
       model stops matching what we committed (external edit / undo). */
    let opt =
      switch (Stdlib.Hashtbl.find_opt(optimistic, id)) {
      | None => None
      | Some(entry) =>
        /* An ephemeral entry never converges: no commit is in flight, so
           the sample forever reflects the stale syntax — yielding to it
           would silently revert the state. */
        let converged =
          !entry.opt_ephemeral
          && (
            switch (live) {
            | Some(l) => Exp.fast_equal(l, entry.opt_html)
            | None => false
            }
          );
        let model_print = squish(print_term(model));
        let idx = {
          let rec find = (i, xs) =>
            switch (xs) {
            | [] => None
            | [x, ..._] when String.equal(x, model_print) => Some(i)
            | [_, ...rest] => find(i + 1, rest)
            };
          find(0, entry.opt_outstanding);
        };
        let drop = () => {
          incr(optimistic_version);
          Stdlib.Hashtbl.remove(optimistic, id);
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
    switch (opt, live) {
    | (Some(entry), _) =>
      ok(
        HazelDOM.go(
          seed(~model=entry.opt_model, ~model_value=Some(entry.opt_model)),
          entry.opt_html,
        ),
      )
    | (None, Some(html)) =>
      ok(HazelDOM.go(seed(~model, ~model_value), html))
    | (None, None) =>
      let ap = IdTagged.FreshGrammar.Exp.ap;
      switch (MvuShape.safe_evaluate(def_elab)) {
      | Error(e) => err("livelit definition error: " ++ e)
      | Ok(record) =>
        switch (record_field(record, "view", 2)) {
        | None => err("livelit definition is missing view")
        | Some(view_fn) =>
          switch (
            MvuShape.safe_evaluate(
              ap(
                Forward,
                view_fn,
                view_arg(~takes_ctx=view_takes_ctx, model),
              ),
            )
          ) {
          | Error(e) => err("livelit view error: " ++ e)
          | Ok(html)
              when MvuShape.is_html(html) && MvuShape.is_settled(html) =>
            ok(HazelDOM.go(seed(~model, ~model_value), html))
          /* stuck: a committed update still evaluating (its ^name is free
             here) draws as the last good view, pending */
          | Ok(_) => err("livelit view did not produce HTML")
          }
        }
      };
    };
  };

  let view =
      ({ info, parent, local_quiet, view_seg, _ }: View.args(model, action)) => {
    let ctx =
      switch (info.statics) {
      | Some(InfoExp(exp)) => exp.ctx
      | _ => Ctx.empty
      };

    let node =
      switch (get_model(info)) {
      | Some((ll_name, model)) =>
        let ll = Ctx.lookup_livelit(ctx, ll_name);

        /* Write an updated model back into the Ap's argument position */
        let commit_model = (new_model: TermBase.Exp.t) => {
          let updated_segment =
            info.utility.lift_syntax(
              ~inline=true,
              replace_model_term(new_model),
              info.syntax,
            );
          switch (updated_segment) {
          | Some(s) => parent(SetSyntax(s))
          | None =>
            print_endline("Warning - LivelitProj.view: lift_syntax failed");
            Ui_effect.Ignore;
          };
        };

        switch (ll) {
        | Some({ user_def: Some(def_elab), view_takes_ctx, _ }) =>
          let view_term = term =>
            Exp(term)
            |> info.utility.term_to_seg(~inline=true)
            |> view_seg(~background=false, Exp);
          let model_value =
            Option.bind(
              info.dynamics_at(Exp.rep_id(model)),
              ~f=latest_value,
            );
          Node.div(
            ~attrs=[
              Attr.classes([ll_name, "user-livelit"]),
              Attr.id(Id.cls(info.id)),
            ],
            [
              user_view(
                ~id=info.id,
                ~ll_name,
                ~view_takes_ctx,
                ~print_term=
                  term =>
                    /* Model terms contain no projectors or refractors, so
                       trivial handlers suffice (the real ones live above
                       this module in the dependency order). */
                    Segment.to_string(
                      ~refractor_seg_to_seg=(rs, seg) => (rs, seg),
                      ~projector_to_segment=_ => [],
                      info.utility.term_to_seg(~inline=true, Exp(term)),
                    ),
                ~def_elab,
                ~model,
                ~model_value,
                ~commit_model,
                /* Non-historic Layout-level no-op: repaints the frame so a
                   transient (drag) update becomes visible without an edit. */
                ~repaint=() => local_quiet(),
                ~view_term,
                ~live=live_html(info),
              ),
            ],
          );
        | Some(ll) =>
          let action_callback = (action: LivelitCtx.action_exp) =>
            commit_model(ll.update(action, model));

          let list_contents = ll.view(model, action_callback);
          Node.div(
            ~attrs=[
              Attr.class_(ll_name),
              Attr.id(Id.cls(info.id)),
              /* keep keys typed into the livelit's own controls out of the editor */
              Attr.on_keydown_js_of_ocaml(_ => Effect.Stop_propagation),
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

    View.mk(node);
  };
};
