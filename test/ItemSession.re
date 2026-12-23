open Util;
open Haz3lcore;
open Language;
open Poly;
module Code = Web.CodeWithStatics;

/* An editing session as the editor runs it: each action goes through
   CodeEditable.Update.update and CodeWithStatics.Update.calculate with
   per-item statics (Scratch mode's), so the parse, layout, completion,
   statics and request caches go from step to step as they do in the app.
   Undo and redo restore a snapshot of the zipper with the live editor's
   caches, as History and Page.carry_over do */

type t = {
  root: Sort.t,
  model: Code.Model.t,
  undo: list(Editor.Model.state),
  redo: list(Editor.Model.state),
};

/* the app's own settings, with the elaboration the request needs; no
   animation, which needs a browser */
let settings: Web.Settings.t = {
  ...Web.Settings.Model.init,
  core: {
    ...Web.Settings.Model.init.core,
    flip_animations: false,
  },
};

/* sparse normalization that differed from the global pass, in the step
   being taken */
let normalized: ref(list(LayerCheck.diff)) = ref([]);

/* [f] with every sparse regroup compared to the global pass, differences
   collected rather than raised, and without the runner's statics check,
   which raises at the first */
let watched = (f: unit => 'a): 'a => {
  let saved = Zipper.normalize_check^;
  let after_calc = DefStatics.after_calc^;
  DefStatics.after_calc := None;
  Zipper.normalize_check :=
    Some(
      (d, z, root) =>
        switch (NormalizeCheck.check(d, z, root)) {
        | z => z
        | exception (Failure(why)) =>
          normalized := [(Normalize, why), ...normalized^];
          Zipper.remold_regrout_sparse(d, z, ~root);
        },
    );
  Exn.protect(
    ~f,
    ~finally=() => {
      Zipper.normalize_check := saved;
      DefStatics.after_calc := after_calc;
    },
  );
};

/* the statics analyzed now, not after the typing debounce */
let calculate = (~is_edited, model: Code.Model.t): Code.Model.t =>
  Code.Update.calculate(
    ~settings=settings.core,
    ~is_edited,
    ~statics_mode=is_edited ? Force : Normal,
    ~compositional=true,
    ~stitch=Fn.id,
    ~dynamics=Dynamics.Map.empty,
    ~is_dynamic_term=false,
    model,
  );

/* no session starts from another's analyses */
let forget = () => {
  MakeTerm.Incr.last := None;
  MakeTerm.Incr.term_cache := None;
  /* DefStatics keeps the last 8 documents: eight others push them out */
  for (_ in 1 to 8) {
    ignore(
      DefStatics.calc_auto(~settings=settings.core, Exp.fresh(EmptyHole)),
    );
  };
  Test_EvalPieces.fresh_worker();
};

let of_zipper = (~root: Sort.t, z: Zipper.t): t => {
  forget();
  {
    root,
    model:
      calculate(~is_edited=true, Code.Model.mk(Editor.Model.mk(~root, z))),
    undo: [],
    redo: [],
  };
};

let load = (~root: Sort.t, src: string): t =>
  of_zipper(~root, Zipper.unzip(CorpusUtil.seg_of(~root, src)));

/* [s] as if just loaded, but for its undo and redo */
let afresh = (s: t): t => {
  ...s,
  model: of_zipper(~root=s.root, s.model.editor.state.zipper).model,
};

let zipper = (s: t): Zipper.t => s.model.editor.state.zipper;

/* the program's text, a hole as `?`, one character per column */
let text = (s: t): string =>
  Printer.of_segment(
    ~holes="?",
    ~concave_holes="~",
    Zipper.unselect_and_zip(~erase_buffer=true, zipper(s)),
  );

/* [a] performed, or None if the editor refuses it */
let act = (a: Action.t, s: t): option(t) =>
  switch (Web.CodeEditable.Update.update(~settings, Perform(a), s.model)) {
  | u =>
    let model = calculate(~is_edited=u.is_edit, u.model);
    Some(
      u.historic
        ? {
          ...s,
          model,
          undo: [s.model.editor.state, ...s.undo],
          redo: [],
        }
        : {
          ...s,
          model,
        },
    );
  | exception (Action.Failure.Exception(_)) => None
  };

let acts = (actions: list(Action.t), s: t): t =>
  List.fold_left(
    ~f=(s, a) => Option.value(act(a, s), ~default=s),
    ~init=s,
    actions,
  );

let restore = (state: Editor.Model.state, s: t): Code.Model.t =>
  calculate(
    ~is_edited=true,
    {
      ...s.model,
      editor: {
        ...s.model.editor,
        state,
        syntax:
          CachedSyntax.with_caches_of(
            ~from=s.model.editor.syntax,
            CachedSyntax.mark_old(
              CachedSyntax.init(~root=s.root, Zipper.init()),
            ),
          ),
      },
    },
  );

let undo = (s: t): option(t) =>
  switch (s.undo) {
  | [] => None
  | [state, ...undo] =>
    Some({
      ...s,
      model: restore(state, s),
      undo,
      redo: [s.model.editor.state, ...s.redo],
    })
  };

let redo = (s: t): option(t) =>
  switch (s.redo) {
  | [] => None
  | [state, ...redo] =>
    Some({
      ...s,
      model: restore(state, s),
      redo,
      undo: [s.model.editor.state, ...s.undo],
    })
  };

/* the point [i] characters into [src] */
let point_at = (src: string, i: int): Point.t => {
  let before = String.prefix(src, i);
  let row = String.count(before, ~f=Char.equal('\n'));
  let col =
    switch (String.rindex(before, '\n')) {
    | Some(nl) => i - nl - 1
    | None => i
    };
  {
    row,
    col,
  };
};

let is_word = c => Char.is_alphanum(c) || Char.equal(c, '_');

/* the one stretch where [now] differs from [goal]: its start and end in
   [now], and what stands there in [goal]. Whole tokens, as a selection
   replaced by a paste has them */
let hunk = (now: string, goal: string): (int, int, string) => {
  let (n, m) = (String.length(now), String.length(goal));
  let rec pre = i =>
    i < n && i < m && Char.equal(now.[i], goal.[i]) ? pre(i + 1) : i;
  let p = pre(0);
  /* back to a token's start */
  let rec back = i =>
    i > 0
    && is_word(now.[i - 1])
    && (i < n && is_word(now.[i]) || i < m && is_word(goal.[i]))
      ? back(i - 1) : i;
  let p = back(p);
  let rec post = k =>
    k < n - p && k < m - p && Char.equal(now.[n - 1 - k], goal.[m - 1 - k])
      ? post(k + 1) : k;
  let q = post(0);
  let rec fwd = q =>
    q > 0
    && is_word(now.[n - q])
    && (
      n
      - q > 0
      && is_word(now.[n - q - 1])
      || m
      - q > 0
      && is_word(goal.[m - q - 1])
    )
      ? fwd(q - 1) : q;
  let q = fwd(q);
  (p, n - q, String.sub(goal, ~pos=p, ~len=m - q - p));
};

/* the actions that make [now] read [goal] */
let toward = (now: string, goal: string): list(Action.t) =>
  if (String.equal(now, goal)) {
    [];
  } else {
    let (lo, hi, put) = hunk(now, goal);
    let select: list(Action.t) =
      lo == hi
        ? [Move(Point(point_at(now, lo), None))]
        : [Select(PointToPoint((point_at(now, lo), point_at(now, hi))))];
    select
    @ (
      String.is_empty(put)
        ? [Destruct(Local(Left, ByChar))] : [Paste(put)]
    );
  };

let write = (goal: string, s: t): t => acts(toward(text(s), goal), s);

/* ---- what is kept against what is computed from nothing ---- */

let selected_ids = (s: t): list(Id.t) =>
  Selection.is_buffer(zipper(s).selection)
    ? s.model.editor.syntax.selection_ids : [];

/* every layer of the state [s]. [~eval]: also evaluate both requests */
let check = (~eval=false, s: t): list(LayerCheck.diff) => {
  let regrouped = normalized^;
  normalized := [];
  let { editor, statics: st, _ }: Code.Model.t = s.model;
  let root = s.root;
  let kept =
    switch (st.completion, DefStatics.cached(st.term)) {
    | (Some({ source, completed }), Some(ds)) =>
      /* the last analysis but for a refresh the editor hasn't taken yet */
      LayerCheck.completion(~root, source)
      @ LayerCheck.term(~root, ~source, ~completed, st.term)
      @ LayerCheck.statics(
          ~settings=settings.core,
          {
            ...ds,
            merged: st.info_map,
          },
        )
    | (None, _)
    | (_, None) => [(Infos, "no analysis kept")]
    };
  regrouped
  @ kept
  @ LayerCheck.record(~root, editor.syntax)
  @ LayerCheck.layout(editor.syntax)
  @ LayerCheck.view(
      ~buffer_ids=selected_ids(s),
      ~info_map=st.info_map,
      editor.syntax,
    )
  @ LayerCheck.request(~eval, st);
};
