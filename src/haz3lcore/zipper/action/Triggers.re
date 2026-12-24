open Zipper;
open Util;
open OptUtil.Syntax;

/* Syntax replacement operations to automatically run after insertion */

/* A trigger is written `^^kind` or `^^kind_opt`: the base name picks the
   projector kind, the option after `_` a non-default model (`^^probe_table`
   = a probe with the table renderer active). Token owns the `^^` prefix and
   the `_` split, so this takes a BARE kind name. Refractors are the
   additive-decoration kinds (probe, statics); other kinds answer None.
     "probe"                ==> Some(Probe)
     "slider"               ==> None  (a projector kind, not a refractor)
     "probe_table" / "nope" ==> None  (not a kind name) */
let refractor_kind_of_name = (name: string): option(ProjectorCore.Kind.t) =>
  ProjectorCore.Kind.of_name_opt(name)
  |> Option.filter(~f=ProjectorCore.Kind.is_refractor);

/* Same, for a whole trigger token; None when it is not a trigger at all.
   A `_sidebar` placement suffix names a DOCKED PROJECTOR PIECE — refractor
   entries carry no placement — so those belong to expand_projector's
   projector arm and answer None here. */
let refractor_kind_of_token = (s: string): option(ProjectorCore.Kind.t) =>
  switch (Token.of_projector_invoke_parts(s)) {
  | Some((body, Inline)) =>
    refractor_kind_of_name(fst(Token.split_invoke_opt(body)))
  | Some((_, Sidebar))
  | None => None
  };

/* Is this whole token a refractor trigger (e.g. "^^statics", "^^probe")?
   "^^probe" / "^^probe_table" ==> true
   "^^slider" / "let" / "^^"   ==> false */
let is_refractor_trigger = (s: string): bool =>
  Option.is_some(refractor_kind_of_token(s));

/* Parse a refractor trigger name to get the kind. Partial: only valid on
   strings is_refractor_trigger accepts.
     "^^probe" / "^^probe_table" ==> Probe */
let of_refractor_trigger = (s: string): ProjectorCore.Kind.t =>
  Option.value_exn(refractor_kind_of_token(s));

let refractor_model_of_opt =
    (kind: ProjectorCore.Kind.t, opt: string): option(string) =>
  switch (kind) {
  | Probe => ProbeProj.model_string_for_renderer(opt)
  /* Only probes have renderer options. */
  | Fold
  | Statics
  | Checkbox
  | Slider
  | SliderF
  | Card
  | Livelit
  | TextArea
  | Table
  | Csv
  | Keybinding
  | HTML
  | Color => None
  };

let refractor_opt_of_model =
    (kind: ProjectorCore.Kind.t, model: string): option(string) =>
  switch (kind) {
  | Probe => ProbeProj.renderer_of_model_string(model)
  | Fold
  | Statics
  | Checkbox
  | Slider
  | SliderF
  | Card
  | Livelit
  | TextArea
  | Table
  | Csv
  | Keybinding
  | HTML
  | Color => None
  };

/* Full-token parse: kind plus the model its option selects (if any).
   Used by trigger expansion and by text-slide loading. The model is the
   serialized projector model, not the option name that picked it.
     "^^probe"       ==> Some((Probe, None))
     "^^probe_table" ==> Some((Probe, Some("((active_renderer(...)))"))) */
let refractor_of_invoke_token =
    (token: string): option((ProjectorCore.Kind.t, option(string))) => {
  /* one strip-and-split for both halves, rather than re-parsing the
     token once for the kind and again for the option */
  let* (body, placement) = Token.of_projector_invoke_parts(token);
  let (name, opt) = Token.split_invoke_opt(body);
  let+ kind =
    switch (placement) {
    | Inline => refractor_kind_of_name(name)
    /* docked: a projector piece, not a refractor (see refractor_kind_of_token) */
    | Sidebar => None
    };
  (kind, Option.bind(opt, ~f=refractor_model_of_opt(kind)));
};

let exp_to_seg =
  ExpToSegment.exp_to_segment(
    ~settings=
      ExpToSegment.Settings.of_core(~inline=true, Language.CoreSettings.on),
  );

let invoked_projector = (name: string, syntax: Segment.t): option(Piece.t) => {
  let show_syntax = Token.of_projector_invoke_show_syntax(name);
  let* (name, placement) = Token.of_projector_invoke_parts(name);
  let kind = ProjectorCore.Kind.of_name(name);
  /* Statics haven't run yet at trigger time, so we pass the empty
   * elaborated expression. This means elaborate_syntax projectors
   * will fall back to the raw syntax path, which is correct —
   * elaboration happens on the next statics cycle after init. */
  ProjectorPerform.init(
    kind,
    syntax,
    ~placement,
    ~show_syntax,
    ~elaborated=CachedStatics.empty.elaborated,
  );
};

/* Re-pin the refractor triggers a ~collect_refractors parse consumed from
   the source. FastParse reports (id, verbatim token) but stays below the
   action layer, so the token is parsed back into a kind here. Shared by
   every fast-first parse: text-slide loading and paste. */
let apply_refractors = (refractors: list((Id.t, string)), z: t): t =>
  List.fold_left(
    ~f=
      (z, (id, trigger)) =>
        switch (refractor_of_invoke_token(trigger)) {
        | Some((kind, model)) => ZipperBase.add_manual(~model?, id, kind, z)
        | None => z
        },
    ~init=z,
    refractors,
  );

/* nt is a single-token tile whose token satisfies is_invoke_tok */
let is_invoke_tile = (is_invoke_tok: Token.t => bool, nt: Tile.t): bool =>
  Tile.arity(nt) == 1 && is_invoke_tok(Tile.token(nt, 0));

let expand_projector = (z: t): option(t) => {
  switch (z.relatives.siblings |> fst |> List.rev) {
  | [Tile({ children: [syntax], _ } as parens), Tile(nt), ...rest]
      when
        Tile.is_paren_shaped(parens)
        && is_invoke_tile(is_refractor_trigger, nt) =>
    /* Left siblings are stored as [oldest, ..., newest]. After List.rev we have
     * [newest(parens), ^^refractor, ...rest] where rest is [third_newest, ..., oldest].
     * We want syntax in the newest position: [oldest, ..., third_newest, syntax...] */
    let (kind, model) =
      Option.value_or_thunk(
        refractor_of_invoke_token(Tile.token(nt, 0)), ~default=() =>
        (of_refractor_trigger(Tile.token(nt, 0)), None)
      );
    Zipper.update_siblings(((_, r)) => (List.rev(rest) @ syntax, r), z)
    |> Zipper.add_manual(
         ~model?,
         Segment.root_id(Segment.skel(syntax), syntax),
         kind,
       )
    |> Option.some;

  | [Tile({ children: [syntax], _ } as parens), Tile(nt), ...rest]
      when
        Tile.is_paren_shaped(parens)
        && is_invoke_tile(Token.is_projector_invoke, nt) =>
    let+ piece = invoked_projector(Tile.token(nt, 0), syntax);
    Zipper.update_siblings(
      ((_, r)) => ([piece, ...rest] |> List.rev, r),
      z,
    );
  /* Special case for reparsing of projectors placed on holes */
  | [Tile(ht), Tile(nt), ...rest]
      when
        Tile.is_empty_tuple_shaped(ht)
        && is_invoke_tile(Token.is_projector_invoke, nt) =>
    let+ piece =
      invoked_projector(Tile.token(nt, 0), [Piece.mk_grout(Convex)]);
    Zipper.update_siblings(
      ((_, r)) => ([piece, ...rest] |> List.rev, r),
      z,
    );
  | _ => None
  };
};

let refractor_to_invoke =
    (
      ~model: option(string)=?,
      ~placement=ProjectorCore.Placement.Inline,
      ~show_syntax=false,
      kind: ProjectorCore.Kind.t,
      seg: Segment.t,
    )
    : Segment.t => {
  let opt = Option.bind(model, ~f=refractor_opt_of_model(kind));
  [
    Piece.mk_tile(
      Form.classify_label(
        Exp,
        [Token.mk_projector_invoke(~opt?, ~placement, ~show_syntax, kind)],
      ),
      [],
    ),
    Piece.mk_tile((Form.Compound(Ap), Sort.Exp), [seg]),
  ];
};

/* Text-only version using Unicode brackets for CLI output.
 * Only wraps probes, not other projector kinds. */
let refractor_to_invoke_text =
    (kind: ProjectorCore.Kind.t, seg: Segment.t): Segment.t =>
  switch (kind) {
  | Probe =>
    [Piece.mk_tile((Form.Tok(Token.probe_start), Sort.Any), []), ...seg]
    @ [Piece.mk_tile((Form.Tok(Token.probe_end), Sort.Any), [])]
  | Fold
  | Statics
  | Checkbox
  | Slider
  | SliderF
  | Card
  | Livelit
  | TextArea
  | Table
  | Csv
  | Keybinding
  | HTML
  | Color => refractor_to_invoke(kind, seg)
  };

/* No unparenthesize here. Projecting no longer wraps the content in
   parens -- a single convex piece is taken as-is (ProjectorPerform
   SetSyntax) -- so stripping a paren layer on the way back out would
   eat the author's own parens instead of one we added. `^^fold((Int,
   String))` came back as `^^fold(Int, String)`. */
let projector_to_invoke = (pr: Base.projector): Segment.t =>
  refractor_to_invoke(
    ~placement=pr.placement,
    ~show_syntax=pr.show_syntax,
    pr.kind,
    Segment.close_splices(pr.syntax),
  );

let expand_livelit = (~ctx, z: t): option(t) =>
  switch (z.relatives.siblings |> fst |> List.rev) {
  | [Secondary({ content: Whitespace(w), _ }), Tile(lt), ..._]
      when
        Tile.arity(lt) == 1
        && Token.is_livelit(Tile.token(lt, 0))
        && String.equal(w, Token.space) =>
    let t = Tile.token(lt, 0);
    let* ll = Language.Ctx.lookup_livelit(ctx, Token.parse_livelit(t));
    /* A user livelit's init is a command (Sec. 3.2.1): perform it, so the
       new use starts with the model it answers and the splices it made.
       A builtin's model_default is already a model. */
    let model =
      switch (ll.user_def) {
      | Some(def_elab) =>
        switch (UpdateCmdRunner.init_model(def_elab)) {
        | Ok(m) => m
        | Error(e) =>
          print_endline("Triggers: livelit init failed: " ++ e);
          Language.IdTagged.FreshGrammar.Exp.empty_hole();
        }
      | None => ll.model_default
      };
    let seg = exp_to_seg(model);
    let seg =
      switch (model) {
      | { term: Tuple(_), _ } => Segment.unparenthesize(seg)
      | _ => seg
      };
    let (l, _space) = ListUtil.split_last(fst(z.relatives.siblings));
    let (l, name) = ListUtil.split_last(l);
    let seg = [name, Piece.mk_tile((Form.Compound(Ap), Sort.Exp), [seg])];
    /* No statics available at trigger time; empty elaborated is fine
     * since Livelit has elaborate_syntax=false. */
    let+ pr =
      ProjectorPerform.init(
        Livelit,
        seg,
        ~elaborated=CachedStatics.empty.elaborated,
      );
    Zipper.update_siblings(((_, r)) => (l @ [pr], r), z);
  | _ => None
  };

/* This is a wrapper intended to effectuate after-insertion conditional
 * operations. This is done here as opposed to in Perform in order to
 * reflect operations we want performed by the parser, which uses
 * Insert.go as its primary driver. Triggers should be zipper to zipper
 * functions which conditionally perform a syntax operation which may
 * (or may not) take caret position into account. Morally these should
 * be mutually exclusive; otherwise the order below is load-bearing. */
let insert = (~ci: option(Language.Info.t), z: t): t => {
  let ctx =
    Option.value_map(
      ci,
      ~default=Language.Ctx.empty,
      ~f=Language.Info.ctx_of,
    );
  let triggers = [expand_projector, expand_livelit(~ctx)];
  List.fold_left(
    ~f=(z, f) => Option.value(f(z), ~default=z),
    ~init=z,
    triggers,
  );
};

/* These are just alternate conditional deletion logic. */
let destruct = (z: t): option(t) =>
  switch (z.relatives.siblings |> fst |> List.last) {
  | Some(Projector({ syntax, kind, _ })) =>
    let (l, _) = ListUtil.split_last(fst(z.relatives.siblings));
    let last =
      switch (kind, syntax) {
      | (Livelit, [Tile({ children: [[name, ..._]], _ }), ..._]) => [
          name,
        ]
      /* Dissolve splices back into their contents (as the right-click
       * remove path does): bare Splice pieces must not leak into the
       * main editor, where they render zero-width. */
      | _ => ProjectorPerform.unsplice_segment(syntax)
      };
    Some(Zipper.update_siblings(((_, r)) => (l @ last, r), z));
  | _ => None
  };

/* Parameterized version: takes a wrapper function for customizing output */
let refractor_seg_to_seg_with =
    (
      ~wrapper: (Refractor.entry, Segment.t) => Segment.t,
      refractors: Zipper.Refractor.RefractorList.t,
      seg: Segment.t,
    )
    : (Zipper.Refractor.RefractorList.t, Segment.t) => {
  /* This function transforms a segment by wrapping terms that have refractors
   * with their invocation syntax (e.g., ^^probe(...)).
   *
   * Key insight: We recursively process ALL child skeletons (including those
   * inside compound operator Abas), interleaving their results with slices
   * from the original segment to preserve Secondary (whitespace/comments).
   *
   * The Aba structure for a compound operator like `let x = 1 in`:
   *   ([let_idx, eq_idx, in_idx], [pat_skel, def_skel])
   * The children between delimiters must be recursively processed. */

  /* Slices and ends in constant time. A program's top level is one long
   * `let ... in` chain (a right-nested Pre), and slicing the list from its
   * head (ListUtil.sublist), or taking a child's range (Skel.range, which
   * walks both ends down the chain), at every node of it made printing a
   * program with refractors quadratic in its top-level items: about a
   * second of the autosave on the Livelit Playground's Full Body slide. */
  let pieces = Array.of_list(seg);
  let slice = ((i, j)) =>
    i < 0 || j > Array.length(pieces) || i > j
      ? raise(Invalid_argument("refractor_seg_to_seg_with: slice"))
      : Array.to_list(Array.sub(pieces, ~pos=i, ~len=j - i));
  let rec first = (skel: Skel.t): int =>
    switch (skel) {
    | Op(root)
    | Pre(root, _) => Aba.first_a(root)
    | Post(skel, _)
    | Bin(skel, _, _) => first(skel)
    };
  let rec last = (skel: Skel.t): int =>
    switch (skel) {
    | Op(root)
    | Post(_, root) => Aba.last_a(root)
    | Pre(_, skel)
    | Bin(_, _, skel) => last(skel)
    };
  /* Process an Aba root, returning segment from first_a to last_a (inclusive).
   * Recursively processes all child skeletons in the Aba. */
  let rec go_aba =
          (map: Zipper.Refractor.RefractorList.t, root: Skel.root)
          : (Zipper.Refractor.RefractorList.t, Segment.t) => {
    let indices = Aba.get_as(root);
    let children = Aba.get_bs(root);
    switch (indices, children) {
    | ([single_idx], []) =>
      /* Atomic operator: just slice around this single index */
      (map, slice((single_idx, single_idx + 1)))
    | ([first_idx, ...rest_indices], children) =>
      /* Compound operator: interleave index slices with processed children.
       * For indices [i0, i1, i2] and children [c0, c1]:
       *   slice(i0, c0_start) @ go(c0) @ slice(c0_end+1, i1) @
       *   slice(i1, c1_start) @ go(c1) @ slice(c1_end+1, i2) @ slice(i2, i2+1) */
      let rec go_interleave =
              (
                map: Zipper.Refractor.RefractorList.t,
                prev_idx: int,
                indices: list(int),
                children: list(Skel.t),
              )
              : (Zipper.Refractor.RefractorList.t, Segment.t) =>
        switch (indices, children) {
        | ([], []) =>
          /* After last index: include slice for the final token */
          (map, slice((prev_idx, prev_idx + 1)))
        | ([next_idx, ...rest_indices], [child, ...rest_children]) =>
          /* Process: slice from prev token to child, then child, then continue */
          let (child_start, child_end) = (first(child), last(child));
          let before_child = slice((prev_idx, child_start));
          let (map, child_result) = go(map, child);
          let after_child = slice((child_end + 1, next_idx));
          let (map, rest_result) =
            go_interleave(map, next_idx, rest_indices, rest_children);
          (map, before_child @ child_result @ after_child @ rest_result);
        | _ => failwith("Aba invariant violated: indices/children mismatch")
        };
      go_interleave(map, first_idx, rest_indices, children);
    | ([], _) => failwith("Aba invariant violated: empty indices")
    };
  }
  and go =
      (map: Zipper.Refractor.RefractorList.t, skel: Skel.t)
      : (Zipper.Refractor.RefractorList.t, Segment.t) => {
    let (map, result) =
      switch (skel) {
      | Op(root) =>
        /* Operator (may be compound like tuple): process the Aba */
        go_aba(map, root)

      | Pre(root, child) =>
        /* Prefix operator: root Aba comes before the trailing child */
        let root_indices = Aba.get_as(root);
        let root_end = List.last_exn(root_indices);
        let child_start = first(child);

        let (map, root_result) = go_aba(map, root);
        let between = slice((root_end + 1, child_start));
        let (map, child_result) = go(map, child);

        (map, root_result @ between @ child_result);

      | Post(child, root) =>
        /* Postfix operator: child comes before root Aba */
        let child_end = last(child);
        let root_indices = Aba.get_as(root);
        let root_start = List.hd_exn(root_indices);

        let (map, child_result) = go(map, child);
        let between = slice((child_end + 1, root_start));
        let (map, root_result) = go_aba(map, root);

        (map, child_result @ between @ root_result);

      | Bin(left, root, right) =>
        /* Binary operator: left @ (root Aba) @ right */
        let left_end = last(left);
        let right_start = first(right);
        let root_indices = Aba.get_as(root);
        let root_start = List.hd_exn(root_indices);
        let root_end = List.last_exn(root_indices);

        let (map, left_result) = go(map, left);
        let before_root = slice((left_end + 1, root_start));
        let (map, root_result) = go_aba(map, root);
        let after_root = slice((root_end + 1, right_start));
        let (map, right_result) = go(map, right);

        (
          map,
          left_result @ before_root @ root_result @ after_root @ right_result,
        );
      };

    /* Check if this term needs to be wrapped with a refractor invocation */
    let root_id = Piece.id(pieces[Aba.first_a(Skel.root(skel))]);
    switch (List.Assoc.find(map, root_id, ~equal=Id.equal)) {
    | Some(entry) => (
        List.Assoc.remove(map, root_id, ~equal=Id.equal),
        wrapper(entry, result),
      )
    | None => (map, result)
    };
  };

  /* A term is wrapped only when its root piece, a piece at this level, is
   * a refractor's: so with none of them here there is nothing to do, and
   * no skeleton to build. (Printing recurses into every nested segment,
   * passing the refractors not yet placed, so without this check each one
   * built its skeleton: most of what was left of the autosave's time.) */
  if (List.is_empty(refractors)
      || !
           List.exists(seg, ~f=p =>
             List.Assoc.mem(refractors, Piece.id(p), ~equal=Id.equal)
           )) {
    (refractors, seg);
  } else {
    /* Segment.skel throws exceptions for incomplete/malformed segments
     * (e.g., "1 +" without the right operand). In such cases, return
     * the segment unchanged. */
    try({
      let skel = Segment.skel(seg);
      let (skel_start, skel_end) = (first(skel), last(skel));
      let (map, new_seg) = go(refractors, skel);
      /* Preserve any leading/trailing Secondary (whitespace/comments) that
       * fall outside the skel range, since skel only tracks tile indices */
      let leading = slice((0, skel_start));
      let trailing = slice((skel_end + 1, Array.length(pieces)));
      (map, leading @ new_seg @ trailing);
    }) {
    | Skel.Nonconvex_segment
    | Failure(_) => (refractors, seg)
    };
  };
};

/* Standard version using ^^probe(...) syntax */
let refractor_seg_to_seg =
    (refractors: Refractor.RefractorList.t, seg: Segment.t)
    : (Refractor.RefractorList.t, Segment.t) =>
  refractor_seg_to_seg_with(
    ~wrapper=
      (entry: Refractor.entry, seg) =>
        refractor_to_invoke(~model=entry.model, entry.kind, seg),
    refractors,
    seg,
  );

/* Text-only version using Unicode brackets for CLI output */
let refractor_seg_to_seg_text =
    (refractors: Refractor.RefractorList.t, seg: Segment.t)
    : (Refractor.RefractorList.t, Segment.t) =>
  refractor_seg_to_seg_with(
    ~wrapper=
      (entry: Refractor.entry, seg) =>
        refractor_to_invoke_text(entry.kind, seg),
    refractors,
    seg,
  );
