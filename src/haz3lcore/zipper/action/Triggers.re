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

/* Same, for a whole trigger token; None when it is not a trigger at all. */
let refractor_kind_of_token = (s: string): option(ProjectorCore.Kind.t) =>
  Option.bind(Token.of_projector_invoke_base(s), ~f=refractor_kind_of_name);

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
  let* body = Token.of_projector_invoke(token);
  let (name, opt) = Token.split_invoke_opt(body);
  let+ kind = refractor_kind_of_name(name);
  (kind, Option.bind(opt, ~f=refractor_model_of_opt(kind)));
};

let exp_to_seg =
  ExpToSegment.exp_to_segment(
    ~settings={
      ...
        ExpToSegment.Settings.of_core(~inline=true, Language.CoreSettings.on),
      cut_types: false,
    },
  );

let invoked_projector = (name: string, syntax: Segment.t): option(Piece.t) => {
  let* name = Token.of_projector_invoke(name);
  let kind = ProjectorCore.Kind.of_name(name);
  /* Statics haven't run yet at trigger time, so we pass the empty
   * elaborated expression. This means elaborate_syntax projectors
   * will fall back to the raw syntax path, which is correct —
   * elaboration happens on the next statics cycle after init. */
  ProjectorPerform.init(
    kind,
    syntax,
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
    /* The outer decoration is collected last and prepended. */
    List.rev(refractors),
  );

/* nt is a single-token tile whose token satisfies is_invoke_tok */
let is_invoke_tile = (is_invoke_tok: Token.t => bool, nt: Tile.t): bool =>
  Tile.arity(nt) == 1 && is_invoke_tok(Tile.token(nt, 0));

/* A `^^probe` or the like, which goes when what it is applied to is complete:
   see expand_projector. */
let is_refractor_invoke: Tile.t => bool =
  is_invoke_tile(is_refractor_trigger);

/* Put `seg` in place of the last pieces left of the caret, of which `l` is what
 * stays. */
let replace_left = (~l: Segment.t, seg: Segment.t, z: t): t =>
  Zipper.insert_segment(
    Zipper.update_siblings(((_, r)) => (l, r), z),
    seg,
  );

/* The last key can finish either the name or the argument. At an
   opening or closing delimiter the argument can also surround the caret. */
let expand_projector = (z: t): option(t) => {
  let arg = t => Tile.is_paren_shaped(t) || Tile.is_empty_tuple_shaped(t);
  let (l, r) = z.relatives.siblings;
  let expand = (z, rest, nt, parens: Tile.t, r, side) => {
    let replace = seg =>
      Zipper.update_siblings(_ => (List.rev(rest), r), z)
      |> Zipper.replace_selected(side, seg);
    let* syntax =
      switch (parens.children) {
      | [syntax] when Tile.is_paren_shaped(parens) => Some(syntax)
      /* As one on a hole is printed, for reparsing */
      | [] when Tile.is_empty_tuple_shaped(parens) =>
        Some([Piece.mk_grout(Convex)])
      | _ => None
      };
    if (is_refractor_invoke(nt)) {
      let (kind, model) =
        Option.value_or_thunk(
          refractor_of_invoke_token(Tile.token(nt, 0)), ~default=() =>
          (of_refractor_trigger(Tile.token(nt, 0)), None)
        );
      let (id, grouped) =
        Segment.refractor_target(~left=List.rev(rest), ~right=r, syntax);
      let (id, syntax) =
        grouped
          ? (
            parens.id,
            [
              Piece.Tile({
                ...parens,
                form: Compound(Parens),
              }),
            ],
          )
          : (id, syntax);
      replace(syntax) |> Zipper.add_manual(~model?, id, kind) |> Option.some;
    } else if (is_invoke_tile(Token.is_projector_invoke, nt)) {
      let+ piece = invoked_projector(Tile.token(nt, 0), syntax);
      replace([piece]);
    } else {
      None;
    };
  };
  switch (List.rev(l), r) {
  | (rest, [Tile(nt), Tile(p), ...r])
      when
        !Zipper.equal_caret(z.caret, Outer)
        && arg(p)
        && (
          is_invoke_tile(Token.is_projector_invoke, nt)
          || is_refractor_invoke(nt)
        ) =>
    /* Completing a word in its middle leaves it on the right. */
    expand(z, rest, nt, p, r, Left)
  | ([Grout(_) as g, Tile(p), Tile(nt), ...rest], _) when arg(p) =>
    expand(z, rest, nt, p, [g, ...r], Right)
  | ([Tile(p), Tile(nt), ...rest], _) when arg(p) =>
    expand(z, rest, nt, p, r, Right)
  | ([Tile(nt), ...rest], [Tile(p), ...r]) when arg(p) =>
    expand(z, rest, nt, p, r, Left)
  | (_, _) =>
    switch (z.relatives.ancestors) {
    | [(a, (pre, suf)), ...ancestors]
        when
          (List.is_empty(l) || List.is_empty(r))
          && Form.has_label_of(a.form, Parens) =>
      switch (List.rev(pre)) {
      | [Tile(nt), ...rest] =>
        let p = Ancestor.zip(l @ r, a);
        let z = {
          ...z,
          relatives: {
            ...z.relatives,
            ancestors,
          },
        };
        expand(z, rest, nt, p, suf, List.is_empty(l) ? Left : Right);
      | _ => None
      }
    | _ => None
    }
  };
};

let refractor_to_invoke =
    (~model: option(string)=?, kind: ProjectorCore.Kind.t, seg: Segment.t)
    : Segment.t => {
  let opt_suffix =
    switch (Option.bind(model, ~f=refractor_opt_of_model(kind))) {
    | Some(opt) => "_" ++ opt
    | None => ""
    };
  [
    Piece.mk_tile(
      Form.classify_label(
        Exp,
        [Token.mk_projector_invoke(kind) ++ opt_suffix],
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
  | Color => refractor_to_invoke(kind, seg)
  };

let projector_to_invoke = (pr: Base.projector): Segment.t =>
  refractor_to_invoke(pr.kind, Piece.unparenthesize(pr.syntax));

let expand_livelit = (~ctx, z: t): option(t) =>
  switch (z.relatives.siblings |> fst |> List.rev) {
  | [space, Tile(lt), ..._]
      when
        Tile.arity(lt) == 1
        && Token.is_livelit(Tile.token(lt, 0))
        && (
          Piece.is_space(space)
          || (
            switch (space) {
            | Grout(g) => g.spaces > 0
            | _ => false
            }
          )
        ) =>
    let t = Tile.token(lt, 0);
    let* ll = Language.Ctx.lookup_livelit(ctx, Token.parse_livelit(t));
    let seg = exp_to_seg(ll.model_default);
    let seg =
      switch (ll.model_default) {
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
    replace_left(~l, [pr], z);
  | _ => None
  };

/* Conditional operations after an insertion, for the user and for the parser
 * alike (Settle.trigger). Triggers should be zipper to zipper functions which
 * conditionally perform a syntax operation which may (or may not) take caret
 * position into account. Morally these should be mutually exclusive;
 * otherwise the order below is load-bearing. */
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

/* These are just alternate conditional deletion logic, for a Backspace right
 * after a projector: any other deletes something else. */
let destruct = (z: t): option(t) =>
  switch (z.relatives.siblings |> fst |> List.last) {
  | Some(Projector({ id, syntax, kind, _ })) =>
    let (l, _) = ListUtil.split_last(fst(z.relatives.siblings));
    let last =
      switch (kind, syntax) {
      | (Livelit, Tile({ children: [[name, ..._]], _ })) => [name]
      /* Wildcard is intentional: every projector kind is matched
         explicitly in the arms below, and every non-livelit-tile syntax
         shape delegates restoration to Piece.unparenthesize. */
      | (Livelit, _) => Piece.unparenthesize(syntax)
      | (Fold, _)
      | (Probe, _)
      | (Statics, _)
      | (Checkbox, _)
      | (Slider, _)
      | (SliderF, _)
      | (Card, _)
      | (TextArea, _)
      | (Table, _)
      | (Csv, _)
      | (Keybinding, _)
      | (Color, _) => Piece.unparenthesize(syntax)
      };
    /* A probe on the projector is one on its code now. */
    replace_left(~l, last, z)
    |> ProjectorPerform.migrate_refractor(
         id,
         Segment.root_id(Segment.skel(last), last),
       )
    |> Option.some;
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
      (map, ListUtil.sublist((single_idx, single_idx + 1), seg))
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
          (map, ListUtil.sublist((prev_idx, prev_idx + 1), seg))
        | ([next_idx, ...rest_indices], [child, ...rest_children]) =>
          /* Process: slice from prev token to child, then child, then continue */
          let (child_start, child_end) = Skel.range(child);
          let before_child = ListUtil.sublist((prev_idx, child_start), seg);
          let (map, child_result) = go(map, child);
          let after_child = ListUtil.sublist((child_end + 1, next_idx), seg);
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
        let (child_start, _) = Skel.range(child);

        let (map, root_result) = go_aba(map, root);
        let between = ListUtil.sublist((root_end + 1, child_start), seg);
        let (map, child_result) = go(map, child);

        (map, root_result @ between @ child_result);

      | Post(child, root) =>
        /* Postfix operator: child comes before root Aba */
        let (_, child_end) = Skel.range(child);
        let root_indices = Aba.get_as(root);
        let root_start = List.hd_exn(root_indices);

        let (map, child_result) = go(map, child);
        let between = ListUtil.sublist((child_end + 1, root_start), seg);
        let (map, root_result) = go_aba(map, root);

        (map, child_result @ between @ root_result);

      | Bin(left, root, right) =>
        /* Binary operator: left @ (root Aba) @ right */
        let (_, left_end) = Skel.range(left);
        let (right_start, _) = Skel.range(right);
        let root_indices = Aba.get_as(root);
        let root_start = List.hd_exn(root_indices);
        let root_end = List.last_exn(root_indices);

        let (map, left_result) = go(map, left);
        let before_root = ListUtil.sublist((left_end + 1, root_start), seg);
        let (map, root_result) = go_aba(map, root);
        let after_root = ListUtil.sublist((root_end + 1, right_start), seg);
        let (map, right_result) = go(map, right);

        (
          map,
          left_result @ before_root @ root_result @ after_root @ right_result,
        );
      };

    /* Check if this term needs to be wrapped with a refractor invocation */
    let root_id = Segment.root_id(skel, seg);
    switch (List.Assoc.find(map, root_id, ~equal=Id.equal)) {
    | Some(entry) =>
      /* Use the grouped operand's existing parentheses for the
         invocation. Otherwise each reload would add another pair. */
      let arg =
        switch (result) {
        | [Tile({ form: Compound(Parens), children: [inner], _ })]
            when {
              let (i, j) = Skel.range(skel);
              /* Tuple renderers require their own pair. */
              !List.exists(inner, ~f=Piece.is_comma)
              && snd(
                   Segment.refractor_target(
                     ~left=List.take(seg, i),
                     ~right=List.drop(seg, j + 1),
                     inner,
                   ),
                 );
            } => inner
        | _ => result
        };
      (
        List.Assoc.remove(map, root_id, ~equal=Id.equal),
        wrapper(entry, arg),
      );
    | None => (map, result)
    };
  };

  if (List.is_empty(refractors)) {
    (refractors, seg);
  } else {
    /* Segment.skel throws exceptions for incomplete/malformed segments
     * (e.g., "1 +" without the right operand). In such cases, return
     * the segment unchanged. */
    try({
      let skel = Segment.skel(seg);
      let (skel_start, skel_end) = Skel.range(skel);
      let (map, new_seg) = go(refractors, skel);
      /* Preserve any leading/trailing Secondary (whitespace/comments) that
       * fall outside the skel range, since skel only tracks tile indices */
      let leading = ListUtil.sublist((0, skel_start), seg);
      let trailing =
        ListUtil.sublist((skel_end + 1, List.length(seg)), seg);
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
