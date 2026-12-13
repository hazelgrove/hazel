open Util;
open HighLevelNodeMap.Public;
open Language;
open OptUtil.Syntax;
open Poly;

/* phase timers for the journal's perf lines */
let build = (z, info_map) =>
  PerfTimer.time("node-map", () => build(z, info_map));

type node_map = HighLevelNodeMap.t;
type node = HighLevelNodeMap.node;

module Local = {
  type inner_term =
    | Pat
    | Def
    | Body;

  module Utils = {
    let get_inner_term_id = (inner_term: inner_term, node: node): Id.t => {
      /*
       Returns the specified "inner_term" from the "curr_node_info"

       E.g. If current node is "x" in a program "let x : Int = 2 + 3 in 100 + 200",
       calling get_inner_term_id(curr_node_info, Pat) will return the id of the pattern "x : Int",
       calling get_inner_term_id(curr_node_info, Def) will return the id of the definition "2 + 3",
       calling get_inner_term_id(curr_node_info, Body) will return the id of the body "100 + 200".
       */
      switch (node.info) {
      | InfoExp({user_term: term, _}) =>
        switch (Exp.term_of(term)) {
        | Let(pat, def, body) =>
          switch (inner_term) {
          | Pat => Pat.rep_id(pat)
          | Def => Exp.rep_id(def)
          | Body => Exp.rep_id(body)
          }
        | TyAlias(tpat, tdef, body) =>
          switch (inner_term) {
          | Pat => TPat.rep_id(tpat)
          | Def => Typ.rep_id(tdef)
          | Body => Exp.rep_id(body)
          }
        | ModuleExp(mp, def, body) =>
          switch (inner_term) {
          | Pat => MPat.rep_id(mp)
          | Def => Exp.rep_id(def)
          | Body => Exp.rep_id(body)
          }
        | _ =>
          raise(
            Failure(
              "UNIMPLEMENTED_NODE_TYPE: Only let, type alias, and module expressions are currently supported as nodes",
            ),
          )
        }
      | _ =>
        raise(
          Failure(
            "Current node is not a let or type alias expression, so no pattern to update",
          ),
        )
      };
    };

    /* Module members are nodes whose info is the statics expansion's
       Let/TyAlias wrapper, reclassified to a Mod cls. Their pat/def ids are
       real syntax; their "body" is the expansion continuation (the REST of
       the members), which must never be an edit target. */
    let is_module_member = (node: node): bool =>
      switch (node.info) {
      | InfoExp({cls: Mod(_), _}) => true
      | _ => false
      };

    let member_body_error = (what: string) =>
      Error(
        Action.Failure.Composition_action_failure(
          "Cannot "
          ++ what
          ++ " of a module member: members end at their `;` and have no body. Target the member's definition (update_definition), the whole member (update_binding_clause / delete_binding_clause), or the enclosing module binding.",
        ),
      );
  };

  let segment_of_term =
      (zipper: Zipper.t, target_id: option(Id.t), syntax: CachedSyntax.t)
      : option(Segment.t) => {
    switch (target_id) {
    | Some(target_id) =>
      let* zipper =
        Select.term(
          ~defs_exclude_bodies=true,
          ~case_rules=false,
          syntax.term_data,
          target_id,
          zipper,
        );
      Some(zipper.selection.content);
    | _ =>
      let zipper = Select.all(zipper);
      Some(zipper.selection.content);
    };
  };

  /* each side is selected against ITS OWN syntax: term data of the old
     program does not describe the new one, and Select.term on a stale
     table fell to its slow extremes search (1.3 s of a 1.9 s
     update_definition at 170 lines) */
  let get_diff =
      (
        old_zipper: Zipper.t,
        new_zipper: Zipper.t,
        action: Action.Structural.t,
        mk_statics: Zipper.t => StaticsBase.Map.t,
        ~old_syntax: CachedSyntax.t,
        ~new_syntax: CachedSyntax.t,
      )
      : option((Segment.t, option(Segment.t))) => {
    switch (action) {
    | Insert(_, _, _) =>
      let* old_segment =
        PerfTimer.time("diff/segment", () =>
          segment_of_term(old_zipper, None, old_syntax)
        );
      let new_segment =
        PerfTimer.time("diff/segment", () =>
          segment_of_term(new_zipper, None, new_syntax)
        );
      Some((old_segment, new_segment));
    | Update(_, path, _)
    | Delete(_, path) =>
      /* Delete (especially BindingClause) removes the target from the new
         program; Delete(Pattern) replaces the naming pat with a hole so the
         path no longer resolves by name. Resolve the new-side target with
         [[path_to_id_opt]] and treat non-resolution as "no replacement
         segment" — the diff becomes "old segment deleted" instead of
         raising. Historical bug: using [[path_to_id]] here raised
         "Path X not found in node map" after every successful delete,
         surfacing to the agent as a spurious tool-call failure. */
      let old_statics =
        PerfTimer.time("diff/statics", () => mk_statics(old_zipper));
      let* old_node_map =
        PerfTimer.time("diff/node-map", () =>
          HighLevelNodeMap.build(old_zipper, old_statics)
        );
      let new_statics =
        PerfTimer.time("diff/statics", () => mk_statics(new_zipper));
      let* new_node_map =
        PerfTimer.time("diff/node-map", () =>
          HighLevelNodeMap.build(new_zipper, new_statics)
        );
      let old_target_id =
        PerfTimer.time("diff/path", () => path_to_id(old_node_map, path));
      let* old_segment =
        PerfTimer.time("diff/segment", () =>
          segment_of_term(old_zipper, Some(old_target_id), old_syntax)
        );
      let new_segment =
        switch (
          PerfTimer.time("diff/path", () =>
            path_to_id_opt(new_node_map, path)
          )
        ) {
        | Some(new_target_id) =>
          PerfTimer.time("diff/segment", () =>
            segment_of_term(new_zipper, Some(new_target_id), new_syntax)
          )
        | None => None
        };
      Some((old_segment, new_segment));
    };
  };

  module PerformUtils = {
    let edit_action_to_static_error_scrutiny =
        (~edit_action: Action.Structural.t): (bool, bool, bool) => {
      // Returns (of_pat, of_def, of_body), i.e. which parts of the program to check for static errors.
      switch (edit_action) {
      | Update(Definition, _, _) => (true, true, false)
      | Update(Body, _, _) => (true, true, true)
      | Update(Pattern, _, _) => (true, false, false)
      | Update(BindingClause, _, _) => (false, true, false)
      | Insert(_, _, _) => (false, false, false)
      | Delete(BindingClause, _) => (false, true, false)
      | Delete(Body, _) => (false, false, true)
      | Delete(Definition | Pattern, _) => (false, false, false)
      };
    };

    let static_error_check =
        (
          ~edit_action: Action.Structural.t,
          ~initial_node: option(node),
          ~initial_info_map: Id.Map.t(Info.t),
          ~new_node: node,
          ~new_info_map: Id.Map.t(Info.t),
        )
        : option(string) => {
      /*
       A localized static error check to ensure that newly inserted segments do not introduce any errors.

       This is a localized check, as obligations occuring elsewhere in the program are inevitable for
       many types of edits.

       of_pat, of_def, and of_body are used to specify which parts of the program to check for errors.
       */
      let (of_pat, of_def, of_body) =
        edit_action_to_static_error_scrutiny(~edit_action);
      let initial_errors =
        switch (initial_node) {
        | None => []
        | Some(initial_node) =>
          let initial_subtree =
            GeneralTreeUtils.subtree_of(
              ~info=initial_node.info,
              ~orig_info_map=initial_info_map,
              ~of_pat,
              ~of_def,
              ~of_body,
            );
          PerfTimer.time("errors", () => ErrorPrint.all(initial_subtree));
        };
      let new_subtree =
        GeneralTreeUtils.subtree_of(
          ~info=new_node.info,
          ~orig_info_map=new_info_map,
          ~of_pat,
          ~of_def,
          ~of_body,
        );
      let new_errors =
        PerfTimer.time("errors", () => ErrorPrint.all(new_subtree));
      if (List.length(new_errors) > List.length(initial_errors)) {
        Some(
          "Not applying the action you requested as it would have the following static error(s): "
          ++ String.concat(~sep=", ", new_errors),
        );
      } else {
        None;
      };
    };

    /* [[Zipper.insert_segment]] replaces the selection with the segment,
       so a token bordering the selection can end up flush against the
       segment's edge token. If the two would lex as one token the result
       renders (and reparses) fused, e.g. overwriting the bare hole body of
       `let x = 1 in` — a grout directly abutting `in`, carrying no
       whitespace — with `let e = ...` yields `inlet e = ...`. Pad the
       segment with a space on any side where its edge token would fuse
       with the piece outside the selection. */
    let pad_fusing_edges = (z: Zipper.t, seg: Segment.t): Segment.t => {
      let edge_token = (d: Direction.t, p: Piece.t): option(Token.t) =>
        switch (p) {
        | Secondary({content: Whitespace(s) | Comment(s), _}) => Some(s)
        | Grout(_)
        | Projector(_) => None
        | Tile(t) =>
          let* shard =
            d == Left
              ? ListUtil.hd_opt(t.shards) : ListUtil.last_opt(t.shards);
          List.nth(Tile.label(t), shard);
        };
      let outer_token = (d: Direction.t): option(Token.t) => {
        let (l_sibs, r_sibs) = z.relatives.siblings;
        switch (
          d == Left ? ListUtil.last_opt(l_sibs) : ListUtil.hd_opt(r_sibs)
        ) {
        | Some(p) => edge_token(Direction.toggle(d), p)
        | None =>
          let* a = Ancestors.parent(z.relatives.ancestors);
          let* shard =
            d == Left
              ? ListUtil.last_opt(fst(a.shards))
              : ListUtil.hd_opt(snd(a.shards));
          List.nth(Ancestor.label(a), shard);
        };
      };
      let fuses = (l: option(Token.t), r: option(Token.t)): bool =>
        switch (l, r) {
        | (Some(l), Some(r)) => Token.is_potential_token(Token.append(l, r))
        | _ => false
        };
      let space = () =>
        Piece.Secondary({
          id: Id.mk(),
          content: Secondary.Whitespace(Token.space),
        });
      let seg_edge = (d: Direction.t, seg: Segment.t) => {
        let* p = d == Left ? ListUtil.hd_opt(seg) : ListUtil.last_opt(seg);
        edge_token(d, p);
      };
      let seg =
        fuses(outer_token(Left), seg_edge(Left, seg))
          ? [space(), ...seg] : seg;
      fuses(seg_edge(Right, seg), outer_token(Right))
        ? seg @ [space()] : seg;
    };

    /* Local boundary hygiene after a structural splice. Existing whitespace
       is part of the document: preserve it when its neighbours survive.
       New joins collapse the edit's padding to one blank line between
       bindings, one newline elsewhere, and none at program start. Reuse
       the run's linebreak ids and allocate only missing pieces. */
    let is_linebreak = (p: Piece.t): bool =>
      switch (p) {
      | Secondary({content: Whitespace(s), _}) =>
        String.equal(s, Token.linebreak)
      | Secondary({content: Comment(_), _})
      | Tile(_)
      | Grout(_)
      | Projector(_) => false
      };
    let rec spans_lines = (seg: Segment.t): bool =>
      List.exists(seg, ~f=(p: Piece.t) =>
        switch (p) {
        | Tile(t) => List.exists(t.children, ~f=spans_lines)
        | Grout(_)
        | Projector(_) => false
        | Secondary(_) as p => is_linebreak(p)
        }
      );
    let is_binding_tile = (p: Piece.t): bool =>
      switch (p) {
      | Tile(t) => Tile.ends_with_in(t)
      | Grout(_)
      | Secondary(_)
      | Projector(_) => false
      };
    let linebreak = () =>
      Piece.Secondary({
        id: Id.mk(),
        content: Secondary.Whitespace(Token.linebreak),
      });
    /* Preserve an existing whitespace run when its two neighbours survive,
       or when its first piece is in ~keep. Newly inserted runs and newly
       joined boundaries receive the local spacing policy; pre-existing
       formatting elsewhere is not our scope. */
    let normalize_runs =
        (
          ~before=[],
          ~module_body=false,
          ~keep: Id.Map.t(unit)=Id.Map.empty,
          seg: Segment.t,
        ) => {
      let rec runs = (prev, member, ps) =>
        switch (ps) {
        | [] => []
        | [p, ..._] when is_linebreak(p) =>
          let rec take = (acc, ps) =>
            switch (ps) {
            | [p, ...rest]
                when
                  is_linebreak(p)
                  || module_body
                  && (
                    switch (p) {
                    | Secondary({content: Whitespace(_), _}) => true
                    | _ => false
                    }
                  ) =>
              take([p, ...acc], rest)
            | _ => (List.rev(acc), ps)
            };
          let (run, rest) = take([], ps);
          let witness =
            switch (prev) {
            | Some(Piece.Tile(t)) when Tile.is_semi(t) =>
              Option.to_list(member)
            | _ => Option.to_list(Option.map(prev, ~f=Piece.id))
            };
          [
            `Run((prev, run, List.hd(rest), witness)),
            ...runs(prev, member, rest),
          ];
        | [p, ...rest] =>
          let member =
            switch (p) {
            | Piece.Tile(t) =>
              switch (Tile.label(t)) {
              | ["let" | "type" | "module", ..._] => Some(t.id)
              | _ => member
              }
            | _ => member
            };
          [`Tok(p), ...runs(Some(p), member, rest)];
        };
      let id = Option.map(~f=Piece.id);
      let old_runs =
        runs(None, None, before)
        |> List.filter_map(
             ~f=
               fun
               | `Run(_, [p, ..._] as run, r, witness) =>
                 Some((Piece.id(p), (witness, run, id(r))))
               | _ => None,
           )
        |> Id.Map.of_list;
      runs(None, None, seg)
      |> List.concat_map(
           ~f=
             fun
             | `Tok(p) => [p]
             | `Run(left, run, right, witness) => {
                 let preserved =
                   Id.Map.mem(keep, Piece.id(List.hd_exn(run)))
                   || (
                     switch (
                       Id.Map.find(old_runs, Piece.id(List.hd_exn(run)))
                     ) {
                     | Some((l, old, r)) =>
                       l == witness && r == id(right) && old == run
                     | None => false
                     }
                   );
                 if (preserved) {
                   run;
                 } else {
                   let n =
                     module_body
                       ? switch (left) {
                         | Some(Piece.Tile(t)) when Tile.is_semi(t) => 2
                         | _ => 1
                         }
                       : (
                         switch (left, right) {
                         | (None, _) => 0
                         | (Some(l), Some(r))
                             when is_binding_tile(l) && is_binding_tile(r) => 2
                         | _ => 1
                         }
                       );
                   if (module_body) {
                     /* A retained newline keeps its indent pieces too. The
                        region reindenter only visits newly allocated lines. */
                     let rec lines = ps =>
                       switch (ps) {
                       | [] => []
                       | [lb, ...rest] =>
                         let rec spaces = (acc, ps) =>
                           switch (ps) {
                           | [p, ...rest] when !is_linebreak(p) =>
                             spaces([p, ...acc], rest)
                           | _ => (List.rev(acc), ps)
                           };
                         let (indent, rest) = spaces([], rest);
                         [(lb, indent), ...lines(rest)];
                       };
                     let existing = lines(run);
                     let last_indent = snd(List.last_exn(existing));
                     List.init(n, ~f=i =>
                       switch (List.nth(existing, i)) {
                       | Some((lb, indent)) => [
                           lb,
                           ...i == n - 1 ? last_indent : indent,
                         ]
                       | None => [linebreak()]
                       }
                     )
                     |> List.concat;
                   } else {
                     let kept = List.filteri(run, ~f=(i, _) => i < n);
                     kept
                     @ List.init(max(0, n - List.length(kept)), ~f=_ =>
                         linebreak()
                       );
                   };
                 };
               },
         );
    };
    /* Module-body hygiene, applied recursively wherever a module literal
       appears. A join is a member `;` with the whitespace on either side of
       it; an edit keeps every join it did not create. Over a ModBody child:
       - separators: a deleted member's hole goes together with one
         adjacent join; dangling member `;` (leading after `{`, trailing
         before `}`, or doubled) are dropped;
       - whitespace: old joins stay verbatim and a new join copies one
         (copy_joins). With none to copy, linebreak runs that FOLLOW a new
         `;` normalize to one blank line (mirroring the top-level policy),
         other new runs to a single linebreak. Runs-only, like the
         top-level pass: single-line modules are never exploded. */
    let is_semi = (p: Piece.t): bool =>
      switch (p) {
      | Tile(t) => Tile.is_semi(t)
      | Grout(_)
      | Secondary(_)
      | Projector(_) => false
      };
    let is_space = (p: Piece.t): bool =>
      switch (p) {
      | Secondary({content: Whitespace(w), _}) => w != Token.linebreak
      | Secondary({content: Comment(_), _})
      | Tile(_)
      | Grout(_)
      | Projector(_) => false
      };
    let is_ws = (p: Piece.t): bool => is_space(p) || is_linebreak(p);
    let is_mod_body = (t: Tile.t): bool =>
      t.form == Form.Compound(ModBody) && Tile.mold(t).in_ == [Sort.Mod];
    let ids = (ps: Segment.t): Id.Map.t(unit) =>
      List.fold_left(ps, ~init=Id.Map.empty, ~f=(acc, p) =>
        Id.Map.set(acc, ~key=Piece.id(p), ~data=())
      );
    /* g0 t0 g1 t1 …: each token with the secondaries after it */
    let tok_gaps =
        (seg: Segment.t): (Segment.t, list((Piece.t, Segment.t))) => {
      let rec split = (gap, ps) =>
        switch (ps) {
        | [] => (List.rev(gap), [])
        | [Piece.Secondary(_) as p, ...rest] => split([p, ...gap], rest)
        | [p, ...rest] =>
          let (after, items) = split([], rest);
          (List.rev(gap), [(p, after), ...items]);
        };
      split([], seg);
    };
    /* the source nearest join i, over (join ordinal, source); ties go to
       the following join */
    let nearest = (i: int, sources: list((int, 'a))): option('a) =>
      List.fold_left(
        sources,
        ~init=None,
        ~f=(best, (i', x)) => {
          let d = (abs(i' - i), i' > i ? 0 : 1);
          switch (best) {
          | Some((d', _)) when compare(d', d) <= 0 => best
          | _ => Some((d, x))
          };
        },
      )
      |> Option.map(~f=snd);
    /* theirs as fresh pieces, or mine when it already reads the same */
    let copy_ws = (mine: Segment.t, theirs: Segment.t): Segment.t => {
      let content = (p: Piece.t) =>
        switch (p) {
        | Secondary(s) => Some(s.content)
        | Tile(_)
        | Grout(_)
        | Projector(_) => None
        };
      List.map(mine, ~f=content) == List.map(theirs, ~f=content)
        ? mine
        : List.map(theirs, ~f=(p: Piece.t) =>
            switch (p) {
            | Secondary(s) =>
              Piece.Secondary({
                ...s,
                id: Id.mk(),
              })
            | (Tile(_) | Grout(_) | Projector(_)) as p => p
            }
          );
    };
    let clean_member_separators = (~before=[], seg: Segment.t): Segment.t => {
      let rec next_tok = ps =>
        switch (ps) {
        | [] => None
        | [Piece.Secondary(_), ...rest] => next_tok(rest)
        | [p, ..._] => Some(p)
        };
      /* Cleanup is confined to new joins. Even an incomplete old member or
         hand-spaced separator elsewhere in this module is outside the edit. */
      let id = Option.map(~f=Piece.id);
      let rec boundaries = (prev, ps, acc) =>
        switch (ps) {
        | [] => acc
        | [p, ...rest] =>
          let acc =
            Id.Map.set(
              acc,
              ~key=Piece.id(p),
              ~data=(id(prev), id(next_tok(rest))),
            );
          let prev =
            switch (p) {
            | Piece.Secondary(_) => prev
            | _ => Some(p)
            };
          boundaries(prev, rest, acc);
        };
      let old_boundaries = boundaries(None, before, Id.Map.empty);
      let unchanged = (prev, p, rest) =>
        Id.Map.find(old_boundaries, Piece.id(p))
        == Some((id(prev), id(next_tok(rest))));
      let old = ids(before);
      let is_new = p => !Id.Map.mem(old, Piece.id(p));
      /* Deleting a member leaves a convex grout in its slot (destruct
         replaces, it does not remove); a new hole standing alone between
         separators/edges is that leftover. It goes with the join after it,
         so the join before it now joins the neighbours; a last member takes
         the join before it instead (as does a hole after a new `;`, the
         edit's own), and an only member the whitespace after `{`.
         Whitespace at the braces and comments stay. Holes INSIDE a member
         (e.g. `let x = ?`) have a non-separator neighbor and are kept. */
      let is_member_boundary = (tok: option(Piece.t)): bool =>
        switch (tok) {
        | None => true
        | Some(t) => is_semi(t)
        };
      let rec drop_ws = ps =>
        switch (ps) {
        | [p, ...rest] when is_ws(p) => drop_ws(rest)
        | _ => ps
        };
      /* The caller only reaches here when the next member token is a `;`,
         so only whitespace and comments come before it. A comment before
         the `;` stays, and then so does the whitespace after it, which now
         ends the comment's line rather than gluing it to the next member.
         Any other token means there is no join to drop: stop there. */
      let rec drop_join_after = (~kept_comment=false, ps) =>
        switch (ps) {
        | [] => []
        | [p, ...rest] when is_semi(p) =>
          kept_comment ? rest : drop_ws(rest)
        | [Piece.Secondary({content: Whitespace(_), _}), ...rest] =>
          drop_join_after(~kept_comment, rest)
        | [Piece.Secondary({content: Comment(_), _}) as p, ...rest] => [
            p,
            ...drop_join_after(~kept_comment=true, rest),
          ]
        | [Piece.Tile(_) | Piece.Grout(_) | Piece.Projector(_), ..._] => ps
        };
      /* rev: the pieces before the hole, nearest first */
      let drop_join_before = rev =>
        switch (drop_ws(rev)) {
        | [p, ...rest] when is_semi(p) => drop_ws(rest)
        | _ => rev
        };
      let rec drop_hole_members = (rev, prev_tok: option(Piece.t), ps) =>
        switch (ps) {
        | [] => List.rev(rev)
        | [Piece.Grout(_) as g, ...rest]
            when
              is_new(g)
              && is_member_boundary(prev_tok)
              && is_member_boundary(next_tok(rest)) =>
          switch (prev_tok, next_tok(rest)) {
          | (Some(semi), Some(_)) when !is_new(semi) =>
            drop_hole_members(rev, prev_tok, drop_join_after(rest))
          | (None, Some(_)) =>
            drop_hole_members(rev, prev_tok, drop_join_after(rest))
          | (Some(_), _) =>
            drop_hole_members(drop_join_before(rev), prev_tok, rest)
          | (None, None) => drop_hole_members(drop_ws(rev), prev_tok, rest)
          }
        | [Piece.Secondary(_) as p, ...rest] =>
          drop_hole_members([p, ...rev], prev_tok, rest)
        | [p, ...rest] => drop_hole_members([p, ...rev], Some(p), rest)
        };
      let rec go = (prev_tok: option(Piece.t), ps: list(Piece.t)) =>
        switch (ps) {
        | [] => []
        | [p, ...rest] when is_semi(p) =>
          let dangling =
            switch (prev_tok, next_tok(rest)) {
            | (None, _) => true /* leading */
            | (_, None) => true /* trailing */
            | (_, Some(r)) => is_semi(r) /* doubled */
            };
          dangling && !unchanged(prev_tok, p, rest)
            ? go(prev_tok, rest) : [p, ...go(Some(p), rest)];
        | [Piece.Secondary(_) as p, ...rest] => [p, ...go(prev_tok, rest)]
        | [p, ...rest] => [p, ...go(Some(p), rest)]
        };
      /* Canonical `x;`: drop new spaces directly before a member
         separator; an old join keeps its own spacing. */
      let rec trim_space_before_semi = (ps: list(Piece.t)) =>
        switch (ps) {
        | [] => []
        | [p, ...rest] when is_space(p) && is_new(p) =>
          let rec upcoming = qs =>
            switch (qs) {
            | [q, ...more] when is_space(q) => upcoming(more)
            | [q, ..._] when is_semi(q) => true
            | _ => false
            };
          upcoming(rest)
            ? trim_space_before_semi(rest)
            : [p, ...trim_space_before_semi(rest)];
        | [p, ...rest] => [p, ...trim_space_before_semi(rest)]
        };
      seg
      |> drop_hole_members([], None, _)
      |> go(None, _)
      |> trim_space_before_semi;
    };
    /* A new join (its `;` is not in the old body) copies the whitespace of
       the nearest old join in the same body. Ties go to the following
       join: insert after X copies X's old join (now after the new member),
       insert before X copies X's join onward, or the one before X when X
       is last. Joins holding a comment neither copy nor are copied. Returns
       the ids of the whitespace that must stay verbatim: old joins and
       copies. */
    let copy_joins =
        (~before=[], seg: Segment.t): (Segment.t, Id.Map.t(unit)) => {
      let old = ids(List.filter(before, ~f=is_semi));
      let (g0, items) = tok_gaps(seg);
      let toks = Array.of_list(List.map(items, ~f=fst));
      let gaps = Array.of_list(List.map(items, ~f=snd));
      let n = Array.length(toks);
      /* a `;` at k joins the tokens at k - 1 and k + 1; its whitespace is
         gaps[k - 1] and gaps[k] */
      let inner = k => 0 < k && k < n - 1;
      let joins =
        List.init(n, ~f=k => k)
        |> List.filter(~f=k =>
             inner(k)
             && is_semi(toks[k])
             && !is_semi(toks[k - 1])
             && !is_semi(toks[k + 1])
           )
        |> List.mapi(~f=(i, k) => (i, k));
      let is_old = k => Id.Map.mem(old, Piece.id(toks[k]));
      let clean = k => List.for_all(gaps[k - 1] @ gaps[k], ~f=is_ws);
      /* a hole standing alone is a placeholder member (a trailing `;`
         leaves one): its spacing is no model */
      let lone_hole = k =>
        switch (toks[k]) {
        | Grout(_) =>
          (k == 0 || is_semi(toks[k - 1]))
          && (k == n - 1 || is_semi(toks[k + 1]))
        | Tile(_)
        | Secondary(_)
        | Projector(_) => false
        };
      let sources =
        List.filter(joins, ~f=((_, k)) =>
          is_old(k) && clean(k) && !lone_hole(k - 1) && !lone_hole(k + 1)
        );
      let copies =
        joins
        |> List.concat_map(~f=((i, k)) =>
             is_old(k) || !clean(k)
               ? []
               : (
                 switch (nearest(i, sources)) {
                 | None => []
                 | Some(src) => [
                     (k - 1, copy_ws(gaps[k - 1], gaps[src - 1])),
                     (k, copy_ws(gaps[k], gaps[src])),
                   ]
                 }
               )
           );
      /* joins are never adjacent, so their copied gaps are disjoint */
      let copies_at = Int.Map.of_alist_exn(copies);
      let gap = k => Option.value(Map.find(copies_at, k), ~default=gaps[k]);
      let keep =
        joins
        |> List.filter(~f=((_, k)) => is_old(k) || Map.mem(copies_at, k))
        |> List.concat_map(~f=((_, k)) => gap(k - 1) @ gap(k))
        |> ids;
      List.for_all(copies, ~f=((k, g)) => phys_equal(g, gaps[k]))
        ? (seg, keep)
        : (
          g0 @ List.concat(List.init(n, ~f=k => [toks[k], ...gap(k)])),
          keep,
        );
    };
    let normalize_member_whitespace = (~before=[], seg: Segment.t): Segment.t => {
      let (seg, keep) = copy_joins(~before, seg);
      normalize_runs(~before, ~module_body=true, ~keep, seg);
    };

    /* The top level's joins are the gaps between consecutive binding tiles
       (`let … in`), under the same rule. A gap holding pieces of one old
       gap is that join, and the edit's whitespace spliced into it goes. A
       delete merges two old gaps: the one before the removed binding
       stays, or the one touching the body when it was last (a removed
       first binding takes its join along). A new join copies the nearest
       old one; with none, a one-line program joins with a space and a
       multi-line one gets the blank-line default. Only whitespace is ever
       dropped. Returns the ids to keep verbatim. */
    let top_level_joins =
        (~before=[], seg: Segment.t): (Segment.t, Id.Map.t(unit)) => {
      /* old secondary → the old gap holding it */
      let origin =
        snd(tok_gaps(before))
        |> List.mapi(~f=(j, (_, g)) =>
             List.map(g, ~f=p => (Piece.id(p), j))
           )
        |> List.concat
        |> Id.Map.of_list;
      let from = p => Id.Map.find(origin, Piece.id(p));
      let (g0, items) = tok_gaps(seg);
      let toks = Array.of_list(List.map(items, ~f=fst));
      let gaps = Array.of_list(List.map(items, ~f=snd));
      let n = Array.length(toks);
      let inner = List.init(max(0, n - 1), ~f=k => k);
      let binding = k =>
        is_binding_tile(toks[k]) && is_binding_tile(toks[k + 1]);
      /* the old gaps each gap draws from, in order */
      let origins =
        Array.map(gaps, ~f=gap =>
          List.fold_left(gap, ~init=[], ~f=(os, p) =>
            switch (from(p)) {
            | Some(j) when !List.mem(os, j, ~equal=Int.equal) => [j, ...os]
            | _ => os
            }
          )
          |> List.rev
        );
      /* Whitespace touching the surviving gap's whitespace goes; a comment
         from another gap stays, with the whitespace on its far side */
      let settle = (j, gap) => {
        let survives = p => from(p) == Some(j);
        let rec go = (run, ps) =>
          switch (ps) {
          | [p, ...rest] when is_ws(p) => go([p, ...run], rest)
          | _ =>
            let run = List.rev(run);
            let run =
              List.exists(run, ~f=survives)
                ? List.filter(run, ~f=survives) : run;
            switch (ps) {
            | [] => run
            | [p, ...rest] => run @ [p, ...go([], rest)]
            };
          };
        let kept = go([], gap);
        List.length(kept) == List.length(gap) ? gap : kept;
      };
      let settled =
        inner
        |> List.filter_map(~f=k =>
             switch (origins[k]) {
             | [] => None
             | os =>
               let j = binding(k) ? List.hd_exn(os) : List.last_exn(os);
               Some((k, settle(j, gaps[k])));
             }
           );
      let settled_at = Int.Map.of_alist_exn(settled);
      let joins =
        inner |> List.filter(~f=binding) |> List.mapi(~f=(i, k) => (i, k));
      let clean = List.for_all(~f=is_ws);
      let sources =
        joins
        |> List.filter_map(~f=((i, k)) =>
             switch (Map.find(settled_at, k)) {
             | Some(g) when clean(g) => Some((i, g))
             | _ => None
             }
           );
      let one_line = before != [] && !spans_lines(before);
      let space = () =>
        Piece.Secondary({
          id: Id.mk(),
          content: Secondary.Whitespace(Token.space),
        });
      let copies =
        joins
        |> List.filter_map(~f=((i, k)) =>
             origins[k] == [] && clean(gaps[k])
               ? switch (nearest(i, sources)) {
                 | Some(g) => Some((k, copy_ws(gaps[k], g)))
                 | None when one_line =>
                   Some((k, copy_ws(gaps[k], [space()])))
                 | None => None
                 }
               : None
           );
      /* settled and copied gaps are disjoint: copies have no origins */
      let fixed = settled @ copies;
      let fixed_at = Int.Map.of_alist_exn(fixed);
      let gap = k => Option.value(Map.find(fixed_at, k), ~default=gaps[k]);
      let keep = fixed |> List.concat_map(~f=snd) |> ids;
      /* a removed first binding's join leaves the program's start, up to
         the first comment it carried */
      let rec lead = ps =>
        switch (ps) {
        | [p, ...rest] when is_ws(p) =>
          from(p) == None ? [p, ...lead(rest)] : lead(rest)
        | _ => ps
        };
      let g0' = lead(g0);
      List.for_all(fixed, ~f=((k, g)) => phys_equal(g, gaps[k]))
      && List.length(g0') == List.length(g0)
        ? (seg, keep)
        : (
          g0' @ List.concat(List.init(n, ~f=k => [toks[k], ...gap(k)])),
          keep,
        );
    };
    let normalize_top_level_whitespace =
        (~before=[], seg: Segment.t): Segment.t => {
      let (seg, keep) = top_level_joins(~before, seg);
      normalize_runs(~before, ~keep, seg);
    };

    /* `originals` indexes the old program (EditIdentity.index). */
    let normalize_module_bodies =
        (~originals: Id.Map.t(Piece.t), seg: Segment.t): Segment.t => {
      let rec walk = ps => {
        let next = List.map(ps, ~f=piece);
        Segment.ptr_eq(next, ps) ? ps : next;
      }
      and piece = (p: Piece.t) =>
        switch (Id.Map.find(originals, Piece.id(p))) {
        | Some(old) when phys_equal(old, p) || Poly.compare(old, p) == 0 => old
        | previous =>
          switch (p) {
          | Tile(t) =>
            let old_children =
              switch (previous) {
              | Some(Tile(old))
                  when List.length(old.children) == List.length(t.children) =>
                old.children
              | _ => List.map(t.children, ~f=_ => [])
              };
            let children =
              List.map2_exn(
                old_children,
                t.children,
                ~f=(old, child) => {
                  let child = walk(child);
                  is_mod_body(t)
                    ? normalize_member_whitespace(
                        ~before=old,
                        clean_member_separators(~before=old, child),
                      )
                    : child;
                },
              );
            List.for_all2_exn(children, t.children, ~f=Segment.ptr_eq)
              ? p
              : Piece.Tile({
                  ...t,
                  children,
                });
          | _ => p
          }
        };
      walk(seg);
    };

    /* Materialize the edit's completions. The spacing repair leaves alone
       every bare junction the old program already had: that text was
       lexed, so a junction like `{let` or `;let` is authored, not a glom,
       even inside a tile the edit changed. Only junctions the edit made
       are spaced. `unchanged` skips whole subtrees the edit left as they
       were (all their junctions are old), keeping their sharing; it
       compares each piece with its old version (`originals` indexes
       `old`), so on a changed spine it is O(size × depth); fine at slide
       sizes. */
    let materialize_against =
        (~old: Segment.t, ~originals: Id.Map.t(Piece.t), z: Zipper.t)
        : Zipper.t => {
      let unchanged = (p: Piece.t) =>
        switch (Id.Map.find(originals, Piece.id(p))) {
        | Some(old) => phys_equal(old, p) || Poly.compare(old, p) == 0
        | None => false
        };
      let old_junctions =
        Set.Poly.of_list(SpaceNormalize.bare_junctions(old));
      Materialize.all(
        ~skip=unchanged,
        ~kept=Set.mem(old_junctions),
        z,
        ~root=Exp,
      );
    };
    let materialize = (~before: Zipper.t, z: Zipper.t): Zipper.t => {
      let old = Zipper.unselect_and_zip(before);
      materialize_against(~old, ~originals=EditIdentity.index(old), z);
    };

    /* Settle an edit from `before` to `z`: materialize its completions,
       then normalize the top level and module bodies. The old program
       supplies boundary witnesses and sharing, indexed once for every
       pass. Unchanged subtrees are skipped; only new joins receive
       formatting. Unchanged results avoid reconstruction; rebuilt results
       retain overlays. */
    let materialize_and_normalize = (~before: Zipper.t, z: Zipper.t): Zipper.t => {
      let old = Zipper.unselect_and_zip(before);
      let originals = EditIdentity.index(old);
      let z = materialize_against(~old, ~originals, z);
      let after = Zipper.unselect_and_zip(z);
      let next =
        after
        |> normalize_top_level_whitespace(~before=old)
        |> normalize_module_bodies(~originals)
        |> EditIdentity.restore(~originals, old, _);
      Segment.ptr_eq(next, after)
        ? z
        : {
          ...Zipper.unzip(next),
          refractors: z.refractors,
        };
    };

    /* Form delimiters that lex like identifiers; using one as a variable
       name makes the surrounding code misparse. */
    let reserved_words: list(Token.t) =
      List.filter(~f=Token.is_var, Form.delims);

    let identifier_words = (s: string): list(string) => {
      let is_id_char = c =>
        c >= 'a'
        && c <= 'z'
        || c >= 'A'
        && c <= 'Z'
        || c >= '0'
        && c <= '9'
        || Char.equal(c, '_')
        || Char.equal(c, '\'');
      let (words, last) =
        String.fold(s, ~init=([], ""), ~f=((words, cur), c) =>
          is_id_char(c)
            ? (words, cur ++ String.make(1, c))
            : String.equal(cur, "") ? (words, "") : ([cur, ...words], "")
        );
      List.rev(String.equal(last, "") ? words : [last, ...words]);
    };

    /* Reserved word in binder position (after let/fun/type), or as the
       entire code string: the misuse behind most agent paste failures,
       e.g. `let eval = ...` where `eval` opens a filter form. */
    let find_reserved_binder = (code: string): option(string) => {
      let reserved = w => List.mem(reserved_words, w, ~equal=Poly.equal);
      let trimmed = String.strip(code);
      if (reserved(trimmed)) {
        Some(trimmed);
      } else {
        let rec scan = words =>
          switch (words) {
          | [intro, w, ..._]
              when
                List.mem(["let", "fun", "type"], intro, ~equal=Poly.equal)
                && reserved(w) =>
            Some(w)
          | [_, ...rest] => scan(rest)
          | [] => None
          };
        scan(identifier_words(code));
      };
    };

    let reserved_word_note = (code: string): string =>
      switch (find_reserved_binder(code)) {
      | Some(w) =>
        " Note: `"
        ++ w
        ++ "` is a reserved keyword in Hazel and cannot be used as a variable name."
      | None => ""
      };

    /* Every agent-supplied code string funnels through here. Strip
       per-line leading whitespace (models emit indented code; Hazel
       re-indents structurally on render), then parse to a segment and
       paste it. Safe: Hazel strings and comments are single-line, so
       no token can span a linebreak. */
    /* Text-to-segment parsing simulates typing (Insert.go per char with a
       full remold/regrout each), so cost is quadratic in chunk size:
       ~0.3s at 500 chars, ~0.8s at 1000, ~8s at 3700 (measured on the
       graph-livelit module). It runs on the UI thread, so an oversized
       chunk reads as a hung editor. Only menhir-refused chunks land here
       (the fast path is uncapped), so the cap trades a rare multi-second
       stall against refusing the edit outright; 3000 chars is a ~5s
       worst case. */
    let max_chunk_chars = 3000;
    /* When the batch parser rejected the chunk, its position-bearing
       message is far more useful than term-level static-error soup;
       attach it to rejections. */
    let parse_hint = (): string =>
      switch (FastParse.bail_note^) {
      | Some(n) when String.is_prefix(n, ~prefix="menhir:") =>
        "\nSyntax hint (batch parser): "
        ++ n
        ++ " — if the code was meant to be complete, start there."
      | _ => ""
      };
    /* Agent structural edits try the linear Menhir zip first (FastParse).
       Incomplete syntax falls back to the size-limited typing parser. */
    /* Edge whitespace (the insert flow's baked-in separator newlines)
       must survive the fast path's trim: re-attach it as Secondary. */
    let ws_secondaries = (ws: string): Segment.t =>
      ws
      |> String.to_list
      |> List.filter_map(~f=c =>
           switch (c) {
           | ' '
           | '\t' =>
             Some(
               Piece.Secondary({
                 id: Id.mk(),
                 content: Secondary.Whitespace(Token.space),
               }),
             )
           | '\n' =>
             Some(
               Piece.Secondary({
                 id: Id.mk(),
                 content: Secondary.Whitespace(Token.linebreak),
               }),
             )
           | _ => None
           }
         );
    let edge_ws = (code: string): (string, string) => {
      let trimmed = String.strip(code);
      switch (Util.StringUtil.plain_search(trimmed, code, 0)) {
      | i when i >= 0 => (
          String.sub(code, ~pos=0, ~len=i),
          String.sub(
            code,
            ~pos=i + String.length(trimmed),
            ~len=String.length(code) - i - String.length(trimmed),
          ),
        )
      | _ => ("", "")
      };
    };
    /* ~root: the sort the CODE is parsed at (Mod for module members, so
       their `;` is the member separator). ~splice_root: the sort of the
       program the result is spliced into — the whole zipper is remolded at
       that root after the splice, and a scratch program's root is Exp
       whatever the code's own root. Remolding the program at Mod re-derived
       every mold from the wrong root: case rules inside a spliced member
       came out with Any/Exp-sorted patterns (dungeon runs: `nth`). */
    /* one leading and/or one trailing `;` of a module-member chunk, with
       the whitespace between it and the member: (lead, core, trail) */
    let split_separators =
        (code: string): (option(string), string, option(string)) => {
      let is_ws = c => c == ' ' || c == '\t' || c == '\n' || c == '\r';
      let t = String.strip(code);
      let n = String.length(t);
      let (lead, t) =
        if (n > 0 && t.[0] == ';') {
          let rest = String.sub(t, ~pos=1, ~len=n - 1);
          let k = ref(0);
          while (k^ < String.length(rest) && is_ws(rest.[k^])) {
            incr(k);
          };
          (
            Some(String.sub(rest, ~pos=0, ~len=k^)),
            String.sub(rest, ~pos=k^, ~len=String.length(rest) - k^),
          );
        } else {
          (None, t);
        };
      let n = String.length(t);
      let (trail, t) =
        if (n > 0 && t.[n - 1] == ';') {
          let rest = String.sub(t, ~pos=0, ~len=n - 1);
          let k = ref(String.length(rest));
          while (k^ > 0 && is_ws(rest.[k^ - 1])) {
            decr(k);
          };
          (
            Some(String.sub(rest, ~pos=k^, ~len=String.length(rest) - k^)),
            String.sub(rest, ~pos=0, ~len=k^),
          );
        } else {
          (None, t);
        };
      (lead, t, trail);
    };
    /* Backup molds keep the parser total, so a reserved binder no
       longer guarantees parse failure; the rejection can't key on
       to_segment returning None. Two-part gate: the text scan names
       the misuse (reserved word in binder position) AND the segment
       shows the word molded as a form-opener tile, not a variable.
       Completeness is no signal: the stray form can steal delimiters
       from the enclosing form. A reserved word inside a string
       literal never produces a tile. */
    let reserved_binder_garbage = (code: string, segment): option(string) =>
      switch (find_reserved_binder(code)) {
      | None => None
      | Some(w) =>
        let rec has_opener = (sg: Segment.t): bool =>
          sg
          |> List.exists(~f=(p: Piece.t) =>
               switch (p) {
               | Tile(t) =>
                 (
                   switch (Tile.label(t), t.shards) {
                   | ([tok, ..._], [0, ..._]) => tok == w
                   | _ => false
                   }
                 )
                 || List.exists(~f=has_opener, t.children)
               | _ => false
               }
             );
        has_opener(segment) ? Some(w) : None;
      };

    let rec introduce =
            (
              ~root=Sort.Exp,
              ~splice_root=Sort.Exp,
              ~fast=false,
              ~keep_edge_ws=false,
              z: Zipper.t,
              code: string,
            )
            : result(Zipper.t, Action.Failure.t) => {
      let code =
        Token.trim_leading_code_whitespace(code)
        |> Unicode.nfc_outside_strings;
      /* module-member chunks carry their `;` separator (insert_member:
         `;` ++ ws ++ m / m ++ `;` ++ ws); the wrap parse cannot take a bare
         separator, so it is split off here and spliced back as a tile
         (molded at splice time like everything else) — else every
         member insert fell to the quadratic parser */
      let (lead_sep, core, trail_sep) =
        root == Sort.Mod ? split_separators(code) : (None, code, None);
      switch (
        fast
          ? PerfTimer.time("fast-parse", () =>
              FastParse.of_text(
                ~materialize=Triggers.invoked_projector,
                ~collect_refractors=false,
                ~root,
                String.strip(core),
              )
            )
          : None
      ) {
      | Some(segment) when reserved_binder_garbage(code, segment) != None =>
        Error(
          Action.Failure.Composition_action_failure(
            "Inserted code does not parse as intended."
            ++ reserved_word_note(code),
          ),
        )
      | Some(segment) =>
        /* Source tokens + formatting verbatim, molds from ExpToSegment +
           splice-time remold. No size cap needed on this path. */
        let sep_tile = (): Piece.t =>
          Tile({
            id: Id.mk(),
            form: Form.Compound(CellJoin),
            sort: Sort.Mod,
            shards: [0],
            children: [],
          });
        let segment =
          switch (lead_sep) {
          | Some(ws) => [sep_tile(), ...ws_secondaries(ws)] @ segment
          | None => segment
          };
        let segment =
          switch (trail_sep) {
          | Some(ws) => segment @ ws_secondaries(ws) @ [sep_tile()]
          | None => segment
          };
        let segment =
          if (keep_edge_ws) {
            let (lead, trail) = edge_ws(code);
            ws_secondaries(lead) @ segment @ ws_secondaries(trail);
          } else {
            segment;
          };
        let z' =
          PerfTimer.time("splice", ()
            /* Keep a generated terminal hole after the inserted separator
               newline, matching the typing parser's fragment insertion. */
            =>
              Zipper.replace_selection(
                Right,
                pad_fusing_edges(
                  z,
                  EditIdentity.reuse(z.selection.content, segment),
                ),
                z,
              )
              |> Zipper.unselect
              |> Zipper.remold_regrout(
                   keep_edge_ws ? Left : Right,
                   ~root=splice_root,
                 )
            );
        Ok(z');
      | None =>
        if (fast) {
          /* console-visible fallback telemetry (dev): which construct
             pushed us onto the quadratic path, and roughly how bad */
          print_endline(
            "FastParse fallback ("
            ++ string_of_int(String.length(code))
            ++ " chars): "
            ++ Option.value(FastParse.bail_note^, ~default="no note"),
          );
        };
        introduce_slow(~root, ~splice_root, z, code);
      };
    }
    and introduce_slow =
        (~root, ~splice_root=Sort.Exp, z: Zipper.t, code: string)
        : result(Zipper.t, Action.Failure.t) =>
      if (String.length(code) > max_chunk_chars) {
        Error(
          Action.Failure.Composition_action_failure(
            "Code chunk too large for error recovery ("
            ++ string_of_int(String.length(code))
            ++ " chars; limit "
            ++ string_of_int(max_chunk_chars)
            ++ "): it failed the batch parse, and chunks this size stall the editor in the recovering parser."
            ++ parse_hint()
            ++ " Fix the syntax if the code was meant to be complete, or split the edit: insert a skeleton whose complex parts are holes (?), then fill each part with its own update_definition call — nested paths (\"f/helper\") and module member paths (\"M/view\") address the parts directly.",
          ),
        );
      } else {
        switch (
          PerfTimer.time("typing-parse", () => Parser.to_segment(code, ~root))
        ) {
        | Some(segment) when reserved_binder_garbage(code, segment) != None =>
          Error(
            Action.Failure.Composition_action_failure(
              "Inserted code does not parse as intended."
              ++ reserved_word_note(code),
            ),
          )
        | Some(segment) =>
          Ok(
            PerfTimer.time("splice", () =>
              Zipper.insert_segment(
                z,
                pad_fusing_edges(
                  z,
                  EditIdentity.reuse(z.selection.content, segment),
                ),
                ~root=splice_root,
              )
            ),
          )
        | None =>
          Error(
            Action.Failure.Composition_action_failure(
              "Inserted code failed to parse."
              ++ reserved_word_note(code)
              ++ parse_hint(),
            ),
          )
        };
      };

    let destruct =
        (
          ~defs_exclude_bodies: bool,
          z: Zipper.t,
          target_id: Id.t,
          syntax: CachedSyntax.t,
        ) => {
      switch (
        Select.term(
          ~defs_exclude_bodies,
          ~case_rules=false,
          syntax.term_data,
          target_id,
          z,
        )
      ) {
      | Some(z') =>
        /* Delete the selected term and regrout, without the keystroke
           path's token merge (Destruct.go): a deleted term leaves a hole
           between its neighbours, never a fused token. In a tight module,
           `;let y = 2;` would otherwise leave one `;;` token. */
        Grout.suppressed_space := None;
        switch (Destruct.destruct(Left, z', ~root=Exp)) {
        | None => Error(Action.Failure.Cant_destruct)
        | Some(z'') =>
          Ok(
            z''
            |> Zipper.remold_regrout(Left, ~root=Exp)
            |> Zipper.rescan_reassemble(Left, ~root=Exp),
          )
        };
      | None => Error(Action.Failure.Cant_select)
      };
    };

    let overwrite_term =
        (
          ~root=Sort.Exp,
          z: Zipper.t,
          target_id: Id.t,
          code: string,
          defs_exclude_bodies: bool,
          syntax: CachedSyntax.t,
        ) => {
      // Select the respective term (in this case the definition term)
      switch (
        Select.term(
          ~defs_exclude_bodies,
          ~case_rules=false,
          syntax.term_data, // todo: not sure about this arg
          target_id,
          z,
        )
      ) {
      | Some(z') =>
        // Paste the code over the selected tile
        introduce(~root, ~fast=true, z', code)
      | None => Error(Action.Failure.Cant_select)
      };
    };
    /* Insert a new module member adjacent to an existing one. Collapse the
       member's span to the near edge, then let the separator anchor the
       splice: after → ";" ++ ws ++ code (ws a space or newline; the member's
       original following `;` — or `}` for the last member — ends the new
       code), before → code ++ ";" ++ ws. `introduce` trims leading whitespace, so the `;` must lead.
       The new join then copies a neighbouring one (copy_joins); the
       joiner here is the fallback for a body with no other join. */
    /* Member boundaries: `;` at bracket depth 0, outside strings and
       single-line #...# comments. */
    let split_members = (code: string): list(string) => {
      let n = String.length(code);
      let parts = ref([])
      and start = ref(0)
      and depth = ref(0)
      and in_str = ref(false)
      and in_comment = ref(false);
      let i = ref(0);
      while (i^ < n) {
        let c = code.[i^];
        if (in_comment^) {
          if (c == '#' || c == '\n') {
            in_comment := false;
          };
        } else if (in_str^) {
          if (c == '\\') {
            incr(i);
          } else if (c == '"') {
            in_str := false;
          };
        } else {
          switch (c) {
          | '#' => in_comment := true
          | '"' => in_str := true
          | '('
          | '['
          | '{' => incr(depth)
          | ')'
          | ']'
          | '}' => decr(depth)
          | ';' when depth^ == 0 =>
            parts :=
              [String.sub(code, ~pos=start^, ~len=i^ - start^), ...parts^];
            start := i^ + 1;
          | _ => ()
          };
        };
        incr(i);
      };
      let last = String.sub(code, ~pos=start^, ~len=n - start^);
      List.rev([last, ...parts^])
      |> List.map(~f=String.strip)
      |> List.filter(~f=m => !String.is_empty(m));
    };

    let insert_member =
        (
          ~root=Sort.Mod,
          ~fast=true,
          z: Zipper.t,
          target_id: Id.t,
          code: string,
          d: Direction.t,
          syntax: CachedSyntax.t,
        ) => {
      switch (
        Select.term(
          ~defs_exclude_bodies=true,
          ~case_rules=false,
          syntax.term_data,
          target_id,
          z,
        )
      ) {
      | None => Error(Action.Failure.Cant_select)
      | Some(z_sel) =>
        let z_caret = Zipper.directional_unselect(d, z_sel);
        /* Mod root so the member `;` molds as the member separator, not
           the Exp sequence operator. */
        /* one member at a time: a chunk of several members parsed together
           at Mod root tripped the incremental molding of the later members
           (their case-rule patterns came out Exp — dungeon runs, `nth`);
           each member alone parses reliably, and the caret lands after each
           splice exactly where the next one goes */
        let members =
          switch (split_members(code)) {
          | [] => [code]
          | ms => ms
          };
        /* single-line module bodies stay single-line */
        let ws = {
          let (l, r) = z_caret.relatives.siblings;
          spans_lines(l @ r) ? "\n" : " ";
        };
        List.fold(members, ~init=Ok(z_caret), ~f=(acc, m) =>
          switch (acc) {
          | Error(e) => Error(e)
          | Ok(z) =>
            introduce(
              ~root,
              ~fast,
              ~keep_edge_ws=true,
              z,
              d == Left ? m ++ ";" ++ ws : ";" ++ ws ++ m,
            )
          }
        );
      };
    };

    let insert_term =
        (
          z: Zipper.t,
          target_id: Id.t,
          code: string,
          d: Direction.t,
          syntax: CachedSyntax.t,
        ) => {
      switch (
        // ' let a = 0 in'
        Select.term(
          ~defs_exclude_bodies=true,
          ~case_rules=false,
          syntax.term_data, // todo: not sure about this arg, is it right?
          target_id,
          z,
        )
      ) {
      | Some(z') =>
        switch (Move.by_token(d, z')) {
        | Some(z'') => introduce(~fast=true, ~keep_edge_ws=true, z'', code)
        | None => Error(Action.Failure.Cant_move)
        }
      | None => Error(Action.Failure.Cant_select)
      };
    };
  };

  let edit_dispatch =
      (
        ~e: Action.Structural.t,
        ~initial_z: Zipper.t,
        ~initial_node_map: node_map,
        ~initial_info_map: Id.Map.t(Info.t),
        ~syntax: CachedSyntax.t,
        ~mk_statics: Zipper.t => StaticsBase.Map.t,
      ) => {
    switch (e) {
    | Update(Definition, path, code) =>
      let initial_node = path_to_node(initial_node_map, path);
      let target_id = Utils.get_inner_term_id(Def, initial_node);
      switch (
        PerfTimer.time("overwrite", () =>
          PerformUtils.overwrite_term(
            initial_z,
            target_id,
            code,
            false,
            syntax,
          )
        )
      ) {
      | Error(e) => Error(e)
      | Ok(new_z) =>
        let new_info_map = mk_statics(new_z);
        switch (build(new_z, new_info_map)) {
        | None => Error(Action.Failure.Cant_derive_local_AST_information)
        | Some(new_node_map) =>
          switch (
            PerformUtils.static_error_check(
              ~edit_action=e,
              ~initial_node=Some(initial_node),
              ~initial_info_map,
              ~new_node=node_of_cursor(new_node_map, new_z, new_info_map),
              ~new_info_map,
            )
          ) {
          | Some(e) =>
            Error(
              Action.Failure.Composition_action_failure(
                e
                ++ PerformUtils.reserved_word_note(code)
                ++ PerformUtils.parse_hint(),
              ),
            )
          | None =>
            let z_after_projectors =
              try({
                let fresh_syn = CachedSyntax.init(new_z);
                let binding_node = path_to_node(new_node_map, path);
                let def_id = Utils.get_inner_term_id(Def, binding_node);
                switch (
                  Select.term(
                    ~defs_exclude_bodies=false,
                    ~case_rules=false,
                    fresh_syn.term_data,
                    def_id,
                    new_z,
                  )
                ) {
                | None => new_z
                | Some(z_sel) =>
                  let seg = z_sel.selection.content;
                  let focus = z_sel.selection.focus;
                  let (z_sel', new_seg, did_change) =
                    ProjectorPerform.revalidate_projectors_in_segment(
                      z_sel,
                      seg,
                    );
                  did_change
                    ? Zipper.replace_selection(focus, new_seg, z_sel') : new_z;
                };
              }) {
              | Failure(_) => new_z
              };
            Ok(z_after_projectors);
          }
        };
      };
    | Update(Body, path, code)
        when Utils.is_module_member(path_to_node(initial_node_map, path)) =>
      ignore(code);
      Utils.member_body_error("update the body");
    | Update(Body, path, code) =>
      let initial_node = path_to_node(initial_node_map, path);
      let target_id = Utils.get_inner_term_id(Body, initial_node);
      switch (
        PerfTimer.time("overwrite", () =>
          PerformUtils.overwrite_term(
            initial_z,
            target_id,
            code,
            false,
            syntax,
          )
        )
      ) {
      | Error(e) => Error(e)
      | Ok(new_z) =>
        let new_info_map = mk_statics(new_z);
        switch (build(new_z, new_info_map)) {
        | None => Error(Action.Failure.Cant_derive_local_AST_information)
        | Some(new_node_map) =>
          switch (
            PerformUtils.static_error_check(
              ~edit_action=e,
              ~initial_node=Some(initial_node),
              ~initial_info_map,
              ~new_node=node_of_cursor(new_node_map, new_z, new_info_map),
              ~new_info_map,
            )
          ) {
          | Some(e) =>
            Error(
              Action.Failure.Composition_action_failure(
                e
                ++ PerformUtils.reserved_word_note(code)
                ++ PerformUtils.parse_hint(),
              ),
            )
          | None => Ok(new_z)
          }
        };
      };
    | Update(Pattern, path, code) =>
      let initial_node = path_to_node(initial_node_map, path);
      let target_id = Utils.get_inner_term_id(Pat, initial_node);
      let old_pat =
        StaticsBase.Map.lookup(target_id, initial_info_map)
        |> OptUtil.get_or_fail(
             "Failed trying to rename all occurences of the pattern. Could not find the old pattern in the statics map.",
           );
      switch (
        PerfTimer.time("overwrite", () =>
          PerformUtils.overwrite_term(
            initial_z,
            target_id,
            code,
            false,
            syntax,
          )
        )
      ) {
      | Error(e) => Error(e)
      | Ok(new_z) =>
        let new_info_map = mk_statics(new_z);
        switch (build(new_z, new_info_map)) {
        | None => Error(Action.Failure.Cant_derive_local_AST_information)
        | Some(new_node_map) =>
          let new_node = node_of_cursor(new_node_map, new_z, new_info_map);
          switch (
            PerformUtils.static_error_check(
              ~edit_action=e,
              ~initial_info_map,
              ~initial_node=Some(initial_node),
              ~new_info_map,
              ~new_node,
            )
          ) {
          | Some(e) =>
            Error(
              Action.Failure.Composition_action_failure(
                e
                ++ PerformUtils.reserved_word_note(code)
                ++ PerformUtils.parse_hint(),
              ),
            )
          | None =>
            let new_target_id = Utils.get_inner_term_id(Pat, new_node);
            let new_pat =
              StaticsBase.Map.lookup(new_target_id, new_info_map)
              |> OptUtil.get_or_fail(
                   "Failed trying to rename all occurences of the pattern. Could not find the new pattern in the statics map.",
                 );
            let old_names = GeneralTreeUtils.get_var_names_from_pat(old_pat);
            let new_names = GeneralTreeUtils.get_var_names_from_pat(new_pat);
            /* Old pattern binding no names (hole/wild) has no use sites to
               rewrite; any other bound-name count change makes old→new use
               site mapping ambiguous, so reject rather than silently leaving
               stale references. */
            if (old_names != []
                && List.length(old_names) != List.length(new_names)) {
              Error(
                Action.Failure.Composition_action_failure(
                  "Cannot rewrite use sites: the old pattern binds "
                  ++ string_of_int(List.length(old_names))
                  ++ " name(s) ("
                  ++ String.concat(~sep=", ", old_names)
                  ++ ") but the new pattern binds "
                  ++ string_of_int(List.length(new_names))
                  ++ " ("
                  ++ String.concat(~sep=", ", new_names)
                  ++ "). Keep the same number of bound names, or update the definition and body references explicitly.",
                ),
              );
            } else {
              /* Capture pre-check: statics won't flag capture (the reference
                 still resolves), so reject genuinely-new names that already
                 occur anywhere in this binding's scope. Conservative:
                 over-rejects some shadow-safe cases. */
              let added_names =
                List.filter(
                  ~f=n => !List.mem(old_names, n, ~equal=Poly.equal),
                  new_names,
                );
              let scope_root = id_of(initial_node);
              let taken_name =
                List.find(
                  ~f=
                    GeneralTreeUtils.name_occurs_within(
                      ~root_id=scope_root,
                      ~info_map=initial_info_map,
                    ),
                  added_names,
                );
              switch (taken_name) {
              | Some(name) =>
                Error(
                  Action.Failure.Composition_action_failure(
                    "Not renaming to \""
                    ++ name
                    ++ "\": that name already occurs as a binder or variable reference within this binding's scope, so the rename could silently change which binding existing references point to. Choose a name that is unused in this scope.",
                  ),
                )
              | None =>
                /* Hybrid refs: pre-edit [[co_ctx]] for the filter, post-edit
                   term + [[new_info_map]] for the body, so renames see stale
                   spellings but paths stay consistent after follow-up edits
                   (see [[GeneralTreeUtils.get_refs_to_after_pattern_edit]]). */
                let final_z =
                  old_names == []
                    ? new_z
                    : GeneralTreeUtils.update_use_sites_of_pat(
                        ~z=new_z,
                        ~co_ctx=
                          GeneralTreeUtils.get_refs_to_after_pattern_edit(
                            ~pre_edit_let_info=initial_node.info,
                            ~post_edit_let_info=new_node.info,
                            new_info_map,
                          ),
                        ~old_names,
                        ~new_names,
                      );
                /* Belt-and-suspenders: re-validate after the use-site rewrite;
                   anything the pre-checks missed must not grow the error count. */
                let initial_errors =
                  PerfTimer.time("errors", () =>
                    ErrorPrint.all(initial_info_map)
                  );
                let final_errors =
                  PerfTimer.time("errors", () =>
                    ErrorPrint.all(mk_statics(final_z))
                  );
                if (List.length(final_errors) > List.length(initial_errors)) {
                  Error(
                    Action.Failure.Composition_action_failure(
                      "Not applying the rename: rewriting the use sites would introduce new static error(s): "
                      ++ String.concat(~sep=", ", final_errors),
                    ),
                  );
                } else {
                  Ok(final_z);
                };
              };
            };
          };
        };
      };
    | Update(BindingClause, path, code) =>
      let initial_node = path_to_node(initial_node_map, path);
      let target_id = path_to_id(initial_node_map, path);
      let root = Utils.is_module_member(initial_node) ? Sort.Mod : Sort.Exp;
      switch (
        PerformUtils.overwrite_term(
          ~root,
          initial_z,
          target_id,
          code,
          true,
          syntax,
        )
      ) {
      | Error(e) => Error(e)
      | Ok(new_z) =>
        let new_info_map = mk_statics(new_z);
        switch (build(new_z, new_info_map)) {
        | None => Error(Action.Failure.Cant_derive_local_AST_information)
        | Some(new_node_map) =>
          switch (
            PerformUtils.static_error_check(
              ~edit_action=e,
              ~initial_info_map,
              ~initial_node=Some(initial_node),
              ~new_info_map,
              ~new_node=node_of_cursor(new_node_map, new_z, new_info_map),
            )
          ) {
          | Some(e) =>
            Error(
              Action.Failure.Composition_action_failure(
                e
                ++ PerformUtils.reserved_word_note(code)
                ++ PerformUtils.parse_hint(),
              ),
            )
          | None => Ok(new_z)
          }
        };
      };
    | Insert(Before, path, code) =>
      // todo: figure out a better method than magic space
      let target_id = path_to_id(initial_node_map, path);
      let is_member =
        Utils.is_module_member(path_to_node(initial_node_map, path));
      switch (
        is_member
          ? PerformUtils.insert_member(
              initial_z,
              target_id,
              code,
              Direction.Left,
              syntax,
            )
          : PerformUtils.insert_term(
              initial_z,
              target_id,
              "\n" ++ code ++ "\n",
              Direction.Left,
              syntax,
            )
      ) {
      | Error(e) => Error(e)
      | Ok(new_z) =>
        let new_info_map = mk_statics(new_z);
        let old_errors =
          PerfTimer.time("errors", () => ErrorPrint.all(initial_info_map));
        let new_errors =
          PerfTimer.time("errors", () => ErrorPrint.all(new_info_map));
        if (List.length(new_errors) > List.length(old_errors)) {
          Error(
            Action.Failure.Composition_action_failure(
              "Not applying the action you requested as it would introduce new static error(s): "
              ++ String.concat(~sep=", ", new_errors)
              ++ PerformUtils.reserved_word_note(code),
            ),
          );
        } else {
          Ok(new_z);
        };
      };
    | Insert(After, path, code) =>
      // todo: figure out a better method than magic space
      let target_id = path_to_id(initial_node_map, path);
      let is_member =
        Utils.is_module_member(path_to_node(initial_node_map, path));
      switch (
        is_member
          ? PerformUtils.insert_member(
              initial_z,
              target_id,
              code,
              Direction.Right,
              syntax,
            )
          : PerformUtils.insert_term(
              initial_z,
              target_id,
              "\n" ++ code ++ "\n",
              Direction.Right,
              syntax,
            )
      ) {
      | Error(e) => Error(e)
      | Ok(new_z) =>
        let new_info_map = mk_statics(new_z);
        let old_errors =
          PerfTimer.time("errors", () => ErrorPrint.all(initial_info_map));
        let new_errors =
          PerfTimer.time("errors", () => ErrorPrint.all(new_info_map));
        if (List.length(new_errors) > List.length(old_errors)) {
          Error(
            Action.Failure.Composition_action_failure(
              "Not applying the action you requested as it would introduce new static error(s): "
              ++ String.concat(~sep=", ", new_errors)
              ++ PerformUtils.reserved_word_note(code),
            ),
          );
        } else {
          Ok(new_z);
        };
      };
    | Delete(BindingClause, path) =>
      let target_id = path_to_id(initial_node_map, path);
      PerformUtils.destruct(
        ~defs_exclude_bodies=true,
        initial_z,
        target_id,
        syntax,
      );
    | Delete(Body, path)
        when Utils.is_module_member(path_to_node(initial_node_map, path)) =>
      Utils.member_body_error("delete the body")
    | Delete(Body, path) =>
      let node = path_to_node(initial_node_map, path);
      let target_id = Utils.get_inner_term_id(Body, node);
      PerformUtils.destruct(
        ~defs_exclude_bodies=false,
        initial_z,
        target_id,
        syntax,
      );
    | Delete(Definition | Pattern, _) =>
      Error(
        Action.Failure.Composition_action_failure(
          "Deleting a definition or pattern is not yet implemented.",
        ),
      )
    };
  };

  let composition_dispatch =
      (
        ~initial_info_map: option(StaticsBase.Map.t)=None,
        a: Action.Structural.t,
        syntax: CachedSyntax.t,
        z: Zipper.t,
        mk_statics: Zipper.t => StaticsBase.Map.t,
      ) => {
    /* the editor's map for this very zipper when the caller has one
       (saves a full statics pass per tool); else compute */
    let initial_info_map =
      switch (initial_info_map) {
      | Some(m) => m
      | None => mk_statics(z)
      };
    switch (build(z, initial_info_map)) {
    | None => Error(Action.Failure.Cant_derive_local_AST_information)
    | Some(initial_node_map) =>
      edit_dispatch(
        ~e=a,
        ~initial_z=z,
        ~initial_node_map,
        ~initial_info_map,
        ~syntax,
        ~mk_statics,
      )
    };
  };

  let go =
      (
        ~mk_statics: Zipper.t => StaticsBase.Map.t,
        ~initial_info_map: option(StaticsBase.Map.t),
        ~syntax: CachedSyntax.t,
        ~z: Zipper.t,
        ~a: Action.Structural.t,
      )
      : result(Zipper.t, Action.Failure.t) => {
    let res =
      try(
        switch (
          composition_dispatch(~initial_info_map, a, syntax, z, mk_statics)
        ) {
        | Ok(new_z) =>
          Ok(
            PerfTimer.time("normalize", () =>
              PerformUtils.materialize_and_normalize(~before=z, new_z)
            ),
          )
        | Error(e) => Error(e)
        }
      ) {
      | Failure(e) =>
        /* an exception out of a structural action is OUR bug: dump the
           pre-action program and the action so it can be replayed in a test */
        Js_of_ocaml.(
          Firebug.console##error_3(
            Js.string("[structural action] Failure: " ++ e),
            Js.string(Action.Structural.show(a)),
            Js.string(Printer.of_zipper(~holes="?", z)),
          )
        );
        Error(Action.Failure.Composition_action_failure(e));
      };

    res;
  };
};

module Public = {
  let mk_statics_with = (settings: Language.CoreSettings.t, z: Zipper.t) =>
    Language.(
      fst(
        Statics.mk(
          settings,
          Builtins.ctx_init(Some(Operators.default_mode)),
          MakeTerm.from_zip_for_sem(z, ~root=Exp).term,
        ),
      )
    );
  let mk_statics = (z: Zipper.t): Language.StaticsBase.Map.t =>
    mk_statics_with(Language.CoreSettings.on, z);
  let go =
    Local.go(
      ~mk_statics=z => PerfTimer.time("statics", () => mk_statics(z)),
      ~initial_info_map=None,
    );
  /* With the editor's statics for this zipper in hand (CachedStatics.
     for_zipper), both maps of the error check are computed the editor's
     way — same settings — so the comparison stays fair while the initial
     pass is skipped. */
  let go_with_editor_statics =
      (~settings: Language.CoreSettings.t, ~initial: CachedStatics.t) =>
    Local.go(
      ~mk_statics=
        z =>
          PerfTimer.time("statics", () => {
            /* The full record, computed with the editor's settings and
               offered: the editor's recompute for this program takes it
               instead of running statics again */
            let full =
              CachedStatics.init(
                ~settings,
                ~is_dynamic_term=false,
                ~stitch=x => x,
                ~root=Sort.Exp,
                z,
              );
            CachedStatics.offer(~settings, z, full);
            full.info_map;
          }),
      ~initial_info_map=Some(initial.info_map),
    );
};
