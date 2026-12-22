open Util;
open Language;
open Poly;

/* ---------- Problem category ---------- */

[@deriving (show({ with_path: false }), sexp, yojson, enumerate)]
type problem_category =
  | Syntax
  | Hole
  | Static
  | Warning
  | Projector;

/* ---------- Problem data types ---------- */

type problem_source =
  | Structural(string)
  | FromInfo(Info.t)
  | FromProjector(ProjectorKind.t, ProjectorBase.error);

type problem = {
  id: Id.t,
  category: problem_category,
  source: problem_source,
};

/* ---------- Problem context ---------- */

type problem_context = {
  info_map: Statics.Map.t,
  syntax_error_ids: list((Id.t, Info.t)),
  hole_ids: list(Grout.t),
  concave_holes: list(Grout.t),
  static_error_ids: list((Id.t, Info.t)),
  warning_ids: list((Id.t, Info.t)),
  projector_errors: list((Id.t, ProjectorKind.t, ProjectorBase.error)),
  segment: Segment.t,
  measured: Measured.t,
  row_to_line: int => option(int),
  pos: Id.t => Point.t,
  /* Nearest ancestor of id (including id itself) that appears in
     `measured`. Ids beneath a projector are absent from `measured` but
     still live in the editor's term; this resolver lets the sidebar
     attribute such problems to the projector's visible line. */
  nearest_measured_id: Id.t => option(Id.t),
};

/* `id`, or its nearest ancestor present in `measured`. */
let nearest_measured_id = ErrorSites.located;

let make_problem_context =
    (
      ~display_warnings: bool,
      ~statics: CachedStatics.t,
      ~syntax: CachedSyntax.t,
    )
    : problem_context => {
  let measured = syntax.main_splice.measured;
  /* Build row→display-line mapping: skip empty rows added by projectors */
  let row_to_line = {
    let reversed = List.rev(measured.piece_rows);
    let (line_numbers_rev, _) =
      List.fold_left(
        ~f=
          ((acc, line_count), row) =>
            switch (row) {
            | [] => ([None, ...acc], line_count)
            | _ => ([Some(line_count), ...acc], line_count + 1)
            },
        ~init=([], 1),
        reversed,
      );
    let mapping = Array.of_list(List.rev(line_numbers_rev));
    let num_rows = Array.length(mapping);
    row => row >= 0 && row < num_rows ? mapping[row] : None;
  };
  let info_map = statics.info_map;
  let resolve_nearest = id => nearest_measured_id(~info_map, ~measured, id);
  let pos = id =>
    switch (
      Option.bind(resolve_nearest(id), ~f=anc =>
        Measured.find_by_id(anc, measured)
      )
    ) {
    | Some(m) => m.origin
    | None => {
        row: Int.max_value,
        col: Int.max_value,
      }
    };
  /* Statics may span multiple editors; restrict ids to this editor's
     own term so problems don't leak across groups. */
  let id_in_this_editor = id =>
    Option.is_some(TermData.root_piece(id, syntax.term_data));
  /* One error, one row. A transparent wrapper re-states the marks of the
     term it wraps (`Parens` and `Projector` in Statics pass `~marks`
     straight through), so a single error occupies a chain of nested ids:
     `(y)` carries the free-variable mark on the variable AND on the
     parens, and a projected livelit use carries the expansion mark on
     `^name(model)` AND on the projector around it. Statics hands the
     wrapper the child's mark list itself, so physical equality picks out
     exactly the ids that inherited a mark and never two equal-looking
     marks on unrelated terms. */
  let inherits_marks = (marks: list(Mark.t), id: Id.t): bool =>
    switch (Statics.Map.lookup(id, info_map)) {
    | Some(anc) => Info.marks_of(anc) === marks
    | None => false
    };
  let wrappers_of = (id: Id.t): list(Id.t) =>
    switch (Option.map(Statics.Map.lookup(id, info_map), ~f=Info.marks_of)) {
    /* An error reported without marks (Drv) has no chain to collapse;
       [] is physically equal to every other [], so never compare it. */
    | None
    | Some([]) => []
    | Some(marks) =>
      Statics.Map.ancestors_of(id, info_map)
      |> List.filter(~f=inherits_marks(marks))
    };
  /* The innermost id of a chain owns the mark; the wrappers above it are
     the ones to drop. */
  let inherited =
    List.fold_left(statics.error_ids, ~init=Id.Set.empty, ~f=(acc, id) =>
        List.fold_left(wrappers_of(id), ~init=acc, ~f=(acc, anc) => Id.Set.add(anc, acc)));
  /* Ids under a projector are invisible — absent from `measured` — so
     when the owner of a mark is hidden, report the innermost wrapper the
     user can actually see instead of the owner itself. */
  let reported_id = (id: Id.t): Id.t =>
    switch (Measured.find_by_id(id, measured)) {
    | Some(_) => id
    | None =>
      wrappers_of(id)
      |> List.find(~f=anc => Measured.find_by_id(anc, measured) != None)
      |> Option.value(~default=id)
    };
  /* Partition error_ids into syntax and static in a single pass */
  let (syntax_error_ids, static_error_ids) =
    List.fold_right(
      ~f=
        (id, (syn, stat)) =>
          /* Each problem keeps its own id: several can be folded into one
             projector. Whether it is in this editor is judged where it is
             shown, as syntax a projector folds away has no piece here. */
          switch (Statics.Map.lookup(id, info_map), resolve_nearest(id)) {
          | (Some(ci), Some(shown))
              when Info.is_error(ci) && id_in_this_editor(shown) =>
            if (Info.is_syntax_error(ci)) {
              ([(id, ci), ...syn], stat);
            } else {
              (syn, [(id, ci), ...stat]);
            }
          | _ => (syn, stat)
          },
      ~init=([], []),
      statics.error_ids,
    );
  /* Collect warning ids with their info */
  let warning_ids =
    if (display_warnings) {
      List.filter_map(
        ~f=
          id =>
            switch (Statics.Map.lookup(id, info_map), resolve_nearest(id)) {
            | (Some(ci), Some(shown))
                when Info.is_warning(ci) && id_in_this_editor(shown) =>
              Some((id, ci))
            | _ => None
            },
        statics.warning_ids,
      );
    } else {
      [];
    };
  /* Collect holes once and partition into convex (empty holes) and concave (missing operators) */
  let all_holes = Segment.holes(syntax.main_splice.segment);
  let (hole_ids, concave_holes) =
    List.partition_tf(~f=(g: Grout.t) => g.shape == Convex, all_holes);
  /* Collect projector errors with their kinds */
  let projector_errors =
    Id.Map.fold(
      syntax.projector_errors,
      ~init=[],
      ~f=(~key as id, ~data as err: ProjectorBase.error, acc) =>
      switch (Id.Map.find(syntax.projectors, id)) {
      | Some(p) => [(id, p.kind, err), ...acc]
      | None => acc
      }
    );
  {
    info_map,
    syntax_error_ids,
    hole_ids,
    concave_holes,
    static_error_ids,
    warning_ids,
    projector_errors,
    segment: syntax.main_splice.segment,
    measured,
    row_to_line,
    pos,
    nearest_measured_id: resolve_nearest,
  };
};

/* ---------- Per-category collection (lazy) ---------- */

let collect_category =
    (ctx: problem_context, cat: problem_category): Sequence.t(problem) =>
  switch (cat) {
  | Syntax =>
    let grout_seq =
      ctx.concave_holes
      |> Sequence.of_list
      |> Sequence.map(~f=(g: Grout.t) =>
           {
             id: g.id,
             category: Syntax,
             source: Structural("Missing operator"),
           }
         );
    let incomplete_seq =
      Segment.incomplete_tiles_deep(ctx.segment)
      |> Sequence.of_list
      |> Sequence.map(~f=(t: Tile.t) => {
           let all_indices = List.init(Tile.arity(t), ~f=Fn.id);
           let missing_labels =
             List.filter(
               ~f=i => !List.mem(t.shards, i, ~equal=Int.equal),
               all_indices,
             )
             |> List.map(~f=i => Tile.token(t, i));
           let description =
             "Incomplete: missing "
             ++ String.concat(~sep=", ", missing_labels);
           {
             id: t.id,
             category: Syntax,
             source: Structural(description),
           };
         });
    let syntax_info_seq =
      ctx.syntax_error_ids
      |> Sequence.of_list
      |> Sequence.map(~f=((id, ci)) =>
           {
             id,
             category: Syntax,
             source: FromInfo(ci),
           }
         );
    Sequence.append(
      grout_seq,
      Sequence.append(incomplete_seq, syntax_info_seq),
    );
  | Hole =>
    ctx.hole_ids
    |> Sequence.of_list
    |> Sequence.map(~f=(g: Grout.t) =>
         {
           id: g.id,
           category: Hole,
           source: Structural("Empty hole"),
         }
       )
  | Static =>
    ctx.static_error_ids
    |> Sequence.of_list
    |> Sequence.map(~f=((id, ci)) =>
         {
           id,
           category: Static,
           source: FromInfo(ci),
         }
       )
  | Warning =>
    ctx.warning_ids
    |> Sequence.of_list
    |> Sequence.map(~f=((id, ci)) =>
         {
           id,
           category: Warning,
           source: FromInfo(ci),
         }
       )
  | Projector =>
    ctx.projector_errors
    |> Sequence.of_list
    |> Sequence.map(~f=((id, kind, err)) =>
         {
           id,
           category: Projector,
           source: FromProjector(kind, err),
         }
       )
  };

/* ---------- Convenience: all problems ---------- */

let collect_all_problems = (ctx: problem_context): list(problem) => {
  [Syntax, Hole, Static, Warning, Projector]
  |> List.concat_map(~f=cat => collect_category(ctx, cat) |> Sequence.to_list);
};

/* ---------- Grouped multi-editor collection ---------- */

/* One editor contributing problems to a sidebar group. */
type editor_source = {
  statics: CachedStatics.t,
  syntax: CachedSyntax.t,
};

/* Input for one section of the Problems sidebar. A group with multiple
   sources renders as one section; L# labels are suppressed in that case
   because they would refer to different editors' geometries. */
type editor_group_input = {
  label: option(string),
  sources: list(editor_source),
};

/* A problem paired with the geometry of the source editor it came from,
   so the view can resolve fold-projector ancestors and render L# labels
   without needing to know which editor in a group the problem originated
   in. */
type located_problem = {
  problem,
  measured: Measured.t,
  row_to_line: int => option(int),
  /* See `problem_context.nearest_measured_id`. */
  nearest_measured_id: Id.t => option(Id.t),
  pos: Point.t,
};

/* Problems for one sidebar section. `single_source` is true iff the group
   came from exactly one editor, and drives whether the view shows L#
   labels. */
type problem_group = {
  label: option(string),
  single_source: bool,
  problems_by_category: list((problem_category, list(located_problem))),
  counts: list((problem_category, int)),
};

/* Top-level payload for the Problems sidebar. `counts` is aggregated
   across groups (drives the tab badge). */
type problem_collection = {
  groups: list(problem_group),
  counts: list((problem_category, int)),
};

/* Collect problems across several sidebar groups into a single coherent
   payload. De-duplicates by `(id, category)` in caller-provided order
   (groups in order, sources within each group in order) — the first
   source to claim a given (id, category) keeps it. This handles editors
   that share an underlying zipper (e.g. exercise `user_tests` and
   `test_validation` share `your_tests.tests`, so hole/syntax ids
   coincide): shared structural problems land in exactly one group while
   any context-specific static error still surfaces in the group where it
   actually occurs. */
let make =
    (~display_warnings: bool, inputs: list(editor_group_input))
    : problem_collection => {
  let seen: Hash_set.t((Id.t, problem_category)) = Hash_set.Poly.create();
  let collect_source = (source: editor_source) => {
    let ctx =
      make_problem_context(
        ~display_warnings,
        ~statics=source.statics,
        ~syntax=source.syntax,
      );
    let problems_by_category =
      List.map(
        ~f=
          cat => {
            let deduped =
              collect_category(ctx, cat)
              |> Sequence.filter(~f=(p: problem) => {
                   let key = (p.id, cat);
                   if (Hash_set.mem(seen, key)) {
                     false;
                   } else {
                     Hash_set.add(seen, key);
                     true;
                   };
                 })
              |> Sequence.to_list;
            let located =
              deduped
              |> List.map(~f=p =>
                   {
                     problem: p,
                     measured: ctx.measured,
                     row_to_line: ctx.row_to_line,
                     nearest_measured_id: ctx.nearest_measured_id,
                     pos: ctx.pos(p.id),
                   }
                 )
              |> List.sort(~compare=(a, b) => compare(a.pos, b.pos));
            (cat, located);
          },
        [Syntax, Hole, Static, Warning],
      );
    problems_by_category;
  };
  let groups =
    List.map(
      ~f=
        (input: editor_group_input) => {
          let per_source = List.map(~f=collect_source, input.sources);
          /* Concat per-source problems per category, preserving input
             order across sources. */
          let problems_by_category =
            List.map(
              ~f=
                cat =>
                  (
                    cat,
                    List.concat_map(
                      ~f=
                        pbc =>
                          Option.value(
                            List.Assoc.find(pbc, cat, ~equal=Poly.equal),
                            ~default=[],
                          ),
                      per_source,
                    ),
                  ),
              [Syntax, Hole, Static, Warning],
            );
          let counts =
            List.map(
              ~f=((cat, ps)) => (cat, List.length(ps)),
              problems_by_category,
            );
          {
            label: input.label,
            single_source:
              switch (input.sources) {
              | []
              | [_] => true
              | _ => false
              },
            problems_by_category,
            counts,
          };
        },
      inputs,
    );
  let counts =
    [Syntax, Hole, Static, Warning]
    |> List.map(~f=cat =>
         (
           cat,
           List.sum((module Int), groups, ~f=(g: problem_group) =>
             Option.value(
               List.Assoc.find(g.counts, cat, ~equal=Poly.equal),
               ~default=0,
             )
           ),
         )
       );
  {
    groups,
    counts,
  };
};
