open Util;
open Language;
module Q = PageStatics;
let values = m => List.map(Id.Map.to_alist(m), ~f=snd);

/* The page names pieces. Only the worker knows which other sites those
   names lead to. No source segment or editor crosses in this question. */
[@deriving sexp]
type question = {
  indicated: option(Id.t),
  nearby: list(Id.t),
  projections: list(Id.t),
};

let question = (editor: Editor.t) => {
  let z = Zipper.clear_unparsed_buffer(editor.state.zipper);
  let syntax = editor.syntax;
  let siblings = ZipperBase.sibs_with_sel(z);
  let (left, right) = Siblings.neighbors(Siblings.trim_secondary(siblings));
  let piece_id = Option.map(~f=Piece.id);
  let selection =
    Selection.is_empty(z.selection) || Selection.is_buffer(z.selection)
      ? None
      : (
        try(
          Some(
            Segment.root_id(
              Segment.skel(z.selection.content),
              z.selection.content,
            ),
          )
        ) {
        | _ => None
        }
      );
  {
    indicated: Indicated.site(z),
    nearby:
      List.filter_opt([
        Indicated.index(z),
        piece_id(left),
        piece_id(right),
        piece_id(Siblings.neighbor(Left, z.relatives.siblings)),
        selection,
      ])
      @ syntax.projector_list,
    projections:
      Option.to_list(selection)
      @ List.filter_map(
          values(syntax.projectors),
          ~f=ProjectorInfo.projection_id,
        ),
  };
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  errors: list(Id.t),
  warnings: list(Id.t),
  details: list((Id.t, bool, Info.t)),
  relations: CachedStatics.relations,
};

/* Contexts share the built-in suffix. Strip it once per distinct prefix
   and reattach the local suffix at delivery. A context without this suffix
   (e.g. a closed environment) travels unchanged. */
let builtins = Builtins.ctx_init(Some(Int));
let answer = (q, cache: CachedStatics.t) => {
  let source = Q.of_cache(cache);
  let { PageStatics.errors, warnings } = Q.marks(source);
  let sites =
    Option.value_map(q.indicated, ~default=Id.Map.empty, ~f=id =>
      Id.Map.set(Id.Map.empty, ~key=id, ~data=Q.items(Q.sites(source, id)))
    );
  let collect = (ids, get) =>
    List.fold(ids, ~init=Id.Map.empty, ~f=(map, id) =>
      Option.value_map(get(id), ~default=map, ~f=data =>
        Id.Map.set(map, ~key=id, ~data)
      )
    );
  let sorts = collect(List.concat(values(sites)), Q.sort(source));
  let projections =
    collect(q.projections, id => Q.optional(Q.projection(source, id)));
  let focus =
    Option.to_list(q.indicated) @ q.nearby @ Id.Map.keys(cache.probe_ids);
  let related =
    List.concat_map(
      focus,
      ~f=id => {
        let children =
          switch (Q.lookup(id, source)) {
          | Some(InfoExp({ user_term: { term: Dot(_, label), _ }, _ }))
          | Some(
              InfoTyp({
                user_term: { term: ProdProjection(_, label), _ },
                _,
              }),
            ) => [
              Label.rep_id(label),
            ]
          | Some(InfoExp({ user_term: { term: Parens(child), _ }, _ })) => [
              Exp.rep_id(child),
            ]
          | Some(InfoExp({ user_term: { term: Ap(_, fn, _), _ }, _ })) => [
              Exp.rep_id(fn),
            ]
          | _ => []
          };
        let parent =
          Option.bind(Q.parent(source, id), ~f=parent =>
            switch (Q.lookup(parent, source)) {
            /* A let includes the rest of the file. Its body is not a local detail. */
            | Some(
                InfoExp({
                  user_term: { term: Let(_) | Seq(_) | ModuleExp(_), _ },
                  _,
                }),
              ) =>
              None
            | _ => Some(parent)
            }
          );
        children
        @ Option.to_list(parent)
        @ [ProbeTargets.entry_to_value(id, source)];
      },
    );
  let ids = focus @ related;
  let bindings = collect(ids, Q.binding_site_of(source));
  let definitions_of =
    collect(values(bindings), binding_id =>
      Q.enclosing_let_of_binding(~statics=source, ~binding_id)
    );
  let problems = errors @ warnings;
  let ids =
    ids
    @ values(definitions_of)
    @ problems
    @ List.filter_map(problems, ~f=id =>
        ErrorSites.enclosing_parens(~info_map=source, id)
      );
  let strip = Ctx.retail(~from=builtins, ~onto=Ctx.empty);
  let details =
    Id.Map.to_alist(collect(ids, id => Q.lookup(id, source)))
    |> List.map(~f=((id, info)) =>
         switch (Info.map_ctx(strip, info)) {
         | Some(short) => (id, true, short)
         | None => (id, false, info)
         }
       );
  {
    errors,
    warnings,
    details,
    relations: {
      sites,
      sorts,
      bindings,
      definitions_of,
      projections,
    },
  };
};

let receive = (~request_id, reply, pending: CachedStatics.t) =>
  if (!CachedStatics.outdated(pending) || pending.requested != request_id) {
    pending;
  } else {
    let attach = Ctx.retail(~from=Ctx.empty, ~onto=builtins);
    let info_map =
      List.fold(
        reply.details,
        ~init=Id.Map.empty,
        ~f=(m, (id, short, info)) => {
          let data =
            short ? Option.value_exn(Info.map_ctx(attach, info)) : info;
          Id.Map.set(m, ~key=id, ~data);
        },
      );
    {
      ...pending,
      revision: request_id,
      relations: Some(reply.relations),
      error_ids: reply.errors,
      warning_ids: reply.warnings,
      info_map,
    };
  };
