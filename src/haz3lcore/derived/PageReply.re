open Util;
open Language;
module Q = PageStatics;
let values = m => List.map(Id.Map.to_alist(m), ~f=snd);

/* The page names pieces. Only the worker knows which other sites those
   names lead to. No source segment or editor crosses in this question. */
[@deriving sexp]
type question = {
  check_only: bool,
  show_incremental_deco: bool,
  previous: option(int),
  probe_sites: option(list(Id.t)),
  ancestor: option(Id.t),
  adjacent: list(Id.t),
  proxy: option((Id.t, Language.Secondary.cls)),
  gap: option((Direction.t, Id.t)),
  indicated: option(Id.t),
  nearby: list(Id.t),
  projections: list(Id.t),
};

/* A freshly displayed value has no editing cursor. */
let display = {
  check_only: true,
  show_incremental_deco: false,
  previous: None,
  probe_sites: None,
  ancestor: None,
  adjacent: [],
  proxy: None,
  gap: None,
  indicated: None,
  nearby: [],
  projections: [],
};
let question = (editor: Editor.t) => {
  let z = Zipper.clear_unparsed_buffer(editor.state.zipper);
  let syntax = editor.syntax;
  let siblings = ZipperBase.sibs_with_sel(z);
  let (left, right) = Siblings.neighbors(Siblings.trim_secondary(siblings));
  let piece_id = Option.map(~f=Piece.id);
  let has_selection =
    !(Selection.is_empty(z.selection) || Selection.is_buffer(z.selection));
  let selection =
    has_selection ? Segment.root_id_opt(z.selection.content) : None;
  let indicated = Indicated.site(z);
  let adjacent = List.filter_opt([piece_id(left), piece_id(right)]);
  {
    ...display,
    check_only: false,
    probe_sites: Id.Map.is_empty(z.refractors.multis.ids) ? None : Some([]),
    ancestor:
      Option.map(List.hd(z.relatives.ancestors), ~f=((ancestor, _)) =>
        ancestor.id
      ),
    adjacent,
    proxy: Option.is_none(indicated) ? Indicated.proxy(z) : None,
    gap: ImpliedHole.site(z),
    indicated,
    nearby:
      List.filter_opt([
        Indicated.index(z),
        piece_id(Siblings.neighbor(Left, z.relatives.siblings)),
        selection,
        has_selection
          ? TermData.get_root_id_using_ranges(
              z.selection.content,
              syntax.term_data,
              syntax.measured,
            )
          : None,
      ])
      @ syntax.projector_list
      /* Type displays need information but don't request samples. */
      @ List.filter_map(
          z.refractors.manuals, ~f=((id, entry: Refractors.entry)) =>
          ProjectorCore.Kind.shows_samples_per_call(entry.kind)
            ? None : Some(id)
        )
      /* Auto Probe can have left the line with the focus (ProbeFocus.is_lost),
         and asks whether its last anchors are still there. */
      @ Option.to_list(z.refractors.sample_focus.probe)
      @ z.refractors.autoprobe_target
      @ (
        Editor.Model.shown(editor).bar
        |> List.concat_map(~f=(frame: CallStack.frame) =>
             [frame.id, ...Option.to_list(frame.fn_def_id)]
           )
        |> List.dedup_and_sort(~compare=Id.compare)
      ),
    projections:
      Option.to_list(selection)
      @ List.filter_map(
          values(syntax.projectors),
          ~f=ProjectorInfo.projection_id,
        ),
  };
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type link =
  | Binding(Ctx.t)
  | Parent(Id.t)
  | Definition(Mod.t)
  | Declaration(Sig.t)
  | Element(Exp.t)
  /* Only on the wire. Consecutive links already at this offset
     in the named answer, starting at the supplied parent. */
  | Copy(int, int)
  | Trivia(IdTagged.IdTag.secondary_runs);
[@deriving (show({ with_path: false }), sexp, yojson)]
type kept =
  | All
  | Revise(list(Id.t), list((Id.t, list(int))));
[@deriving (show({ with_path: false }), sexp, yojson)]
type patch = {
  previous: int,
  kept,
  reuse_marks: bool,
  reuse_pending: bool,
  link_count: int,
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  forms: option(TyDiForms.Typ.tables),
  patch: option(patch),
  waiting_for_value: bool,
  errors: list(Id.t),
  warnings: list(Id.t),
  /* Scopes, ancestor paths and member lists extend earlier tails by one
     link. The use mode stays in the detail. Zero names empty and -1 names
     builtins. Whitespace at a brace has a link of its own so it can
     change without resending the surrounding type. */
  links: IntMap.t((int, link)),
  details: list((Id.t, list(int), Info.t)),
  relations: CachedStatics.relations,
};

/* A detail can include a whole module, signature or list. Factor out
   the entries, and keep the list separator ids as an ordinary id
   path. Editing one entry should not resend the rest. Use the same
   traversal when packing and unpacking. */
let map_members =
    (
      ~definitions,
      ~declarations,
      ~elements,
      ~delimiters,
      ~trivia,
      info: Info.t,
    )
    : Info.t => {
  let tag = (t: IdTagged.IdTag.t): IdTagged.IdTag.t => {
    ...t,
    secondary: trivia(t.secondary),
  };
  let exp = (e: Exp.t): Exp.t =>
    switch (e.term) {
    | Module(items) =>
      let annotation = tag(e.annotation);
      {
        annotation,
        term: Module(definitions(items)),
      };
    | ListLit((items, t)) =>
      let ids = delimiters(e.annotation.ids);
      let annotation = {
        ...e.annotation,
        ids,
      };
      {
        annotation,
        term: ListLit((elements(items), t)),
      };
    /* Only Module and ListLit carry factored member lists; every other
       expression form stays inline in its detail record. */
    | _ => e
    };
  let typ = (t: Typ.t): Typ.t =>
    switch (t.term) {
    | Sig(Open(items)) =>
      let annotation = tag(t.annotation);
      {
        annotation,
        term: Sig(Open(declarations(items))),
      };
    | Sig(Closed(items)) =>
      let annotation = tag(t.annotation);
      {
        annotation,
        term:
          Sig(
            Closed(
              ClosedSig.of_items(declarations(ClosedSig.items(items))),
            ),
          ),
      };
    /* Only Sig carries factored declaration lists; every other type form
       stays inline in its detail record. */
    | _ => t
    };
  switch (info) {
  | InfoExp({ user_term: { term: Module(_) | ListLit(_), _ }, _ } as i) =>
    let user_term = exp(i.user_term);
    let elab_term = exp(i.elab_term);
    let program_term = exp(i.program.program_term);
    Info.InfoExp({
      ...i,
      user_term,
      elab_term,
      program: {
        ...i.program,
        program_term,
      },
    });
  | InfoTyp({ user_term: { term: Sig(_), _ }, _ } as i) =>
    let user_term = typ(i.user_term);
    let ty = typ(i.ty);
    let message =
      switch (i.message) {
      | Some(TypOk(Type(t))) => Some(Message.TypOk(Type(typ(t))))
      /* Only TypOk(Type(t)) wraps a Typ.t that can be a Sig; other messages
         carry no signature term to factor. */
      | Some(_)
      | None => i.message
      };
    InfoTyp({
      ...i,
      user_term,
      ty,
      message,
    });
  | InfoExp(_)
  | InfoTyp(_)
  | InfoPat(_)
  | InfoTPat(_)
  | InfoDrv(_)
  | InfoMod(_)
  | InfoSig(_)
  | InfoMPat(_)
  | InfoLabel(_)
  | Secondary(_) => info
  };
};

let builtins = Builtins.ctx_init(Some(Int));
let elaborated_projectors =
  List.filter(
    ProjectorCore.Kind.all,
    ~f=kind => {
      let (module P) = ProjectorInit.to_module(kind);
      P.elaborate_syntax;
    },
  );
/* Share physical tails before interning equal extensions. A rename in
   the outermost scope changes one entry, even for thousands of errors.
   Info.map_ctx visits nested label inferences in the same order both ways. */
let pack = infos => {
  let contexts = PhysMemo.create();
  let paths = PhysMemo.create();
  let numbers = Hashtbl.Poly.create();
  let links = ref(IntMap.empty);
  let intern = (parent, binding) =>
    Hashtbl.find_or_add(
      numbers,
      (parent, binding),
      ~default=() => {
        let n = Hashtbl.length(numbers) + 1;
        links := IntMap.add(n, (parent, binding), links^);
        n;
      },
    );
  /* A single question at the end of a long program can be the first
     to name any of its links. Walk to the shared tail without using
     a stack frame per binding, then number the parents first. */
  let index = (tails, base, wrap, entries) => {
    let rec collect = (entries, acc) =>
      if (base(entries)) {
        ((-1), acc);
      } else {
        switch (entries) {
        | [] => (0, acc)
        | [_, ...rest] =>
          switch (PhysMemo.find(tails, entries)) {
          | Some(parent) => (parent, acc)
          | None => collect(rest, [entries, ...acc])
          }
        };
      };
    let (parent, missing) = collect(entries, []);
    List.fold(
      missing,
      ~init=parent,
      ~f=(parent, entries) => {
        let index = intern(parent, wrap(List.hd_exn(entries)));
        PhysMemo.set(tails, entries, index);
        index;
      },
    );
  };
  let scope =
    index(
      contexts,
      entries => phys_equal(entries, builtins.entries),
      b => Binding(Ctx.extend(Ctx.empty, b)),
    );
  let path = index(paths, _ => false, id => Parent(id));
  let elems = index(PhysMemo.create(), _ => false, item => Element(item));
  let defs = index(PhysMemo.create(), _ => false, item => Definition(item));
  let decls =
    index(PhysMemo.create(), _ => false, item => Declaration(item));
  let details =
    List.map(
      Id.Map.to_alist(infos),
      ~f=((id, info)) => {
        let refs = ref([]);
        let save = (c: Ctx.t) => {
          refs := [scope(c.entries), ...refs^];
          Some(Ctx.set_use_mode(Ctx.empty, c.use_mode));
        };
        let parents = ids => {
          refs := [path(ids), ...refs^];
          Some([]);
        };
        /* Derivations carry their own opaque ancestry. */
        let short =
          switch (info) {
          | Info.InfoDrv(_) => info
          | InfoExp(_)
          | InfoTyp(_)
          | InfoPat(_)
          | InfoTPat(_)
          | InfoMod(_)
          | InfoSig(_)
          | InfoMPat(_)
          | InfoLabel(_)
          | Secondary(_) =>
            Option.value_exn(Info.map_ctx(~parents, save, info))
          };
        let save_list = (index, items) => {
          refs := [index(items), ...refs^];
          [];
        };
        let trivia = runs => {
          refs := [intern(0, Trivia(runs)), ...refs^];
          IdTagged.IdTag.empty_secondary;
        };
        let short =
          map_members(
            ~trivia,
            ~delimiters=save_list(path),
            ~elements=save_list(elems),
            ~definitions=save_list(defs),
            ~declarations=save_list(decls),
            short,
          );
        (id, List.rev(refs^), short);
      },
    );
  (links^, details);
};
let unpack = reply => {
  let len = IntMap.cardinal(reply.links) + 1;
  let links = Array.create(~len, Ctx.empty);
  let paths = Array.create(~len, []);
  let notes = Array.create(~len, IdTagged.IdTag.empty_secondary);
  let elems = Array.create(~len, []);
  let defs = Array.create(~len, []);
  let decls = Array.create(~len, []);
  let get = n => n == (-1) ? builtins : links[n];
  /* Patricia-tree iteration is not lexical order. Numbers are assigned
     parent first, so restore them in number order. */
  for (n in 1 to Array.length(links) - 1) {
    let (parent, one) = IntMap.find(n, reply.links);
    switch (one) {
    | Binding(c) =>
      links[n] = Ctx.extend(get(parent), List.hd_exn(c.Ctx.entries))
    | Trivia(run) => notes[n] = run
    | Element(e) => elems[n] = [e, ...elems[parent]]
    | Copy(_) => invalid_arg("expand the reply before reading it")
    | Definition(item) => defs[n] = [item, ...defs[parent]]
    | Declaration(item) => decls[n] = [item, ...decls[parent]]
    | Parent(id) => paths[n] = [id, ...paths[parent]]
    };
  };
  List.fold(
    reply.details,
    ~init=Id.Map.empty,
    ~f=(map, (id, refs, short)) => {
      let remaining = ref(refs);
      let next = () => {
        let n = List.hd_exn(remaining^);
        remaining := List.tl_exn(remaining^);
        n;
      };
      let load = (c: Ctx.t) =>
        Some(Ctx.set_use_mode(get(next()), c.use_mode));
      let info =
        switch (short) {
        | Info.InfoDrv(_) => short
        | InfoExp(_)
        | InfoTyp(_)
        | InfoPat(_)
        | InfoTPat(_)
        | InfoMod(_)
        | InfoSig(_)
        | InfoMPat(_)
        | InfoLabel(_)
        | Secondary(_) =>
          Option.value_exn(
            Info.map_ctx(~parents=_ => Some(paths[next()]), load, short),
          )
        };
      let info =
        map_members(
          ~trivia=_ => notes[next()],
          ~delimiters=_ => paths[next()],
          ~elements=_ => elems[next()],
          ~definitions=_ => defs[next()],
          ~declarations=_ => decls[next()],
          info,
        );
      Id.Map.set(map, ~key=id, ~data=info);
    },
  );
};
let answer =
    (~base: option(t)=?, ~include_forms=false, q, cache: CachedStatics.t) => {
  let source = Q.of_cache(cache);
  let { PageStatics.errors, warnings } = Q.marks(source);
  let sites =
    Option.value_map(q.indicated, ~default=Id.Map.empty, ~f=id =>
      Id.Map.set(
        Id.Map.empty,
        ~key=id,
        ~data=
          switch (Q.sites(source, id)) {
          | Current(_, ids) => ids
          | Pending(_)
          | Not_asked => []
          },
      )
    );
  let collect = (ids, get) =>
    List.fold(ids, ~init=Id.Map.empty, ~f=(map, id) =>
      Option.value_map(get(id), ~default=map, ~f=data =>
        Id.Map.set(map, ~key=id, ~data)
      )
    );
  let absent = ref([]);
  let select = (kind, ids, read) =>
    collect(
      ids,
      id => {
        let result = read(id);
        if (Option.is_none(result)) {
          absent := [(kind, id), ...absent^];
        };
        result;
      },
    );
  let sorts =
    select(CachedStatics.Sort, List.concat(values(sites)), id =>
      Q.optional(Q.sort(source, id))
    );
  /* The page colours every derivation token by its sort, not just those
     at the caret (PageStatics.refine_sort). */
  let sorts =
    Id.Map.fold(cache.info_map, ~init=sorts, ~f=(~key, ~data as info, sorts) =>
      switch (Info.sort_of(info)) {
      | Drv(_) as sort => Id.Map.set(sorts, ~key, ~data=sort)
      | Any
      | Pat
      | Typ
      | TPat
      | Rul
      | Exp
      | Mod
      | Sig
      | MPat
      | Label => sorts
      }
    );
  /* Without a selection, the context menu and SetIndicated can still
     project the indicated term (or switch an existing projector on it)
     using elaborated syntax. Send it only when an elaborate_syntax
     projector accepts it, so large terms at the caret do not bloat replies. */
  let indicated_projection =
    Option.bind(q.indicated, ~f=id =>
      switch (Q.optional(Q.lookup(id, source))) {
      | Some(InfoExp({ user_term: { term: Projector(_, inner), _ }, _ })) =>
        Some(Exp.rep_id(inner))
      | Some(InfoExp({ user_term, _ })) => Some(Exp.rep_id(user_term))
      | Some(
          InfoTyp(_) | InfoPat(_) | InfoTPat(_) | InfoDrv(_) | InfoMod(_) |
          InfoSig(_) |
          InfoMPat(_) |
          InfoLabel(_) |
          Secondary(_),
        )
      | None => None
      }
    )
    |> Option.bind(~f=id =>
         if (List.mem(q.projections, id, ~equal=Id.equal)) {
           None;
         } else {
           Option.bind(Q.optional(Q.projection(source, id)), ~f=elab =>
             List.exists(
               elaborated_projectors,
               ~f=kind => {
                 let (module P) = ProjectorInit.to_module(kind);
                 Option.is_some(P.init(Exp(elab)));
               },
             )
               ? Some((id, elab)) : None
           );
         }
       );
  let projections = {
    let base =
      select(CachedStatics.Projection, q.projections, id =>
        Q.optional(Q.projection(source, id))
      );
    Option.value_map(indicated_projection, ~default=base, ~f=((id, elab)) =>
      Id.Map.set(base, ~key=id, ~data=elab)
    );
  };
  let implied = {
    open OptUtil.Syntax;
    let* gap = q.gap;
    let* checked = cache.completion;
    let+ id = ImpliedHole.at_gap(checked, gap);
    (gap, id);
  };
  let focus =
    Option.to_list(q.indicated)
    @ q.nearby
    @ Option.value(q.probe_sites, ~default=[])
    @ Id.Map.keys(cache.probe_ids);
  let definition_bodies =
    select(
      CachedStatics.Body,
      List.filter_map(focus, ~f=id => Q.optional(Q.parent(source, id))),
      id =>
      Q.optional(Q.definition_body(source, id))
    );
  let related =
    List.concat_map(
      focus,
      ~f=id => {
        let children =
          switch (Q.optional(Q.lookup(id, source))) {
          /* The parts of a term that the inspector (Indicated.presented_ci)
             and the call bar show for it. They show no part of another. */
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
          | Some(
              InfoExp(_) | InfoTyp(_) | InfoPat(_) | InfoTPat(_) | InfoDrv(_) |
              InfoMod(_) |
              InfoSig(_) |
              InfoMPat(_) |
              InfoLabel(_) |
              Secondary(_),
            )
          | None => []
          };
        let parent =
          Option.bind(Q.optional(Q.parent(source, id)), ~f=parent =>
            switch (Q.optional(Q.lookup(parent, source))) {
            /* A let, module or signature includes all its items. Its body is
               not a local detail. */
            | Some(
                InfoExp({
                  user_term:
                    { term: Let(_) | Seq(_) | ModuleExp(_) | Module(_), _ },
                  _,
                }) |
                InfoPat({
                  user_term: { term: Asc(_, { term: Sig(_), _ }), _ },
                  _,
                }) |
                InfoMPat({
                  user_term: { term: Asc(_, { term: Sig(_), _ }), _ },
                  _,
                }) |
                InfoTyp({ user_term: { term: Sig(_), _ }, _ }),
              ) =>
              None
            | Some(
                InfoExp(_) | InfoTyp(_) | InfoPat(_) | InfoTPat(_) | InfoDrv(_) |
                InfoMod(_) |
                InfoSig(_) |
                InfoMPat(_) |
                InfoLabel(_) |
                Secondary(_),
              )
            | None => Some(parent)
            }
          );
        /* Keep the intermediate entries too. A type probe follows
           the chain again on the receiving side. */
        let entries = ref([]);
        ignore(
          ProbeTargets.entry_to_value(
            ~visit=key => entries := [key, ...entries^],
            id,
            source,
          ),
        );
        children @ Option.to_list(parent) @ entries^;
      },
    );
  /* A separator can indicate a term under another of its ids. The
     inspector can ask about the representative of the detail it got,
     as on the space between two items of an unfinished module. */
  let ids = focus @ related;
  let ids =
    ids
    @ List.filter_map(ids, ~f=id =>
        Option.map(Q.optional(Q.lookup(id, source)), ~f=Info.id_of)
      );
  let bindings =
    select(CachedStatics.Binding, ids, id =>
      Q.optional(Q.binding(source, id))
    );
  let definitions_of =
    select(CachedStatics.Definition, values(bindings), binding_id =>
      Q.optional(Q.enclosing_let_of_binding(~statics=source, ~binding_id))
    );
  let anchor_sites =
    Option.is_none(q.probe_sites)
      ? []
      : Option.to_list(q.indicated)
        @ q.adjacent
        @ q.nearby
        @ Option.to_list(q.ancestor);
  let toplevel =
    collect(anchor_sites, id =>
      AutoProbePerform.toplevel_def_body_id(~statics=source, ~id)
    );
  let probe_ids = focus @ values(definitions_of) @ values(toplevel);
  let params =
    collect(
      values(toplevel)
      @ values(definitions_of)
      @ Option.value(q.probe_sites, ~default=[]),
      id =>
      switch (ProbePerform.function_sugar_param_anchors(source, id)) {
      | [] => None
      | args => Some(args)
      }
    );
  let targets_of =
    collect(probe_ids @ List.concat(values(params)), id =>
      Some(ProbeTargets.target_subterm_ids(id, source))
    );
  /* A type probe on a member requires a type at each of its targets.
     The target ids suffice for a value probe, but not for this menu row. */
  let ids =
    Id.Map.fold(targets_of, ~init=ids, ~f=(~key, ~data, ids) =>
      switch (Q.optional(Q.lookup(key, source))) {
      | Some(InfoMod(_)) => data @ ids
      | Some(
          InfoExp(_) | InfoTyp(_) | InfoPat(_) | InfoTPat(_) | InfoDrv(_) |
          InfoSig(_) |
          InfoMPat(_) |
          InfoLabel(_) |
          Secondary(_),
        )
      | None => ids
      }
    );
  /* Row layout is local. MultiProbe asks just two type questions of
     candidates in TermData. Send the exceptions to the ordinary case
     (a probeable non-function) only while placing or showing multis. */
  let (functions, unprobeable) =
    switch (q.probe_sites, cache.completion) {
    | (Some(_), Some({ root, source: pieces, _ })) =>
      let (_, data, _, _) = MakeTerm.syntax_data(~root, pieces);
      Id.Map.fold(
        data,
        ~init=(Id.Map.empty, Id.Map.empty),
        ~f=(~key as id, ~data as _, (functions, excluded)) =>
        if (!MultiProbe.can_probe(id, source)) {
          (functions, Id.Map.set(excluded, ~key=id, ~data=()));
        } else if (MultiProbe.has_function_type(id, source)) {
          (Id.Map.set(functions, ~key=id, ~data=()), excluded);
        } else {
          (functions, excluded);
        }
      );
    | (None, _)
    | (Some(_), None) => (Id.Map.empty, Id.Map.empty)
    };
  let problems = errors @ warnings;
  let ids =
    ids
    @ Option.to_list(Option.map(implied, ~f=snd))
    @ values(definitions_of);

  let ids =
    ids
    @ problems
    @ List.filter_map(problems, ~f=id =>
        ErrorSites.enclosing_parens(~info_map=source, id)
      );
  /* A space after the last element moves the inspector off the
     element but stays inside the same list. Keep asking for that
     list while inside it, or undo has to send every element again. */
  let ids =
    switch (q.ancestor) {
    | Some(id) when !List.mem(ids, id, ~equal=Id.equal) =>
      switch (Q.optional(Q.lookup(id, source))) {
      | Some(InfoExp({ user_term: { term: ListLit(_), _ }, _ })) => [
          id,
          ...ids,
        ]
      | Some(
          InfoExp(_) | InfoTyp(_) | InfoPat(_) | InfoTPat(_) | InfoDrv(_) |
          InfoMod(_) |
          InfoSig(_) |
          InfoMPat(_) |
          InfoLabel(_) |
          Secondary(_),
        )
      | None => ids
      }
    | Some(_)
    | None => ids
    };
  let infos =
    select(CachedStatics.Detail, ids, id =>
      Q.optional(Q.lookup(id, source))
    );
  /* Never replace a requested detail (including a problem or probe)
     with the sort and context that whitespace alone would need. */
  let infos =
    switch (q.proxy) {
    | Some((id, _) as proxy) when !Id.Map.mem(infos, id) =>
      Option.value_map(
        Q.optional(Q.lookup(id, source)), ~default=infos, ~f=ci =>
        Id.Map.set(infos, ~key=id, ~data=Indicated.borrowed(proxy, ci))
      )
    | Some(_)
    | None => infos
    };
  let (links, details) = pack(infos);
  {
    waiting_for_value: !q.check_only,
    forms: include_forms ? Some(TyDiForms.Typ.tables()) : None,
    patch: None,
    errors,
    warnings,
    links,
    details,
    relations: {
      absent: List.dedup_and_sort(absent^, ~compare=Poly.compare),
      pending_eval:
        /* A caret move must not evict the compression base for the next
           edit. No list travels in this case and receive hides it. */
        q.check_only
          ? Option.value_map(base, ~default=Id.Map.empty, ~f=old =>
              old.relations.pending_eval
            )
          : EvalWorklist.pending_ids(cache.info_map),
      implied,
      probe_sites: q.probe_sites,
      targets_of,
      toplevel,
      params,
      functions,
      unprobeable,
      definition_bodies,
      sites,
      sorts,
      bindings,
      definitions_of,
      projections,
    },
  };
};

/* A hundred unchanged warnings need not send a hundred contexts on each
   key. Diff only the selected answers against one the page has acknowledged.
   Piece identity by itself proves nothing about a context or diagnostic. */
let index = list =>
  Id.Map.of_list(
    List.map(list, ~f=((id, short, info)) => (id, (short, info))),
  );
/* One inserted list entry can renumber all the following links.
   Only copy exact payloads. The first parent travels as usual and
   each subsequent link must have the preceding one for its parent. */
let shifted = (before, changes) => {
  let positions = Hashtbl.Poly.create();
  IntMap.iter(
    (n, (_, x)) => Hashtbl.set(positions, ~key=x, ~data=n),
    before,
  );
  let rec extend = (src, dst, count) =>
    switch (
      IntMap.find_opt(src + count, before),
      IntMap.find_opt(dst + count, changes),
    ) {
    | (Some((_, a)), Some((parent, b)))
        when parent == dst + count - 1 && Poly.compare(a, b) == 0 =>
      extend(src, dst, count + 1)
    | (Some(_), Some(_))
    | (None, _)
    | (Some(_), None) => count
    };
  let output = ref(changes);
  let next = ref(1);
  IntMap.bindings(changes)
  |> List.sort(~compare=((a, _), (b, _)) => Int.compare(a, b))
  |> List.iter(~f=((n, (parent, value))) =>
       if (n >= next^) {
         Option.iter(
           Hashtbl.find(positions, value),
           ~f=from => {
             let count = extend(from, n, 1);
             output := IntMap.add(n, (parent, Copy(from, count)), output^);
             for (j in n + 1 to n + count - 1) {
               output := IntMap.remove(j, output^);
             };
             next := n + count;
           },
         );
       }
     );
  output^;
};

let overlay = (before, changes, kept) =>
  IntMap.fold(
    (n, (parent, value) as link, acc) =>
      switch (value) {
      | Copy(from, count) =>
        let expanded = ref(acc);
        for (i in 0 to count - 1) {
          let (_, item) = IntMap.find(from + i, before);
          expanded :=
            IntMap.add(n + i, (i == 0 ? parent : n + i - 1, item), expanded^);
        };
        expanded^;
      | Binding(_)
      | Parent(_)
      | Definition(_)
      | Declaration(_)
      | Element(_)
      | Trivia(_) => IntMap.add(n, link, acc)
      },
    changes,
    kept,
  );

let difference = ((previous, before), after) => {
  let old = index(before.details);
  let fresh = index(after.details);
  let removed =
    List.filter(Id.Map.keys(old), ~f=id => !Id.Map.mem(fresh, id));
  /* Renumbering the links need not repeat the details using them. */
  let relink = ref([]);
  let details =
    List.filter(after.details, ~f=((id, refs, info)) =>
      switch (Id.Map.find(old, id)) {
      | Some((old_refs, prior)) when Poly.compare(info, prior) == 0 =>
        if (!List.equal(Int.equal, refs, old_refs)) {
          relink := [(id, refs), ...relink^];
        };
        false;
      | Some(_)
      | None => true
      }
    );
  let kept =
    List.is_empty(removed) && List.is_empty(relink^)
      ? All : Revise(removed, relink^);
  /* Link numbers are dense and start at one. A cursor move may
     release a whole signature at once. */
  let link_count = IntMap.cardinal(after.links);
  let links =
    IntMap.fold(
      (n, v, acc) =>
        Option.exists(IntMap.find_opt(n, before.links), ~f=prev =>
          Poly.compare(prev, v) == 0
        )
          ? acc : IntMap.add(n, v, acc),
      after.links,
      IntMap.empty,
    );
  let links =
    IntMap.cardinal(links) > 1 ? shifted(before.links, links) : links;
  let reuse_pending =
    Id.Map.equal(
      Unit.equal,
      before.relations.pending_eval,
      after.relations.pending_eval,
    );
  let reuse_marks =
    Poly.equal(before.errors, after.errors)
    && Poly.equal(before.warnings, after.warnings);
  {
    ...after,
    patch:
      Some({
        previous,
        kept,
        reuse_marks,
        reuse_pending,
        link_count,
      }),
    links,
    relations:
      reuse_pending
        ? {
          ...after.relations,
          pending_eval: Id.Map.empty,
        }
        : after.relations,
    errors: reuse_marks ? [] : after.errors,
    warnings: reuse_marks ? [] : after.warnings,
    details,
  };
};
let expand = (base, reply) =>
  switch (reply.patch, base) {
  | (None, _) => Some(reply)
  | (Some(p), Some((revision, before))) when p.previous == revision =>
    let old = index(before.details);
    let kept =
      switch (p.kept) {
      | All => old
      | Revise(removed, relink) =>
        let kept = List.fold(removed, ~init=old, ~f=Id.Map.remove);
        List.fold(
          relink,
          ~init=kept,
          ~f=(map, (key, refs)) => {
            let (_, info) = Id.Map.find_exn(old, key);
            Id.Map.set(map, ~key, ~data=(refs, info));
          },
        );
      };
    let links = {
      let result = ref(before.links);
      for (i in p.link_count + 1 to IntMap.cardinal(before.links)) {
        result := IntMap.remove(i, result^);
      };
      result^;
    };
    let links = overlay(before.links, reply.links, links);
    let all =
      List.fold(reply.details, ~init=kept, ~f=(map, (id, refs, info)) =>
        Id.Map.set(map, ~key=id, ~data=(refs, info))
      );
    Some({
      ...reply,
      links,
      patch: None,
      relations:
        p.reuse_pending
          ? {
            ...reply.relations,
            pending_eval: before.relations.pending_eval,
          }
          : reply.relations,
      errors: p.reuse_marks ? before.errors : reply.errors,
      warnings: p.reuse_marks ? before.warnings : reply.warnings,
      details:
        List.map(Id.Map.to_alist(all), ~f=((id, (short, info))) =>
          (id, short, info)
        ),
    });
  | (Some(_), None)
  | (Some(_), Some(_)) => None
  };

let receive = (~request_id, reply, pending: CachedStatics.t) =>
  if (!CachedStatics.outdated(pending) || pending.requested != request_id) {
    pending;
  } else {
    {
      ...pending,
      revision: request_id,
      touched: None,
      mark_grace: false,
      check_failed: false,
      relations:
        Some(
          reply.waiting_for_value
            ? reply.relations
            : {
              ...reply.relations,
              pending_eval: Id.Map.empty,
            },
        ),
      error_ids: reply.errors,
      warning_ids: reply.warnings,
      info_map: unpack(reply),
    };
  };

/* Only a display query may use this earlier evidence. PageStatics
   applies the same rule to a local check and to these selected answers. */
let waiting = (~previous=?, ~root, ~source, ~request_id, old: CachedStatics.t) =>
  switch (previous, old.relations) {
  | (Some(before), Some(_)) =>
    let touched =
      phys_equal(before, source)
        ? Option.value(old.touched, ~default=CachedStatics.Touched.empty)
        : PageStatics.touched_between(
            ~root,
            ~before,
            ~after=source,
            old.touched,
          );
    {
      ...old,
      requested: request_id,
      touched: Some(touched),
    };
  | (None, _)
  | (Some(_), None) => {
      ...CachedStatics.empty,
      requested: request_id,
    }
  };

let install_forms = reply =>
  Option.iter(reply.forms, ~f=TyDiForms.Typ.install);
