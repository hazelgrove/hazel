open Util;
open Language;
module Q = PageStatics;

let values = m => List.map(Id.Map.to_alist(m), ~f=snd);

/* The page names pieces. Only the worker knows which other sites those
   names lead to. No source segment or editor crosses in this question. */
[@deriving sexp]
type question = {
  check_only: bool,
  previous: option(int),
  ancestor: option(Id.t),
  adjacent: list(Id.t),
  indicated: option(Id.t),
  nearby: list(Id.t),
  projections: list(Id.t),
};

/* A freshly displayed value has no editing cursor. */
let display = {
  check_only: true,
  previous: None,
  ancestor: None,
  adjacent: [],
  indicated: None,
  nearby: [],
  projections: [],
};

let root_id_opt = (seg: Segment.t): option(Id.t) =>
  switch (MakeTerm.for_projection(seg)) {
  | Some(any) => Some(Any.rep_id(any))
  | None => None
  };

let projection_id = (p: Piece.projector): option(Id.t) => {
  let (module P) = ProjectorInit.to_module(p.kind);
  P.elaborate_syntax ? Some(Piece.id(p.syntax)) : None;
};

let question = (editor: Editor.Model.t) => {
  let z = Zipper.clear_unparsed_buffer(editor.state.zipper);
  let syntax = editor.syntax;
  let siblings = ZipperBase.sibs_with_sel(z);
  let (left, right) = Siblings.neighbors(Siblings.trim_secondary(siblings));
  let piece_id = Option.map(~f=Piece.id);
  let has_selection =
    !(Selection.is_empty(z.selection) || Selection.is_buffer(z.selection));
  let selection = has_selection ? root_id_opt(z.selection.content) : None;
  let indicated = Indicated.index(z);
  let adjacent = List.filter_opt([piece_id(left), piece_id(right)]);
  let stack_frames =
    z.refractors.sample_focus.call_stack
    @ Option.value(z.refractors.sample_focus.pinned_stack, ~default=[]);
  {
    ...display,
    check_only: false,
    ancestor:
      Option.map(List.hd(z.relatives.ancestors), ~f=((ancestor, _)) =>
        ancestor.id
      ),
    adjacent,
    indicated,
    nearby:
      List.filter_opt([
        indicated,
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
      @ List.filter_map(
          z.refractors.manuals, ~f=((id, entry: Refractors.entry)) =>
          ProjectorCore.Kind.shows_samples_per_call(entry.kind)
            ? None : Some(id)
        )
      @ z.refractors.autoprobe_target
      @ (
        stack_frames
        |> List.concat_map(~f=(frame: CallStack.frame) =>
             [frame.id, ...Option.to_list(frame.fn_def_id)]
           )
        |> List.dedup_and_sort(~compare=Id.compare)
      ),
    projections:
      Option.to_list(selection)
      @ List.filter_map(values(syntax.projectors), ~f=projection_id),
  };
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type link =
  | Binding(Ctx.t)
  | Parent(Id.t)
  | Definition(Mod.t)
  | Declaration(Sig.t)
  | Element(Exp.t)
  | Trivia(IdTagged.IdTag.secondary_runs)
  | Copy(int, int);

[@deriving (show({ with_path: false }), sexp, yojson)]
type kept_details =
  | All
  | Revise(list(Id.t), list((Id.t, list(int))));

[@deriving (show({ with_path: false }), sexp, yojson)]
type patch = {
  previous: int,
  kept: kept_details,
  reuse_marks: bool,
  link_count: int,
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  patch: option(patch),
  errors: list(Id.t),
  warnings: list(Id.t),
  links: IntMap.t((int, link)),
  details: list((Id.t, list(int), Info.t)),
  theorem_ctxs: list((Id.t, int, option(Operators.mode))),
  sites: Id.Map.t(list(Id.t)),
  bindings: Id.Map.t(Id.t),
  projections: Id.Map.t(Exp.t),
};

type unpacked = {
  info_map: Statics.Map.t,
  theorem_ctxs: Id.Map.t(Ctx.t),
  errors: list(Id.t),
  warnings: list(Id.t),
  sites: Id.Map.t(list(Id.t)),
  bindings: Id.Map.t(Id.t),
  projections: Id.Map.t(Exp.t),
};

/* A module, list literal or signature detail carries its whole item list
   and token trivia. Factor those into links so an edit near the end
   sends only the changed items. */
let map_members =
    (
      ~trivia,
      ~delimiters,
      ~elements,
      ~definitions,
      ~declarations,
      info: Info.t,
    ) => {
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
   Info.map_ctx(~share_typ_ctx=false) visits every ctx in a fixed order
   so pack and unpack stay in sync even across Sexp/Yojson serialization
   or implicit typfun definitions where ctx != typ_ctx with equal use_mode. */
let pack = (infos, theorems) => {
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
            Option.value_exn(
              Info.map_ctx(~parents, ~share_typ_ctx=false, save, info),
            )
          };
        let save_list = (index, items) => {
          refs := [index(items), ...refs^];
          [];
        };
        let save_trivia = run => {
          let n =
            Poly.equal(run, IdTagged.IdTag.empty_secondary)
              ? 0 : intern(0, Trivia(run));
          refs := [n, ...refs^];
          IdTagged.IdTag.empty_secondary;
        };
        let short =
          map_members(
            ~trivia=save_trivia,
            ~delimiters=save_list(path),
            ~elements=save_list(elems),
            ~definitions=save_list(defs),
            ~declarations=save_list(decls),
            short,
          );
        (id, List.rev(refs^), short);
      },
    );
  let theorem_ctxs =
    List.map(theorems, ~f=((id, c: Ctx.t)) =>
      (id, scope(c.entries), c.use_mode)
    );
  (links^, details, theorem_ctxs);
};

let unpack = (reply: t): unpacked => {
  let len = IntMap.cardinal(reply.links) + 1;
  let links = Array.create(~len, Ctx.empty);
  let paths = Array.create(~len, []);
  let notes = Array.create(~len, IdTagged.IdTag.empty_secondary);
  let elems = Array.create(~len, []);
  let defs = Array.create(~len, []);
  let decls = Array.create(~len, []);
  let get = n => n == (-1) ? builtins : links[n];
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
  let info_map =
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
              Info.map_ctx(
                ~parents=_ => Some(paths[next()]),
                ~share_typ_ctx=false,
                load,
                short,
              ),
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
  let theorem_ctxs =
    List.fold(
      reply.theorem_ctxs, ~init=Id.Map.empty, ~f=(map, (id, n, use_mode)) =>
      Id.Map.set(map, ~key=id, ~data=Ctx.set_use_mode(get(n), use_mode))
    );
  {
    info_map,
    theorem_ctxs,
    errors: reply.errors,
    warnings: reply.warnings,
    sites: reply.sites,
    bindings: reply.bindings,
    projections: reply.projections,
  };
};

let answer = (~base: option(t)=?, q: question, cache: CachedStatics.t): t => {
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
          | Pending(_) => []
          },
      )
    );
  let collect = (ids, get) =>
    List.fold(ids, ~init=Id.Map.empty, ~f=(map, id) =>
      Option.value_map(get(id), ~default=map, ~f=data =>
        Id.Map.set(map, ~key=id, ~data)
      )
    );
  /* Without a selection, the context menu can still project the indicated
     term using elaborated syntax. Send it only when an elaborate_syntax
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
    let requested =
      collect(q.projections, id => Q.optional(Q.projection(source, id)));
    Option.value_map(
      indicated_projection, ~default=requested, ~f=((id, elab)) =>
      Id.Map.set(requested, ~key=id, ~data=elab)
    );
  };
  let focus =
    Option.to_list(q.indicated) @ q.nearby @ Id.Map.keys(cache.probe_ids);
  let related =
    List.concat_map(
      focus,
      ~f=id => {
        let children =
          switch (Q.optional(Q.lookup(id, source))) {
          /* Include Path(Select(_, _, label)) for module type paths (M.T)
             on modules-solid alongside Dot and ProdProjection. */
          | Some(InfoExp({ user_term: { term: Dot(_, label), _ }, _ }))
          | Some(
              InfoTyp({
                user_term:
                  {
                    term:
                      ProdProjection(_, label) | Path(Select(_, _, label)),
                    _,
                  },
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
        children @ Option.to_list(parent);
      },
    );
  let ids = focus @ related;
  let ids =
    ids
    @ List.filter_map(ids, ~f=id =>
        Option.map(Q.optional(Q.lookup(id, source)), ~f=Info.id_of)
      );
  let bindings = collect(ids, id => Q.optional(Q.binding(source, id)));
  let problems = errors @ warnings;
  let ids = ids @ problems;
  /* A space after the last element moves the inspector off the element
     but stays inside the same list. Keep asking for that list while
     inside it, independent of diff base, so undo/restart stay consistent. */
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
  let infos = collect(ids, id => Q.optional(Q.lookup(id, source)));
  let theorems =
    switch (q.check_only, base) {
    | (true, Some(old)) =>
      List.filter_map(old.theorem_ctxs, ~f=((id, _, _)) =>
        Option.map(Statics.Map.ctx_of(id, cache.info_map), ~f=c => (id, c))
      )
    | (false, _)
    | (true, None) =>
      Id.Map.fold(
        cache.info_map, ~init=[], ~f=(~key as id, ~data as info, acc) =>
        switch (info) {
        | Info.InfoExp({
            user_term: { term: Theorem(_), _ } as user_term,
            ctx,
            _,
          })
            when Id.equal(id, Exp.rep_id(user_term)) => [
            (id, ctx),
            ...acc,
          ]
        | InfoExp(_)
        | InfoTyp(_)
        | InfoPat(_)
        | InfoTPat(_)
        | InfoDrv(_)
        | InfoMod(_)
        | InfoSig(_)
        | InfoMPat(_)
        | InfoLabel(_)
        | Secondary(_) => acc
        }
      )
    };
  let (links, details, theorem_ctxs) = pack(infos, theorems);
  {
    patch: None,
    errors,
    warnings,
    links,
    details,
    theorem_ctxs,
    sites,
    bindings,
    projections,
  };
};

let index = list =>
  Id.Map.of_list(
    List.map(list, ~f=((id, short, info)) => (id, (short, info))),
  );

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
        link_count,
      }),
    links,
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
