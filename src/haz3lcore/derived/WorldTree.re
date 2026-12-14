open Util;
open Poly;

/* The world tree (plans/world-tree.md, step 2): one program holding the
   standard library's items, then a module per folder of slides, each
   slide a module sealed with `{}`:

     <library items>;
     module Documentation = {
       module BasicReference : {} = { <its members> };
       module B2T2 = {
         module DotProduct : {} = ⋱
       }
     };
     module Scratch = { module Scratchpad1 : {} = { … } }

   A slide not loaded yet has an empty body (whoever assembles the world
   keeps which are loaded): sealed, it exports nothing whatever it holds,
   so checking and running the others never needs it. Every module's ids come from its path, so a slide is
   found again after edits and reloads. */

/* a slide's or folder's place: its folders, then its own name */
type path = list(string);

let key = (path: path): string => String.concat(~sep=" / ", path);

type node =
  | Slide(path, option(Segment.t))
  | Folder(path, list(node));

/* [slides] (paths, with their members when loaded) as folders and slides,
   in the order each folder first appears */
let rec nest =
        (~above: path=[], slides: list((path, option(Segment.t))))
        : list(node) =>
  switch (slides) {
  | [] => []
  | [([leaf], members), ...rest] => [
      Slide(above @ [leaf], members),
      ...nest(~above, rest),
    ]
  | [([folder, ..._], _), ..._] =>
    let (inside, outside) =
      List.partition_tf(
        ~f=
          ((p, _)) =>
            switch (p) {
            | [f, _, ..._] => f == folder
            | _ => false
            },
        slides,
      );
    [
      Folder(
        above @ [folder],
        nest(
          ~above=above @ [folder],
          List.map(~f=((p, m)) => (List.tl_exn(p), m), inside),
        ),
      ),
      ...nest(~above, outside),
    ];
  | [([], _), ...rest] => nest(~above, rest)
  };

/* module names unique among siblings: a later clash takes a number */
let names = (leaves: list(string)): list(string) => {
  let seen = Stdlib.Hashtbl.create(8);
  List.map(
    ~f=
      leaf => {
        let base = World.module_name(leaf);
        let rec free = n => {
          let name = n == 0 ? base : base ++ string_of_int(n + 1);
          Stdlib.Hashtbl.mem(seen, name) ? free(n + 1) : name;
        };
        let name = free(0);
        Stdlib.Hashtbl.replace(seen, name, ());
        name;
      },
    leaves,
  );
};

let parse_seeded = (~seed: string, text: string): option(Segment.t) =>
  /* the text parser: FastParse misreads `{}` here */
  Id.with_seed(seed, () => Parser.to_segment(text, ~root=Mod));

/* `module Name : {} = {⏎}` for the slide at [path] */
let slide_wrapper = (~name: string, path: path): option(Segment.t) =>
  parse_seeded(
    ~seed="world-slide:" ++ key(path),
    "module " ++ name ++ " : {} = {\n}",
  );

/* `module Name = {⏎}` for the folder at [path] */
let folder_wrapper = (~name: string, path: path): option(Segment.t) =>
  parse_seeded(
    ~seed="world-folder:" ++ key(path),
    "module " ++ name ++ " = {\n}",
  );

/* a slide's and a folder's module tile, by path alone: what finds it
   after edits, renames of other slides and reloads */
let slide_id = (path: path): Id.t => Id.mk_str("world-slide:" ++ key(path));
let folder_id = (path: path): Id.t =>
  Id.mk_str("world-folder:" ++ key(path));

/* [wrapper] with its module tile's id [id] */
let with_head = (id: Id.t, wrapper: Segment.t): Segment.t => {
  let seen = ref(false);
  List.map(
    ~f=
      (p: Piece.t) =>
        switch (p) {
        | Tile(t) when ! seen^ =>
          seen := true;
          Piece.Tile({
            ...t,
            id,
          });
        | p => p
        },
    wrapper,
  );
};

let is_brace = World.is_brace;

/* the body of a slide not loaded: empty, marked so */
let unloaded = (brace: Id.t): Segment.t => [
  Piece.Grout({
    id: Id.derive(~salt="world-unloaded", brace),
    shape: Convex,
  }),
  World.newline(brace, "world-open"),
];

let is_unloaded = (t: Tile.t): bool =>
  switch (t.children) {
  | [[Grout(g), ..._]] => g.id == Id.derive(~salt="world-unloaded", t.id)
  | []
  | [[]]
  | [[Tile(_) | Secondary(_) | Projector(_), ..._]]
  | [_, _, ..._] => false
  };

/* a slide not loaded shows folded, `⋯`: nothing to type into */
let fold_model =
  Sexplib.Sexp.to_string(
    FoldProj.sexp_of_t({
      ...FoldProj.default,
      text: {js|⋯|js},
    }),
  );

let stand_in = (brace: Tile.t): Piece.t =>
  Piece.Projector(
    ProjectorCore.mk(
      ~id=Id.derive(~salt="world-fold", brace.id),
      ProjectorCore.Kind.Fold,
      Piece.Tile({
        ...brace,
        children: [unloaded(brace.id)],
      }),
      fold_model,
    ),
  );

/* [wrapper] with [body] as its brace's: members between a linebreak
   each side, or the placeholder */
let with_body = (wrapper: Segment.t, body: option(Segment.t)): Segment.t =>
  List.map(
    ~f=
      (p: Piece.t) =>
        switch (p, body) {
        | (Tile(t), Some(members)) when is_brace(t) =>
          Piece.Tile({
            ...t,
            children: [World.body(t.id, members)],
          })
        | (Tile(t), None) when is_brace(t) => stand_in(t)
        | (p, _) => p
        },
    wrapper,
  );

/* members separated by `;`, a linebreak after each */
let separated = (~salt: string, items: list((Id.t, Segment.t))): Segment.t =>
  List.concat(
    List.mapi(
      ~f=
        (i, (id, item)) =>
          i == List.length(items) - 1
            ? item
            : item
              @ [
                Piece.Tile({
                  id: Id.derive(~salt=salt ++ "-semi", id),
                  form: Form.Compound(CellJoin),
                  sort: Mod,
                  shards: [0],
                  children: [],
                }),
                World.newline(id, salt ++ "-gap"),
              ],
      items,
    ),
  );

let rec module_of = (~name: string, node: node): option((Id.t, Segment.t)) =>
  switch (node) {
  | Slide(path, members) =>
    let id = slide_id(path);
    Option.map(
      ~f=w => (id, with_body(with_head(id, w), members)),
      slide_wrapper(~name, path),
    );
  | Folder(path, kids) =>
    let id = folder_id(path);
    Option.bind(folder_wrapper(~name, path), ~f=w =>
      Option.map(
        ~f=body => (id, with_body(with_head(id, w), Some(body))),
        level(kids),
      )
    );
  }
/* a level's modules, named uniquely, separated */
and level = (nodes: list(node)): option(Segment.t) => {
  let leaf =
    fun
    | Slide(path, _)
    | Folder(path, _) => List.nth_exn(path, List.length(path) - 1);
  let items =
    List.map2_exn(
      ~f=(name, node) => module_of(~name, node),
      names(List.map(~f=leaf, nodes)),
      nodes,
    );
  List.for_all(~f=Option.is_some, items)
    ? Some(
        separated(
          ~salt="world-level",
          List.map(~f=x => Option.value_exn(x), items),
        ),
      )
    : None;
};

/* what the pieces between the library and the tree derive from */
let root_anchor = Id.mk_str("world-root");

/* the document: [library]'s items, then [slides] in their folders */
let assemble =
    (~library: Segment.t, slides: list((path, option(Segment.t))))
    : option(Segment.t) => {
  let anchor = root_anchor;
  Option.map(
    ~f=body => World.prefix(~anchor, library) @ body,
    level(nest(slides)),
  );
};

/* the pieces from the tile with id [id] to the end of its level */
let rec from_tile = (~id: Id.t, seg: Segment.t): option(Segment.t) =>
  switch (seg) {
  | [] => None
  | [Tile(t), ..._] when t.id == id => Some(seg)
  | [Tile(t), ...rest] =>
    switch (List.find_map(~f=from_tile(~id), t.children)) {
    | Some(found) => Some(found)
    | None => from_tile(~id, rest)
    }
  | [_, ...rest] => from_tile(~id, rest)
  };

type body =
  | Loaded(Segment.t)
  | Unloaded
  | Gone;

/* the slide [slide]'s members, if loaded */
let body = (~slide: Id.t, seg: Segment.t): body =>
  switch (from_tile(~id=slide, seg)) {
  | None => Gone
  | Some([_, ...after]) =>
    /* its definition: the next brace or placeholder at its level */
    let rec go = (ps: Segment.t) =>
      switch (ps) {
      /* a body folded (the stand-in, or folded by hand) */
      | [Tile(t), ..._]
      | [Projector({syntax: Tile(t), _}), ..._] when is_brace(t) =>
        switch (t.children) {
        | _ when is_unloaded(t) => Unloaded
        | [kid] => Loaded(World.members_of_body(t.id, kid))
        | _ => Gone
        }
      | [Secondary(_), ...rest] => go(rest)
      | []
      | [Tile(_) | Projector(_) | Grout(_), ..._] => Gone
      };
    go(after);
  | Some([]) => Gone
  };

type shown =
  | Folded /* not loaded, behind its stand-in */
  | Opened /* not loaded, its stand-in's fold undone */
  | Shown; /* loaded */

/* each slide's body in one walk of the tree's skeleton: into folders'
   bodies, never a slide's members ([folder], [slide]: which module tiles
   are which) */
let skeleton =
    (~folder: Id.t => bool, ~slide: Id.t => bool, seg: Segment.t)
    : list((Id.t, shown)) => {
  let rec brace_after = (ps: Segment.t) =>
    switch (ps) {
    | [Tile(b), ..._] when is_brace(b) => Some((b, false))
    | [Projector({syntax: Tile(b), _}), ..._] when is_brace(b) =>
      Some((b, true))
    | [Secondary(_), ...rest] => brace_after(rest)
    | []
    | [Tile(_) | Projector(_) | Grout(_), ..._] => None
    };
  let rec level = (ps: Segment.t, found) =>
    switch (ps) {
    | [] => found
    | [Tile(t), ...rest] when folder(t.id) =>
      let found =
        switch (brace_after(rest)) {
        | Some((b, _)) =>
          List.fold(b.children, ~init=found, ~f=(f, k) => level(k, f))
        | None => found
        };
      level(rest, found);
    | [Tile(t), ...rest] when slide(t.id) =>
      let found =
        switch (brace_after(rest)) {
        | Some((b, folded)) => [
            (t.id, is_unloaded(b) ? folded ? Folded : Opened : Shown),
            ...found,
          ]
        | None => found
        };
      level(rest, found);
    | [_, ...rest] => level(rest, found)
    };
  List.rev(level(seg, []));
};

/* the slide's `⋯` opened by hand: its brace shows, its body not loaded */
let opened = (~slide: Id.t, seg: Segment.t): bool =>
  switch (from_tile(~id=slide, seg)) {
  | Some([_, ...after]) =>
    let rec go = (ps: Segment.t) =>
      switch (ps) {
      | [Tile(t), ..._] when is_brace(t) => is_unloaded(t)
      | [Secondary(_), ...rest] => go(rest)
      | []
      | [Tile(_) | Projector(_) | Grout(_), ..._] => false
      };
    go(after);
  | Some([])
  | None => false
  };

/* [seg] with the slide [slide]'s body [members] */
let load = (~slide: Id.t, members: Segment.t, seg: Segment.t): Segment.t => {
  /* the pieces after the slide's tile, its body filled */
  let rec fill = (ps: Segment.t): Segment.t =>
    switch (ps) {
    | [Tile(brace), ...rest]
    | [Projector({syntax: Tile(brace), _}), ...rest] when is_brace(brace) => [
        Piece.Tile({
          ...brace,
          children: [World.body(brace.id, members)],
        }),
        ...rest,
      ]
    | [Secondary(_) as p, ...rest] => [p, ...fill(rest)]
    | ps => ps
    };
  let rec level = (ps: Segment.t): (Segment.t, bool) =>
    switch (ps) {
    | [] => ([], false)
    | [Tile(t) as p, ...rest] when t.id == slide => (
        [p, ...fill(rest)],
        true,
      )
    | [Tile(t) as p, ...rest] =>
      let found = ref(false);
      let kids =
        List.map(
          ~f=
            kid =>
              if (found^) {
                kid;
              } else {
                let (kid, hit) = level(kid);
                found := hit;
                kid;
              },
          t.children,
        );
      if (found^) {
        (
          [
            Piece.Tile({
              ...t,
              children: kids,
            }),
            ...rest,
          ],
          true,
        );
      } else {
        let (rest, hit) = level(rest);
        ([p, ...rest], hit);
      };
    | [p, ...rest] =>
      let (rest, hit) = level(rest);
      ([p, ...rest], hit);
    };
  fst(level(seg));
};

/* what an item binds at run time */
let binds = (item: Language.Mod.t): list(string) =>
  switch (item.term) {
  | ModLet(p, _) => Language.Pat.bound_vars(p)
  | ModVal(x, _) => [x]
  | ModuleMod(mp, _) => Option.to_list(Language.MPat.name(mp))
  /* no value: a type, a statement, unfinished */
  | ModType(_)
  | ModExp(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => []
  };

let def_of = (item: Language.Mod.t): option(Language.Exp.t) =>
  switch (item.term) {
  | ModLet(_, e)
  | ModVal(_, e)
  | ModuleMod(_, e)
  | ModExp(e) => Some(e)
  | ModType(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => None
  };

/* sealed to the empty signature: its value has no members */
let sealed_empty = (item: Language.Mod.t): bool =>
  switch (item.term) {
  | ModLet({term: Asc(_, {term: Sig(s), _}), _}, _) =>
    List.is_empty(Language.Sig.items(s))
  | _ => false
  };

/* what of a module's items runs, by item id: each whole, empty (a module
   sealed to `{}`: its sealed value has no members), or itself cut. an
   item not listed doesn't run */
type part =
  | Whole
  | Empty
  | Inside(cut)
and cut = Id.Map.t(part);

let rec equal_part = (a: part, b: part): bool =>
  switch (a, b) {
  | (Whole, Whole)
  | (Empty, Empty) => true
  | (Inside(c), Inside(c')) => equal_cut(c, c')
  | (Whole | Empty | Inside(_), _) => false
  }
and equal_cut = (a: cut, b: cut): bool => Id.Map.equal(equal_part, a, b);

/* a run: the elaboration it was cut from, and the cut */
type run = {
  whole: Language.Exp.t,
  cut,
};

let with_def =
    (f: Language.Exp.t => Language.Exp.t, item: Language.Mod.t)
    : Language.Mod.t =>
  switch (item.term) {
  | ModLet(p, def) => {
      ...item,
      term: ModLet(p, f(def)),
    }
  | ModuleMod(mp, def) => {
      ...item,
      term: ModuleMod(mp, f(def)),
    }
  | ModVal(x, def) => {
      ...item,
      term: ModVal(x, f(def)),
    }
  | ModExp(_)
  | ModType(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => item
  };

/* [e]'s module value with only what [c] keeps. [changed]: each module
   value it cut, with what it runs as, or emptied (None) */
let rec apply =
        (
          ~changed: ref(list((Language.Exp.t, option(Language.Exp.t))))=ref(
                                                                    [],
                                                                    ),
          c: cut,
          e: Language.Exp.t,
        )
        : Language.Exp.t =>
  switch (e.term) {
  | Module(items) => {
      ...e,
      term:
        Module(
          List.filter_map(
            ~f=
              item =>
                switch (Id.Map.find_opt(Language.Mod.rep_id(item), c)) {
                | None => None
                | Some(Whole) => Some(item)
                | Some(Empty) =>
                  Some(
                    with_def(
                      def => {
                        let empty: Language.Exp.t = {
                          ...def,
                          term: Module([]),
                        };
                        changed := [(def, None), ...changed^];
                        empty;
                      },
                      item,
                    ),
                  )
                | Some(Inside(c)) =>
                  Some(
                    with_def(
                      def => {
                        let cut = apply(~changed, c, def);
                        changed := [(def, Some(cut)), ...changed^];
                        cut;
                      },
                      item,
                    ),
                  )
                },
            items,
          ),
        ),
    }
  | _ => e
  };

/* what runs for a view zoomed into the module at the end of [trail]
   (module ids from the top level down; [] the whole program), on demand:
   the zoomed module whole, and on each level above it the module on the
   way and before it what the kept items mention, transitively. A module
   sealed to `{}` kept for a mention runs empty. At the top level, what
   [cached] names (the bake's library) isn't kept: Builtins.env_for
   supplies it. None: [trail] isn't a path of modules, and all runs */
let run_cut =
    (~cached: string => bool, ~trail: list(Id.t), elab: Language.Exp.t)
    : option(cut) => {
  let library = (i: Language.Mod.t) =>
    !List.is_empty(binds(i)) && List.for_all(~f=cached, binds(i));
  let rec go = (~top, trail, e: Language.Exp.t): option(cut) =>
    switch (trail, e.term) {
    | ([], Module(items)) when top =>
      Some(
        List.fold(items, ~init=Id.Map.empty, ~f=(c, i) =>
          library(i) ? c : Id.Map.add(Language.Mod.rep_id(i), Whole, c)
        ),
      )
    | ([m, ...below], Module(items)) =>
      switch (ListUtil.findi_opt(i => Language.Mod.rep_id(i) == m, items)) {
      | None => None
      | Some((n, item)) =>
        let part =
          switch (below, item.term) {
          | ([_, ..._], ModLet(_, def)) =>
            Option.map(~f=c => Inside(c), go(~top=false, below, def))
          | ([], _)
          | (
              [_, ..._],
              ModVal(_) | ModuleMod(_) | ModExp(_) | ModType(_) | Invalid(_) |
              EmptyHole |
              MultiHole(_),
            ) =>
            Some(Whole)
          };
        Option.map(
          ~f=
            part => {
              let mentions = (d: Language.Exp.t) =>
                Language.Builtins.mentioned(
                  ~keep=x => !(top && cached(x)),
                  d,
                );
              let demand = Stdlib.Hashtbl.create(16);
              let want = d =>
                List.iter(
                  ~f=x => Stdlib.Hashtbl.replace(demand, x, ()),
                  mentions(d),
                );
              switch (part, item.term) {
              | (Inside(c), ModLet(_, def)) => want(apply(c, def))
              | (Whole | Empty, _)
              | (
                  Inside(_),
                  ModVal(_) | ModuleMod(_) | ModExp(_) | ModType(_) |
                  Invalid(_) |
                  EmptyHole |
                  MultiHole(_),
                ) =>
                Option.iter(~f=want, def_of(item))
              };
              List.fold(
                List.rev(ListUtil.take(n, items)),
                ~init=Id.Map.singleton(Language.Mod.rep_id(item), part),
                ~f=(c, i: Language.Mod.t) => {
                  let names = binds(i);
                  if (List.exists(~f=Stdlib.Hashtbl.mem(demand), names)) {
                    List.iter(~f=Stdlib.Hashtbl.remove(demand), names);
                    if (sealed_empty(i)) {
                      Id.Map.add(Language.Mod.rep_id(i), Empty, c);
                    } else {
                      Option.iter(~f=want, def_of(i));
                      Id.Map.add(Language.Mod.rep_id(i), Whole, c);
                    };
                  } else {
                    c;
                  };
                },
              );
            },
          part,
        );
      }
    | _ => None
    };
  go(~top=true, trail, elab);
};

let run_elab =
    (~cached: string => bool, ~trail: list(Id.t), elab: Language.Exp.t)
    : Language.Exp.t =>
  switch (run_cut(~cached, ~trail, elab)) {
  | Some(c) => apply(c, elab)
  | None => elab
  };

/* [s] as cut: its elaboration, and the analysis of the expressions in it,
   so a request carries what runs. The evaluator reuses a result while
   its entry's elab_term stays the same, so a module value the cut changed
   has what it runs as: a cut one its cut value, an emptied one no entry
   (its value is trivial) */
let run_statics = (c: cut, s: CachedStatics.t): CachedStatics.t => {
  let changed = ref([]);
  let elaborated = apply(~changed, c, s.elaborated);
  /* a module root (members) is a module value too: it runs as cut */
  changed := [(s.elaborated, Some(elaborated)), ...changed^];
  let ids = ref([]);
  let _: Language.Exp.t =
    Language.Exp.map_term(
      ~f_exp=
        (cont, e) => {
          ids := Language.IdTagged.ids(e) @ ids^;
          cont(e);
        },
      elaborated,
    );
  let info_map =
    List.fold(ids^, ~init=Id.Map.empty, ~f=(m, id) =>
      switch (Id.Map.find_opt(id, s.info_map)) {
      | Some(info) => Id.Map.add(id, info, m)
      | None => m
      }
    );
  let info_map =
    List.fold(changed^, ~init=info_map, ~f=(m, (was: Language.Exp.t, runs)) =>
      List.fold(Language.IdTagged.ids(was), ~init=m, ~f=(m, id) =>
        switch (runs, Id.Map.find_opt(id, m)) {
        | (None, _) => Id.Map.remove(id, m)
        | (Some(runs), Some(Language.Info.InfoExp(i)))
            when phys_equal(i.elab_term, was) =>
          Id.Map.add(
            id,
            Language.Info.InfoExp({
              ...i,
              elab_term: runs,
            }),
            m,
          )
        | (Some(_), Some(_) | None) => m
        }
      )
    );
  {
    ...s,
    elaborated,
    info_map,
  };
};

/* [seg] split at its first top-level tile among [heads]: the library's
   items (without what assembling added after them, derived from
   [anchor]) and the rest */
let split_library =
    (~anchor: Id.t, ~heads: list(Id.t), seg: Segment.t)
    : option((Segment.t, Segment.t)) => {
  let ours =
    List.map(
      ~f=salt => Id.derive(~salt, anchor),
      ["world-library-end", "world-gap-1", "world-gap-2"],
    );
  let rec go = (before, rest: Segment.t) =>
    switch (rest) {
    | [Piece.Tile(t), ..._] when List.mem(heads, t.id, ~equal=Poly.equal) =>
      Some((
        List.filter(
          ~f=
            (p: Piece.t) => !List.mem(ours, Piece.id(p), ~equal=Poly.equal),
          List.rev(before),
        ),
        rest,
      ))
    | [p, ...rest] => go([p, ...before], rest)
    | [] => None
    };
  go([], seg);
};

/* [seg] with [library] in place of its library's items */
let with_library =
    (~anchor: Id.t, ~heads: list(Id.t), ~library: Segment.t, seg: Segment.t)
    : option(Segment.t) =>
  Option.map(
    ~f=((_, rest)) => World.prefix(~anchor, library) @ rest,
    split_library(~anchor, ~heads, seg),
  );
