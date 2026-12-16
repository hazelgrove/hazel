open Haz3lcore;
open Util;
open Poly;

/* A slide in the library's world: its
   program is the standard library's items, then the slide as a module
   sealed with `{}` (World). It is stored as its members alone; the
   library is LibraryDoc's, and runs from its bake. */

/* the library a world assembles with: the code that runs, ids and all */
let library = (): Segment.t => LibraryDoc.segment(LibraryDoc.source^);

/* off with `noworld` in the page's query, to compare a build with and
   without worlds (benchmarks, while step 1 settles) */
let enabled: Lazy.t(bool) =
  lazy(
    try(
      !
        Js_of_ocaml.Js.to_bool(
          Js_of_ocaml.Js.Unsafe.global##.location##.search##includes(
            Js_of_ocaml.Js.string("noworld"),
          ),
        )
    ) {
    | _ => true
    }
  );

/* [seg], the slide [name] as stored at [root], in the world: the
   document and the slide's module id; None when no library is shipped or
   the slide has no member form (it stays as it is) */
let enter =
    (~name: string, ~root: Sort.t, seg: Segment.t)
    : option((Segment.t, Id.t)) =>
  Option.is_none(LibraryDoc.shipped^) || !Lazy.force(enabled)
    ? None
    : Option.bind(World.members_of(~root, seg), ~f=members =>
        Option.bind(World.slide_id(name), ~f=slide =>
          Option.map(
            ~f=doc => (doc, slide),
            World.assemble(~library=library(), ~name, members),
          )
        )
      );

/* one parse and layout cache for every world's editor: a slide opened
   after another reuses the library's items as the last one left them */
let parse_cache = MakeTerm.Incr.mk_cache();
let layout_cache = Measured.Incr.mk_cache();

/* a world's statics see the library as its items, not as the bake's
   context: a name deleted from it is unbound */
let ctx = (): Language.Ctx.t =>
  Language.Builtins.ctx_base(Some(Language.Operators.default_mode));

/* the same pieces: zipping rebuilds the tiles around the caret as they
   were, so only those are compared, down to where they share */
let rec same_seg = (a: Segment.t, b: Segment.t): bool =>
  phys_equal(a, b)
  || List.length(a) == List.length(b)
  && List.for_all2_exn(~f=same_piece, a, b)
and same_piece = (a: Piece.t, b: Piece.t): bool =>
  phys_equal(a, b)
  || (
    switch (a, b) {
    | (Tile(t), Tile(u)) =>
      t.id == u.id
      && t.form == u.form
      && t.sort == u.sort
      && t.shards == u.shards
      && List.length(t.children) == List.length(u.children)
      && List.for_all2_exn(~f=same_seg, t.children, u.children)
    | (Tile(_), _)
    | (_, Tile(_)) => false
    | (
        Grout(_) | Secondary(_) | Projector(_),
        Grout(_) | Secondary(_) | Projector(_),
      ) =>
      a == b
    }
  );

/* where [doc]'s library ends: before the tree's top folders, or (one
   slide's world) before the slide's module; and what assembling derived
   the pieces after it from */
let tree_heads = [
  WorldTree.folder_id(["Documentation"]),
  WorldTree.folder_id(["Scratch"]),
];
let library_end = (~slide: Id.t, doc: Segment.t): (Id.t, list(Id.t)) =>
  List.exists(
    ~f=
      (p: Piece.t) =>
        switch (p) {
        | Tile(t) => List.mem(tree_heads, t.id, ~equal=Poly.equal)
        | Grout(_)
        | Secondary(_)
        | Projector(_) => false
        },
    doc,
  )
    ? (WorldTree.root_anchor, tree_heads) : (slide, [slide]);

/* top-level module ids where user code begins: `$prim` is stripped from
   here on */
let boundary = (~slide: Id.t, doc: Segment.t): list(Id.t) =>
  snd(library_end(~slide, doc));

/* the library's items, if [doc] isn't the one that runs */
let library_edit = (~slide: Id.t, doc: Segment.t): option(Segment.t) => {
  let (anchor, heads) = library_end(~slide, doc);
  switch (WorldTree.split_library(~anchor, ~heads, doc)) {
  | Some((lib, _)) => same_seg(lib, library()) ? None : Some(lib)
  | None => None
  };
};

/* [doc] with the library that runs, if it holds another */
let with_running_library = (~slide: Id.t, doc: Segment.t): option(Segment.t) =>
  switch (library_edit(~slide, doc)) {
  | Some(_) =>
    let (anchor, heads) = library_end(~slide, doc);
    WorldTree.with_library(~anchor, ~heads, ~library=library(), doc);
  | None => None
  };

/* what a world's run reads: what its view shows and what that needs
   (WorldTree.run_cut; the library's definitions come from the bake), so
   a request carries the view's size, not the library's; and the cut, by
   which the request's pieces are cut alike (EvalSplit) */
let run_memo:
  Slot.t(
    (list(Id.t), CachedStatics.t),
    (CachedStatics.t, option(WorldTree.run)),
  ) =
  Slot.mk();
let run_statics =
    (~zoom: list(Id.t), s: CachedStatics.t)
    : (CachedStatics.t, option(WorldTree.run)) =>
  Slot.get(
    ~same=((a, s), (b, s')) => a == b && phys_equal(s, s'),
    run_memo,
    (zoom, s),
    () =>
      /* what the view shows: the modules from the top level down to the
         zoomed one */
      switch (
        WorldTree.run_cut(
          ~cached=Language.Builtins.is_library_name,
          ~trail=zoom,
          s.elaborated,
        )
      ) {
      | None => (s, None)
      | Some(cut) => (
          WorldTree.run_statics(cut, s),
          Some({
            whole: s.elaborated,
            cut,
          }),
        )
      },
  );

/* whether [cut] retains any top-level item before the user boundary in
   [whole]: only then does the run execute library source (which needs
   `$prim`) */
let cut_uses_library =
    (~slide: Id.t, ~cut: WorldTree.cut, whole: Language.Exp.t): bool => {
  let items = DefStatics.items_of(whole);
  let heads =
    List.exists(
      ~f=
        (i: Language.Mod.t) =>
          List.mem(tree_heads, Language.Mod.rep_id(i), ~equal=Id.equal),
      items,
    )
      ? tree_heads : [slide];
  let rec go = (items: list(Language.Mod.t)) =>
    switch (items) {
    | [] => false
    | [i, ...rest] =>
      let id = Language.Mod.rep_id(i);
      if (List.mem(heads, id, ~equal=Id.equal)) {
        false;
      } else {
        Id.Map.mem(id, cut) || go(rest);
      };
    };
  go(items);
};

/* what a slide is on its own (export, a share link): a world's members,
   at a module root */
let own_editor = (code: ScratchModel.Scratchpad.code): CellEditor.Model.t =>
  switch (
    Option.bind(code.world, ~f=slide =>
      World.split(~slide, Program.document(code.program))
    )
  ) {
  | Some({members, _}) =>
    CellEditor.Model.mk(Editor.Model.mk(Zipper.unzip(members), ~root=Mod))
  | None => Program.whole(code.program)
  };
