open Haz3lcore;
open Util;
open Poly;

/* The world tree's deck: every
   Documentation and Scratch slide in one program (WorldTree), the
   library's items first. Its slides are named by path ("Documentation /
   B2T2 / Dot Product"), so the top bar's crumbs are the tree's folders.
   One program is live, in the current slide; switching moves it to the
   slide switched to, loading that slide's members on first visit. Each
   slide's content is stored once, under its deck's key (home), which
   World, Documentation and Scratch all read and write; only the World's
   view of it (caret, pins, folds) and its agent are under the world's. */

module Persist = ScratchPersist;
module Scratchpad = ScratchModel.Scratchpad;
module Model = ScratchModel.Model;

let prefix = ScratchModel.prefix(World);

/* between a slide path's parts, as SlidePath reads them */
let sep = " / ";

let path = (name: string): WorldTree.path =>
  SlidePath.segments(SlidePath.of_string(name));

let slide_id = (name: string): Id.t => WorldTree.slide_id(path(name));

/* the deck a slide belongs to: its prefix and name there */
let legacy = (name: string): option((string, string)) =>
  switch (path(name)) {
  | ["Documentation", ...rest] when !List.is_empty(rest) =>
    Some(("doc", String.concat(~sep, rest)))
  | ["Scratch", ...rest] when !List.is_empty(rest) =>
    Some(("scratch", String.concat(~sep, rest)))
  | _ => None
  };

/* the World's name for the deck [deck]'s slide [n] (legacy's inverse) */
let world_name = (deck: ScratchModel.deck, n: string): option(string) =>
  switch (deck) {
  | Documentation => Some("Documentation" ++ sep ++ n)
  | Scratch => Some("Scratch" ++ sep ++ n)
  | World => None
  };

/* where a slide's content is kept: its deck's key, one store for every
   mode (a name in no deck, under the world's) */
let home = (name: string): (string, string) =>
  Option.value(legacy(name), ~default=(prefix, name));

/* the slides: Documentation's code slides, then Scratch's (the decks'
   lists, read from storage: kept until a list changes or the World
   loads) */
let names_memo: ref(option(list(string))) = ref(None);
let forget_names = () => names_memo := None;
let read_names = (): list(string) => {
  let names = (meta: option(Persist.slide_meta), defaults) =>
    switch (meta) {
    | Some(m) => m.names
    | None => defaults
    };
  let drv = Init.documentation_drv_slide_names();
  let docs = List.map(~f=fst, snd(Lazy.force(Init.startup).documentation));
  let docs =
    names(
      /* as Documentation offers them (Editors.load_documentation) */
      Persist.load_meta_with_shipped("doc", ~shipped=docs @ drv),
      docs,
    )
    |> List.filter(~f=n => !List.mem(drv, n, ~equal=Poly.equal));
  let scratch =
    names(
      Persist.load_meta("scratch"),
      List.map(~f=fst, snd(Lazy.force(Init.startup).scratch)),
    );
  List.map(~f=n => "Documentation" ++ sep ++ n, docs)
  @ List.map(~f=n => "Scratch" ++ sep ++ n, scratch);
};
let names = (): list(string) =>
  switch (names_memo^) {
  | Some(names) => names
  | None =>
    let names = read_names();
    names_memo := Some(names);
    names;
  };

/* the slide [name]'s members as stored at its home, else its shipped
   text; a program with no member form is one expression member */
let members = (name: string): (Segment.t, Refractors.RefractorList.t) => {
  let shipped = (p, n) => {
    let persisted =
      String.equal(p, "doc")
        ? Init.default_documentation_slide_name(n)
        : Init.empty_cell_editor_persistent(~root=Exp);
    let root = persisted.editor.root;
    let z = PersistentZipper.unpersist(persisted.editor.zipper, ~root);
    (Zipper.unselect_and_zip(~erase_buffer=true, z), root, []);
  };
  let (hp, hn) = home(name);
  let (seg, root, probes) =
    switch (Persist.stored(hp, hn), legacy(name)) {
    | (Some(s), _) => s
    | (None, Some((p, n))) => shipped(p, n)
    | (None, None) => ([], Sort.Mod, [])
    };
  (World.members_of(~root, seg) |> Option.value(~default=seg), probes);
};

/* [members]' source's stamp (Persist.content_stamp): the same while
   what it reads is */
let content_stamp = (name: string): int => {
  let (p, n) = home(name);
  Persist.content_stamp(p, n);
};

/* per loaded slide, the members last written */
let last_saved: Stdlib.Hashtbl.t(string, Segment.t) =
  Stdlib.Hashtbl.create(16);

/* the slides whose members are in the program this session: what saves
   write (a slide not loaded holds an empty stand-in) */
let loaded: Stdlib.Hashtbl.t(string, unit) = Stdlib.Hashtbl.create(16);

let zipper = (~probes, doc: Segment.t): Zipper.t =>
  Zipper.unzip(~direction=Left, doc)
  |> Zipper.remold_regrout(Right, ~root=Mod)
  |> ZipperBase.update_refractors(_, r =>
       Refractors.{
         ...r,
         manuals: probes,
       }
     );

let editor = (~settings, ~probes, doc: Segment.t): CellEditor.Model.t =>
  CellEditor.Model.unpersist_with(
    ~settings,
    ~t_cache=WorldSlide.parse_cache,
    ~m_cache=WorldSlide.layout_cache,
    ~zipper=zipper(~probes, doc),
    Init.empty_cell_editor_persistent(~root=Mod),
  );

/* the current slide's saved view, waiting for its outline (RestorePins
   puts it in the world's paths, under the slide's module) */
let stage_view = (name: string): unit => {
  Persist.stage_side(prefix, name);
  Stdlib.Hashtbl.replace(
    Persist.pending_pins,
    Persist.content_key(prefix, name),
    Persist.read_side(prefix, name),
  );
  Stdlib.Hashtbl.remove(
    Persist.world_roots,
    Persist.content_key(prefix, name),
  );
};

/* the deck, its program with [current]'s members loaded */
let load = (~settings): Model.t => {
  Stdlib.Hashtbl.reset(loaded);
  Stdlib.Hashtbl.reset(last_saved);
  forget_names();
  let names = names();
  let current =
    switch (Persist.load_meta(prefix)) {
    | Some({current, names: saved}) =>
      switch (List.nth(saved, current)) {
      | Some(n) =>
        ListUtil.findi_opt(m => m == n, names)
        |> Option.map(~f=fst)
        |> Option.value(~default=0)
      | None => 0
      }
    | None => 0
    };
  let current_name = List.nth_exn(names, current);
  let (mine, probes) = members(current_name);
  Stdlib.Hashtbl.replace(loaded, current_name, ());
  let doc =
    WorldTree.assemble(
      ~library=WorldSlide.library(),
      List.map(
        ~f=n => (path(n), n == current_name ? Some(mine) : None),
        names,
      ),
    )
    |> Option.value_exn;
  stage_view(current_name);
  {
    current,
    scratchpads:
      List.mapi(
        ~f=
          (i, n) =>
            i == current
              ? Scratchpad.mk_code(
                  ~name=n,
                  ~editor=editor(~settings, ~probes, doc),
                  ~world=slide_id(n),
                  (),
                )
              : Scratchpad.dormant_code(n),
        names,
      ),
  };
};

/* the probes stored for the slide [name] still anchored in [members] */
let stored_probes = (name: string, members: Segment.t) => {
  let (p, n) = home(name);
  Persist.read_probes(p, n, members);
};

/* switched to the current slide: the live program moves there, with the
   slide's members loaded if they aren't yet */
let hydrate_current = (~settings, model: Model.t): Model.t => {
  let target = List.nth_exn(model.scratchpads, model.current);
  let live =
    ListUtil.findi_opt(
      (sp: Scratchpad.t) =>
        switch (sp.kind) {
        | Code(_) => !sp.dormant
        | Drv(_) => false
        },
      model.scratchpads,
    );
  switch (live) {
  | _ when !target.dormant => model
  | Some((k, {name: old, kind: Code(code), _})) =>
    let slide = slide_id(target.name);
    let doc = Program.document(code.program);
    let probes = Program.probes(code.program);
    let (doc, probes) =
      switch (WorldTree.body(~slide, doc)) {
      | Unloaded =>
        let (mine, own) = members(target.name);
        (WorldTree.load(~slide, mine, doc), probes @ own);
      /* loaded by a zoom-out: its stored probes weren't */
      | Loaded(mine) =>
        let have = List.map(~f=fst, probes);
        (
          doc,
          probes
          @ List.filter(
              ~f=((id, _)) => !List.mem(have, id, ~equal=Poly.equal),
              stored_probes(target.name, mine),
            ),
        );
      | Gone => (doc, probes)
      };
    Stdlib.Hashtbl.replace(loaded, target.name, ());
    stage_view(target.name);
    {
      ...model,
      scratchpads:
        List.mapi(
          ~f=
            (i, sp: Scratchpad.t) =>
              if (i == k) {
                Scratchpad.dormant_code(old);
              } else if (i == model.current) {
                Scratchpad.mk_code(
                  ~name=target.name,
                  ~editor=editor(~settings, ~probes, doc),
                  ~world=slide,
                  (),
                );
              } else {
                sp;
              },
          model.scratchpads,
        ),
    };
  | Some((_, {kind: Drv(_), _}))
  | None => load(~settings)
  };
};

/* the slides' and folders' module ids, for the names as they are */
let tables_memo = ref(None);
let tables = () => {
  let names = names();
  switch (tables_memo^) {
  | Some((n, t)) when phys_equal(n, names) => t
  | Some(_)
  | None =>
    let slides = Stdlib.Hashtbl.create(97);
    let folders = Stdlib.Hashtbl.create(31);
    List.iter(
      ~f=
        name => {
          let p = path(name);
          Stdlib.Hashtbl.replace(slides, WorldTree.slide_id(p), name);
          List.iteri(
            ~f=
              (i, _) =>
                if (i < List.length(p) - 1) {
                  Stdlib.Hashtbl.replace(
                    folders,
                    WorldTree.folder_id(ListUtil.take(i + 1, p)),
                    (),
                  );
                },
            p,
          );
        },
      names,
    );
    tables_memo := Some((names, (slides, folders)));
    (slides, folders);
  };
};

/* each slide's body in [doc], by name, in one walk of the skeleton */
let shown = (doc: Segment.t): list((string, WorldTree.shown)) => {
  let (slides, folders) = tables();
  WorldTree.skeleton(
    ~folder=Stdlib.Hashtbl.mem(folders),
    ~slide=Stdlib.Hashtbl.mem(slides),
    doc,
  )
  |> List.map(~f=((id, s)) => (Stdlib.Hashtbl.find(slides, id), s));
};

/* a slide's `⋯` opened in the code: its members load in place, with
   their probes, as if they had been there all along (no undo step) */
let load_unfolded = (~settings: Settings.t, model: Model.t): Model.t =>
  switch (List.nth_exn(model.scratchpads, model.current)) {
  | {kind: Code({world: Some(_), program, _} as code), dormant: false, _} =>
    let doc = Program.document(program);
    switch (
      List.filter_map(
        ~f=((name, s)) => s == WorldTree.Opened ? Some(name) : None,
        shown(doc),
      )
    ) {
    | [] => model
    | opened =>
      let (doc, probes) =
        List.fold(
          opened,
          ~init=(doc, []),
          ~f=((doc, probes), name) => {
            let (mine, own) = members(name);
            Stdlib.Hashtbl.replace(loaded, name, ());
            (
              WorldTree.load(~slide=slide_id(name), mine, doc),
              probes @ own,
            );
          },
        );
      Model.with_current_kind(
        Code(
          Workspace.with_segment(~settings, ~more_probes=probes, code, doc),
        ),
        model,
      );
    };
  | {kind: Code({world: None, _}), _}
  | {kind: Code(_), dormant: true, _}
  | {kind: Drv(_), _} => model
  };

/* the loaded slides other than the current one, where changed (an edit
   at the program level), as members at a module root; the current one,
   its view and the deck's place go through Persist.save_current */
let save = (model: Model.t): unit =>
  HazelDB.kv_batch(() => {
    Persist.save_current'(
      ~content=home(List.nth_exn(model.scratchpads, model.current).name),
      prefix,
      model,
    );
    switch (List.nth_exn(model.scratchpads, model.current)) {
    | {kind: Code({program, _}), dormant: false, name: current} =>
      let doc = lazy(Program.document(program));
      let probes = lazy(Program.probes(program));
      Stdlib.Hashtbl.iter(
        (name, ()) =>
          if (name != current) {
            switch (WorldTree.body(~slide=slide_id(name), Lazy.force(doc))) {
            | Loaded(mine) =>
              let same =
                switch (Stdlib.Hashtbl.find_opt(last_saved, name)) {
                | Some(prev) =>
                  List.length(prev) == List.length(mine)
                  && List.for_all2_exn(~f=phys_equal, prev, mine)
                | None => false
                };
              if (!same) {
                Stdlib.Hashtbl.replace(last_saved, name, mine);
                let ids = Segment.ids(mine);
                let z =
                  Zipper.unzip(mine)
                  |> ZipperBase.update_refractors(_, r =>
                       Refractors.{
                         ...r,
                         manuals:
                           List.filter(
                             ~f=
                               ((id, _)) =>
                                 List.mem(ids, id, ~equal=Poly.equal),
                             Lazy.force(probes),
                           ),
                       }
                     );
                let (p, n) = home(name);
                Persist.save_items(p, n, z);
                Persist.save_slide_kind(
                  p,
                  n,
                  CodePersist({
                    editor:
                      Some({
                        editor:
                          Editor.Model.mk_persistent(
                            PersistentZipper.of_text(
                              PersistentZipper.to_string(z) ++ "\n",
                            ),
                            ~root=Mod,
                          ),
                        result:
                          EvalResult.Model.init |> EvalResult.Model.persist,
                      }),
                    agent: Agent.Persistent.persist(Agent.Utils.init()),
                  }),
                );
              };
            | Unloaded
            | Gone => ()
            };
          },
        loaded,
      );
    | {kind: Code(_), dormant: true, _}
    | {kind: Drv(_), _} => ()
    };
  });

/* the slide names Documentation's or Scratch's deck keeps */
let deck_names = (p: string): list(string) =>
  switch (Persist.load_meta(p)) {
  | Some(m) => m.names
  | None =>
    List.map(
      ~f=fst,
      snd(
        String.equal(p, "doc")
          ? Lazy.force(Init.startup).documentation
          : Lazy.force(Init.startup).scratch,
      ),
    )
  };

let set_deck_names = (p: string, names: list(string)): unit => {
  forget_names();
  let current =
    switch (Persist.load_meta(p)) {
    | Some(m) => min(m.current, max(0, List.length(names) - 1))
    | None => 0
    };
  Persist.save_meta(
    p,
    {
      current,
      names,
    },
  );
};

/* [doc] for the deck's slides as they are now: each body as [doc] has it
   (loaded or not), [fresh] ones as given, the library's items as [doc]
   has them */
let reassemble =
    (~fresh: list((string, Segment.t)), doc: Segment.t): option(Segment.t) =>
  Option.bind(
    WorldTree.split_library(
      ~anchor=WorldTree.root_anchor,
      ~heads=WorldSlide.tree_heads,
      doc,
    ),
    ~f=((library, _)) =>
    WorldTree.assemble(
      ~library,
      List.map(
        ~f=
          n =>
            (
              path(n),
              switch (List.Assoc.find(fresh, n, ~equal=Poly.equal)) {
              | Some(m) => Some(m)
              | None =>
                switch (WorldTree.body(~slide=slide_id(n), doc)) {
                | Loaded(m) => Some(m)
                | Unloaded
                | Gone => None
                }
              },
            ),
        names(),
      ),
    )
  );

/* [model] after the deck's slides changed: the live program re-assembled
   for them, on [current] */
let rebuild =
    (
      ~settings,
      ~moved: list((string, Segment.t))=[],
      ~current: string,
      model: Model.t,
    )
    : Model.t =>
  switch (
    List.find_map(
      ~f=
        (sp: Scratchpad.t) =>
          switch (sp.kind) {
          | Code(code) when !sp.dormant => Some(code)
          | Code(_)
          | Drv(_) => None
          },
      model.scratchpads,
    )
  ) {
  | None => load(~settings)
  | Some(code) =>
    let doc = Program.document(code.program);
    let fresh =
      moved
      @ (
        switch (WorldTree.body(~slide=slide_id(current), doc)) {
        | _ when List.Assoc.mem(moved, current, ~equal=Poly.equal) => []
        | Loaded(_) => []
        | Unloaded
        | Gone => [(current, fst(members(current)))]
        }
      );
    switch (reassemble(~fresh, doc)) {
    | None => model
    | Some(doc) =>
      Stdlib.Hashtbl.replace(loaded, current, ());
      stage_view(current);
      let names = names();
      {
        current:
          ListUtil.findi_opt(n => n == current, names)
          |> Option.map(~f=fst)
          |> Option.value(~default=0),
        scratchpads:
          List.map(
            ~f=
              n =>
                n == current
                  ? Scratchpad.mk_code(
                      ~name=n,
                      ~editor=
                        editor(
                          ~settings,
                          ~probes=Program.probes(code.program),
                          doc,
                        ),
                      ~world=slide_id(n),
                      (),
                    )
                  : Scratchpad.dormant_code(n),
            names,
          ),
      };
    };
  };

/* a new Scratch slide, empty, the current one */
let add_scratch = (~settings, model: Model.t): Model.t => {
  let scratch = deck_names("scratch");
  let used =
    List.filter_map(
      ~f=
        n =>
          switch (String.split(~on=' ', n)) {
          | ["Scratchpad", k] => int_of_string_opt(k)
          | _ => None
          },
      scratch,
    );
  let rec free = k => List.mem(used, k, ~equal=Poly.equal) ? free(k + 1) : k;
  let name = "Scratchpad " ++ string_of_int(free(1));
  set_deck_names("scratch", scratch @ [name]);
  rebuild(~settings, ~current="Scratch" ++ sep ++ name, model);
};

/* the current slide gone (its keys too), the one before it current */
let delete_current = (~settings, model: Model.t): Model.t => {
  let name = List.nth_exn(model.scratchpads, model.current).name;
  switch (legacy(name)) {
  | Some((p, n)) =>
    set_deck_names(p, List.filter(~f=m => m != n, deck_names(p)));
    Persist.forget_slide(p, n);
    Persist.forget_slide(prefix, name);
    Stdlib.Hashtbl.remove(loaded, name);
    switch (names()) {
    | [] => model
    | names =>
      let current =
        List.nth_exn(
          names,
          max(0, min(model.current - 1, List.length(names) - 1)),
        );
      rebuild(~settings, ~current, model);
    };
  | None => model
  };
};

/* the current slide under [name] (a path in the same deck): its body as
   the program has it, its keys and its place in its deck's list moved */
let rename_current = (~settings, name: string, model: Model.t): Model.t => {
  let old = List.nth_exn(model.scratchpads, model.current).name;
  let body =
    List.find_map(
      ~f=
        (sp: Scratchpad.t) =>
          switch (sp.kind) {
          | Code(code) when !sp.dormant =>
            switch (
              WorldTree.body(
                ~slide=slide_id(old),
                Program.document(code.program),
              )
            ) {
            | Loaded(m) => Some(m)
            | Unloaded
            | Gone => None
            }
          | Code(_)
          | Drv(_) => None
          },
      model.scratchpads,
    );
  switch (legacy(old), legacy(name), body) {
  | (Some((p, n)), Some((p', n')), Some(body))
      when
        p == p' && name != old && !List.mem(names(), name, ~equal=Poly.equal) =>
    set_deck_names(p, List.map(~f=m => m == n ? n' : m, deck_names(p)));
    Persist.rename_slide(prefix, old, name);
    Persist.rename_slide(p, n, n');
    Stdlib.Hashtbl.remove(loaded, old);
    Stdlib.Hashtbl.remove(
      Persist.world_roots,
      Persist.content_key(prefix, old),
    );
    rebuild(~settings, ~moved=[(name, body)], ~current=name, model);
  | _ => model
  };
};

/* the deck [deck]'s slide [name] deleted there: its World view goes with
   its content, so a later slide of that name starts afresh everywhere */
let forget_deck_slide = (deck: ScratchModel.deck, name: string): unit => {
  Persist.forget_slide(ScratchModel.prefix(deck), name);
  Option.iter(world_name(deck, name), ~f=Persist.forget_slide(prefix));
};

/* the deck [deck]'s slide [old] renamed there: its World view moves too */
let rename_deck_slide =
    (deck: ScratchModel.deck, old: string, name: string): unit => {
  Persist.rename_slide(ScratchModel.prefix(deck), old, name);
  switch (world_name(deck, old), world_name(deck, name)) {
  | (Some(o), Some(n)) => Persist.rename_slide(prefix, o, n)
  | (None, _)
  | (_, None) => ()
  };
};

/* the module ids from the top level down to the slide [name]'s: its
   folders', then its own */
let trail = (name: string): list(Id.t) => {
  let p = path(name);
  List.init(List.length(p) - 1, ~f=i =>
    WorldTree.folder_id(ListUtil.take(i + 1, p))
  )
  @ [WorldTree.slide_id(p)];
};

/* zoomed into another slide's module (or a module inside it), that slide
   is current: the top bar follows the outline, and its members load */
let follow_zoom = (~settings, model: Model.t): Model.t =>
  switch (List.nth_exn(model.scratchpads, model.current)) {
  | {kind: Code({world: Some(slide), view, _}), dormant: false, _} =>
    switch (SlideView.zoom_root(view)) {
    | Some(m) when m != slide =>
      /* the zoom is the module rows from the top level down */
      let above = view.zoom;
      switch (
        ListUtil.findi_opt(
          (sp: Scratchpad.t) =>
            List.mem(above, slide_id(sp.name), ~equal=Poly.equal),
          model.scratchpads,
        )
      ) {
      | Some((i, _)) when i != model.current =>
        hydrate_current(
          ~settings,
          {
            ...model,
            current: i,
          },
        )
      | Some(_)
      | None => model
      };
    | Some(_)
    | None => model
    }
  | {kind: Code({world: None, _}), _}
  | {kind: Code(_), dormant: true, _}
  | {kind: Drv(_), _} => model
  };
