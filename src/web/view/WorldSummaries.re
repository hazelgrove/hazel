open Haz3lcore;
open Poly;

/* what the World's unloaded slides are (WorldSummary), computed one a
   tick while the editor is idle. Held for
   the session, against the library and the stored slide they were made
   from */

type made_from = {
  library: string,
  content: int,
};

let table: Stdlib.Hashtbl.t(string, (made_from, WorldSummary.t)) =
  Stdlib.Hashtbl.create(64);

/* bumped as summaries arrive: views keyed on it redraw */
let version = ref(0);

/* the summaries still to make, as last seen: the tick asks for a step
   only while there are some, or once the library or a stored slide
   changes */
let wanted = ref(false);

let library = () =>
  Stdlib.Digest.string(
    !String.equal(LibraryDoc.source^, "")
      ? LibraryDoc.source^ : Option.value(LibraryDoc.shipped^, ~default=""),
  );

let last_library = ref("");
let last_stamp = ref(0);

let due = (): bool => {
  let lib = library();
  if (lib != last_library^ || ScratchPersist.last_stamp^ != last_stamp^) {
    last_library := lib;
    last_stamp := ScratchPersist.last_stamp^;
    wanted := true;
  };
  wanted^;
};

/* the World opened: its unloaded slides want summaries */
let on_load = (m: 'm): 'm => {
  wanted := true;
  m;
};

/* no input for a second and no analysis waiting */
let idle = (): bool =>
  StaticsTiming.Browser.now()
  -. StaticsTiming.Browser.last_input() > 1000.
  && !CodeWithStatics.StaticsDebounce.pending();

let made_from = (name: string): made_from => {
  library: library(),
  content: WorldDeck.content_stamp(name),
};

/* [name]'s summary, made from the library and the slide as they are */
let find = (name: string): option(WorldSummary.t) =>
  switch (Stdlib.Hashtbl.find_opt(table, name)) {
  | Some((from, s)) when from == made_from(name) => Some(s)
  | Some(_)
  | None => None
  };

/* the perf corpora (expression programs): no summary */
let skipped = (name: string): bool =>
  switch (WorldDeck.deck_slide(name)) {
  | Some(("doc", inner)) =>
    List.exists(
      ~f=((n, root, _)) => n == inner && root == Sort.Exp,
      Init.documentation_slides,
    )
  | Some(_)
  | None => false
  };

/* the slides [doc] holds unloaded that have no summary yet */
let missing = (doc: Segment.t): list(string) =>
  List.filter_map(
    ~f=
      ((name, s)) =>
        s == WorldTree.Folded
        && !skipped(name)
        && Option.is_none(find(name))
          ? Some(name) : None,
    WorldDeck.shown(doc),
  );

/* one summary made, if [doc] lacks any; whether the outline shows it
   (error_rows: a slide with errors), so a step redraws only then */
let step = (~settings: Language.CoreSettings.t, doc: Segment.t): bool =>
  switch (missing(doc)) {
  | [] =>
    wanted := false;
    false;
  | [name, ...rest] =>
    let summary =
      WorldSummary.of_members(
        ~settings,
        ~ctx_in=
          Language.Builtins.ctx_init(Some(Language.Operators.default_mode)),
        fst(WorldDeck.members(name)),
      );
    Stdlib.Hashtbl.replace(table, name, (made_from(name), summary));
    wanted := rest != [];
    let shows = summary.errors > 0;
    if (shows) {
      incr(version);
    };
    shows;
  };

/* the World's slides summarized with errors, as outline rows: each slide
   and the folders above it */
let error_rows = (): list(Id.t) =>
  List.concat_map(
    ~f=
      name =>
        switch (find(name)) {
        | Some(s) when s.errors > 0 =>
          let path = WorldDeck.path(name);
          List.init(List.length(path) - 1, ~f=i =>
            WorldTree.folder_id(Util.ListUtil.take(i + 1, path))
          )
          @ [WorldTree.slide_id(path)];
        | Some(_)
        | None => []
        },
    WorldDeck.names(),
  )
  |> Util.ListUtil.dedup;
