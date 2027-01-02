open Util;

/* A roster in source order points to immutable definitions. A tile id
   can survive an edit, so use it only to find a candidate for sharing.
   Each changed body, including its backup text, gets a fresh key. */
type store = {
  get: string => option(string),
  set: (string, string) => unit,
  remove: string => unit,
};

[@deriving sexp]
type t = {
  roster: list(string),
  context: string,
};

/* Zipper.zip concatenates the selection and its siblings, then closes
   each ancestor around them. Remember where to split them again. Moving
   the caret by playing editor actions would reassemble unfinished tiles.
   An unparsed suggestion is a flat token outside the backup program. */
[@deriving sexp]
type context = (Zipper.t, list((int, int)), int, int);

let context = (z: Zipper.t) => {
  let content = Zipper.clear_unparsed_buffer(z).selection.content;
  let blank: Zipper.t = {
    ...z,
    selection:
      List.is_empty(content)
        ? z.selection
        : {
          ...z.selection,
          content: [],
        },
    relatives: {
      siblings: ([], []),
      ancestors: [],
    },
  };
  let path =
    List.rev_map(z.relatives.ancestors, ~f=((a: Ancestor.t, (pre, _))) =>
      (List.length(pre), List.length(fst(a.children)))
    );
  (
    blank,
    path,
    List.length(fst(z.relatives.siblings)),
    List.length(content),
  );
};

let restore = ((z, path, left, selected): context, whole): Zipper.t => {
  let (seg, ancestors) =
    List.fold(
      path,
      ~init=(whole, []),
      ~f=((seg, ancestors), (at, child)) => {
        let (pre, rest) = ListUtil.split_n(at, seg);
        switch (rest) {
        | [Piece.Tile(t), ...suf] =>
          let (seg, a) = Ancestor.unzip(child, t);
          (seg, [(a, (pre, suf)), ...ancestors]);
        | [Grout(_) | Secondary(_) | Projector(_), ..._]
        | [] => failwith("missing ancestor")
        };
      },
    );
  let (pre, rest) = ListUtil.split_n(left, seg);
  let (content, suf) = ListUtil.split_n(selected, rest);
  {
    ...z,
    selection:
      selected == 0
        ? z.selection
        : {
          ...z.selection,
          content,
        },
    relatives: {
      siblings: (pre, suf),
      ancestors,
    },
  };
};

let item_prefix = "item:";
let is_key = String.is_prefix(~prefix=item_prefix);
let item_key = id => item_prefix ++ id;
let keys = t => List.map(t.roster, ~f=item_key);

let clone = (~get, ~put, { roster, context }: t): t => {
  let remap = Hashtbl.create((module String));
  let roster =
    List.map(roster, ~f=id =>
      switch (Hashtbl.find(remap, id)) {
      | Some(new_id) => new_id
      | None =>
        let new_id = Id.to_string(Id.mk());
        Hashtbl.set(remap, ~key=id, ~data=new_id);
        Option.iter(get(item_key(id)), ~f=put(item_key(new_id)));
        new_id;
      }
    );
  {
    roster,
    context,
  };
};

type saved = {
  slices: list((string, Segment.t)),
  manuals: Refractors.RefractorList.t,
};

/* MarkerParse prints the same holes and projectors as PersistentZipper.
   Adjacent fragments of unfinished syntax need not form a skeleton on
   which to put probe markers. The zipper always retains the probes. */
let encode = (manuals, slice) => {
  let backup =
    try(MarkerParse.seg_to_text(~refractors=manuals, slice)) {
    | Invalid_argument(_) => MarkerParse.seg_to_text(slice)
    };
  Sexplib.Sexp.to_string(Segment.sexp_of_t(slice)) ++ "\n" ++ backup;
};

let save = (~store, ~prev, z: Zipper.t) => {
  let manuals = z.refractors.manuals;
  let previous =
    Option.value(
      prev,
      ~default={
        slices: [],
        manuals: [],
      },
    );
  let by_id = Hashtbl.create((module Id.Key));
  List.iter(previous.slices, ~f=((_, seg) as s) =>
    Hashtbl.add_multi(by_id, ~key=Piece.id(List.hd_exn(seg)), ~data=s)
  );
  let same_pins =
    phys_equal(previous.manuals, manuals)
    || Poly.equal(previous.manuals, manuals);
  /* The text printer unfolds projectors, so a pin on a piece inside a
     fold contributes to this backup too. Only look inside pieces when
     manual probes have changed. */
  let same_backup = slice => {
    let ids = Segment.IDs.all(slice);
    let pins =
      List.filter(~f=((id, _)) => List.mem(ids, id, ~equal=Id.equal));
    Poly.equal(pins(previous.manuals), pins(manuals));
  };
  let reusable = (slice, (_, old)) =>
    /* A move or a remold can rebuild equal pieces. Derived equality
       ignores some ids, so compare all fields of rebuilt pieces. */
    List.equal((a, b) => phys_equal(a, b) || Poly.equal(a, b), old, slice)
    && (same_pins || same_backup(slice));
  let save_item = slice => {
    let candidates =
      Hashtbl.find_multi(by_id, Piece.id(List.hd_exn(slice)));
    switch (List.find(candidates, ~f=reusable(slice))) {
    | Some((id, _)) => (id, slice)
    | None =>
      let id = Id.to_string(Id.mk());
      store.set(item_key(id), encode(manuals, slice));
      (id, slice);
    };
  };
  let slices =
    Zipper.clear_unparsed_buffer(z)
    |> Zipper.zip
    |> Segment.top_items
    |> List.map(~f=save_item);
  let roster = List.map(slices, ~f=fst);
  let keep = Hash_set.of_list((module String), roster);
  List.iter(previous.slices, ~f=((id, _)) =>
    if (!Hash_set.mem(keep, id)) {
      store.remove(item_key(id));
    }
  );
  (
    {
      roster,
      context: sexp_of_context(context(z)) |> Sexplib.Sexp.to_string,
    },
    {
      slices,
      manuals,
    },
  );
};

/* A complete backup is still one program. Parse it together if the
   zipper format has changed. If some text is missing too, keep readable
   pieces (and their ids), with a hole for each missing definition. */
let load = (~store, ~root, { roster, context: encoded }) => {
  let records =
    List.map(roster, ~f=id =>
      Option.bind(store.get(item_key(id)), ~f=String.lsplit2(~on='\n'))
    );
  let read = raw => {
    let (sexp, _) = Option.value_exn(raw);
    switch (Segment.t_of_sexp(Sexplib.Sexp.of_string(sexp))) {
    | [] => failwith("empty item")
    | segment => segment
    };
  };
  let context = () => context_of_sexp(Sexplib.Sexp.of_string(encoded));
  try({
    let slices =
      List.map2_exn(roster, records, ~f=(id, raw) => (id, read(raw)));
    let z = restore(context(), List.concat_map(slices, ~f=snd));
    (
      z,
      Some({
        slices,
        manuals: z.refractors.manuals,
      }),
    );
  }) {
  | _ =>
    let parse = text =>
      try(
        PersistentZipper.parse_text(
          ~source="slide backup",
          ~root,
          text ++ "\n",
        )
      ) {
      /* A decoder can raise any exception. Keep recovering the other items. */
      | _ => None
      };
    let backup =
      List.map(records, ~f=Option.map(~f=snd))
      |> Option.all
      |> Option.bind(~f=texts => parse(String.concat(texts)));
    let partial = () => {
      let last = List.length(records) - 1;
      let recover = (i, text) => {
        /* A slice ending in in or ; needs a following expression.
           Give it a temporary hole and keep only the original slice. */
        let suffix = i == last ? "" : MarkerParse.default_implicit_hole;
        Option.bind(
          parse(text ++ suffix),
          ~f=z => {
            let seg = Zipper.zip(z);
            let body =
              if (i == last) {
                Some(seg);
              } else {
                switch (Segment.top_items(seg)) {
                | [body, [Piece.Grout(_)]] => Some(body)
                /* No other partition isolates the temporary expression. */
                | _ => None
                };
              };
            Option.map(body, ~f=body => (body, z.refractors.manuals));
          },
        );
      };
      let (slices, pins) =
        List.mapi(records, ~f=(i, raw) =>
          try((read(raw), [])) {
          /* Any exception decoding the pieces leaves only this item's text. */
          | _ =>
            switch (Option.bind(raw, ~f=((_, text)) => recover(i, text))) {
            | Some(recovered) => recovered
            | None =>
              let hole = Piece.mk_grout(Convex);
              (
                i == last
                  ? [hole]
                  : [hole, Piece.mk_tile((Compound(CellJoin), root), [])],
                [],
              );
            }
          }
        )
        |> List.unzip;
      /* The old path and selection may no longer make sense. */
      let whole = List.concat(slices);
      let old_pins =
        try({
          let (old, _, _, _) = context();
          old.refractors.manuals;
        }) {
        /* Even an undecodable context leaves the recovered pins usable. */
        | _ => []
        };
      let ids = Hash_set.of_list((module Id.Key), Segment.IDs.all(whole));
      Zipper.update_manuals(
        _ =>
          List.filter(old_pins @ List.concat(pins), ~f=((id, _)) =>
            Hash_set.mem(ids, id)
          ),
        Zipper.unzip(~direction=Left, whole),
      );
    };
    (Option.value_or_thunk(backup, ~default=partial), None);
  };
};
