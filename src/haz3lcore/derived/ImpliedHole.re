open Util;
open OptUtil.Syntax;

/* Inspector-only information for the hole Tab would insert first. Resolve
   its owner/child slot in the completion that was actually typechecked;
   neither mint new IDs nor typecheck a speculative program here. */
let at_caret =
    (~statics: CachedStatics.t, z: Zipper.t): option(Language.Info.t) =>
  if (!Zipper.equal_caret(z.caret, Outer) || !Selection.is_empty(z.selection)) {
    None;
  } else {
    let source_statics = PageStatics.of_cache(statics);
    let* snapshot =
      PageStatics.optional(PageStatics.completion(source_statics));
    let source = MakeTerm.semantic_source(z);
    /* Include IDs: Segment.equal deliberately ignores tile identity. */
    if (!Poly.equal(source, snapshot.source)) {
      None; /* Includes annotation/context edits during the statics debounce. */
    } else {
      let* chip = CompletionQuery.chip_at_caret(~seg=source, z);
      switch (chip.delimiters) {
      | [
          {
            leading_hole: true,
            typed_len: None,
            of_shard: Some((id, shard)),
            _,
          },
          ..._,
        ]
          when shard > 0 =>
        let* (_, _, piece) = Segment.find_ctx(snapshot.completed, id);
        switch (piece) {
        | Tile(t) =>
          let* child =
            List.nth(t.children, Tile.child_index_before(t, shard));
          switch (
            List.find(~f=p => !Piece.is_secondary(p), List.rev(child))
          ) {
          | Some(p) =>
            let* info =
              PageStatics.optional(
                PageStatics.lookup(Piece.id(p), source_statics),
              );
            switch (info) {
            | InfoExp({ user_term: { term: EmptyHole, _ }, _ })
            | InfoPat({ user_term: { term: EmptyHole, _ }, _ }) =>
              Some(info)
            | InfoDrv(_)
            | InfoExp(_)
            | InfoPat(_)
            | InfoTyp(_)
            | InfoTPat(_)
            | InfoMod(_)
            | InfoSig(_)
            | InfoMPat(_)
            | InfoLabel(_)
            | InfoHyp(_)
            | Secondary(_) => None
            };
          | _ => None
          };
        | _ => None
        };
      | _ => None
      };
    };
  };
