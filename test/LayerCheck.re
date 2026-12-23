open Haz3lcore;
open Language;
open Poly;

/* The law of the per-item stack: after every step of an editing session,
   what each layer keeps incrementally equals what it computes from
   nothing. One comparison per layer, so that a failure names it. What a
   layer's design leaves open between two runs is said at its comparison */

type layer =
  /* sparse regrouting against the global pass */
  | Normalize
  /* the canonical completion semantics reads */
  | Completion
  /* the term semantics reads */
  | Term
  /* MakeTerm's record, which the editor's syntax reads */
  | Record
  | Layout
  | View
  /* the statics, by what differs */
  | Types
  | Marks
  | Warnings
  | Context
  | Elaboration
  | Probes
  /* an info missing, or placed elsewhere in the program */
  | Infos;

let name =
  fun
  | Normalize => "normalize"
  | Completion => "completion"
  | Term => "term"
  | Record => "record"
  | Layout => "layout"
  | View => "view"
  | Types => "types"
  | Marks => "marks"
  | Warnings => "warnings"
  | Context => "context"
  | Elaboration => "elaboration"
  | Probes => "probes"
  | Infos => "infos";

type diff = (layer, string);

let layer_of = (part: ReadInfo.part): layer =>
  switch (part) {
  | Types => Types
  | Marks => Marks
  | Warnings => Warnings
  | Context => Context
  | Elaboration => Elaboration
  | Probes => Probes
  | Infos => Infos
  };

let is_statics =
  fun
  | Types
  | Marks
  | Warnings
  | Context
  | Elaboration
  | Probes
  | Infos => true
  | Normalize
  | Completion
  | Term
  | Record
  | Layout
  | View => false;

let show = (ds: list(diff)): string =>
  String.concat(
    ~sep="\n",
    List.map(~f=((l, s)) => "  [" ++ name(l) ++ "] " ++ s, ds),
  );

let layers = (ds: list(diff)): list(layer) =>
  List.dedup_and_sort(~compare=Poly.compare, List.map(~f=fst, ds));

/* ---- statics ---- */

/* not a recursive alias's binder, fresh each analysis (Typ.fast_equal) */
let same_type = ReadInfo.same_type;
let entry_equal = (a: Ctx.entry, b: Ctx.entry): bool =>
  switch (a, b) {
  | (VarEntry(a), VarEntry(b))
  | (ConstructorEntry(a), ConstructorEntry(b)) =>
    TyVar.equal(a.name, b.name)
    && Id.equal(a.id, b.id)
    && same_type(a.typ, b.typ)
    && Option.equal(same_type, a.stands_for, b.stands_for)
  | (TVarEntry(a), TVarEntry(b)) =>
    TyVar.equal(a.name, b.name)
    && Id.equal(a.id, b.id)
    && TypKind.equal(a.typ_kind, b.typ_kind)
    && (
      switch (a.kind, b.kind) {
      | (Singleton(a), Singleton(b)) => same_type(a, b)
      | (Abstract, Abstract) => true
      | (Singleton(_), Abstract)
      | (Abstract, Singleton(_)) => false
      }
    )
  | (LivelitEntry(a), LivelitEntry(b)) => a.name == b.name
  | (VarEntry(_) | ConstructorEntry(_) | TVarEntry(_) | LivelitEntry(_), _) =>
    false
  };

/* the entries of two ctxs, newest first, down to the tail they share */
let rec ctx_differs =
        (a: list(Ctx.entry), b: list(Ctx.entry)): option(string) =>
  phys_equal(a, b)
    ? None
    : (
      switch (a, b) {
      | ([], []) => None
      | ([x, ...a], [y, ...b]) =>
        entry_equal(x, y)
          ? ctx_differs(a, b)
          : Some(
              DefStatics.entry_name(x)
              ++ " / "
              ++ DefStatics.entry_name(y)
              ++ (
                switch (x, y) {
                | (VarEntry(x), VarEntry(y)) =>
                  " : "
                  ++ Typ.pretty_print(x.typ)
                  ++ " / "
                  ++ Typ.pretty_print(y.typ)
                | (
                    VarEntry(_) | ConstructorEntry(_) | TVarEntry(_) |
                    LivelitEntry(_),
                    _,
                  ) => ""
                }
              ),
            )
      | ([x, ..._], [])
      | ([], [x, ..._]) =>
        Some("only one has " ++ DefStatics.entry_name(x))
      }
    );

/* the ids of [term]'s own nodes. Lowering mints others each run, which
   two runs share only in number */
let own_ids = (term: Exp.t): Stdlib.Hashtbl.t(Id.t, unit) => {
  let own = Stdlib.Hashtbl.create(256);
  let grab = (cont, x) => {
    List.iter(
      ~f=id => Stdlib.Hashtbl.replace(own, id, ()),
      IdTagged.ids(x),
    );
    cont(x);
  };
  ignore(
    Exp.map_term(
      ~f_exp=grab,
      ~f_pat=grab,
      ~f_typ=grab,
      ~f_tpat=grab,
      ~f_rul=grab,
      ~f_mod=grab,
      ~f_sig=grab,
      ~f_mpat=grab,
      term,
    ),
  );
  /* a Mod root's wrapper has no tile; any other root is a tile's */
  switch (term.term) {
  | Module(_) => Stdlib.Hashtbl.remove(own, Exp.rep_id(term))
  | _ => ()
  };
  own;
};

/* at most this many reported per layer: one stale item differs at each of
   its nodes */
let per_layer = 3;

type statics = {
  diffs: list(diff),
  /* every info that differs, and the whole program's infos */
  at: list((layer, Id.t)),
  whole: Statics.Map.t,
};

/* [t] against whole-program statics of its term. Design leaves open: ids
   minted by each run (compared in number); and the ctx of an item reused
   below a change it doesn't read, which the inspector brings up to date
   where it reads one (DefStatics.refresh): so ctxs are compared after a
   refresh of every such item. What else is left out of an info's comparison
   is said at ReadInfo */
let statics_of = (~settings: CoreSettings.t, t: DefStatics.t): statics => {
  let out = ref([]);
  let ids_out = ref([]);
  let counts = Stdlib.Hashtbl.create(8);
  let note = (layer, s) => {
    let n = Option.value(~default=0, Stdlib.Hashtbl.find_opt(counts, layer));
    Stdlib.Hashtbl.replace(counts, layer, n + 1);
    if (n < per_layer) {
      out := [(layer, s), ...out^];
    };
  };
  let analyzed = DefStatics.last_analyzed^;
  let rec has_stale = (it: DefStatics.item) =>
    DefStatics.ctx_stale(it) || List.exists(~f=has_stale, it.d_members);
  let fresh =
    List.exists(~f=has_stale, t.items)
      ? DefStatics.calc(
          ~settings,
          ~prev=t,
          ~probe_ids=t.probe_ids,
          ~refresh=has_stale,
          t.term,
        )
      : t;
  DefStatics.last_analyzed := analyzed;
  let (mono, elab) =
    Statics.mk_unmemoized(
      ~probe_ids=t.probe_ids,
      settings,
      DefStatics.ctx0,
      t.term,
    );
  let own = own_ids(t.term);
  let ids = (layer, what, want, got) => {
    let mine = List.filter(~f=id => Stdlib.Hashtbl.mem(own, id));
    let minted = xs => List.length(xs) - List.length(mine(xs));
    let (want, got) = (
      DefStaticsCheck.sorted(want),
      DefStaticsCheck.sorted(got),
    );
    let only = (xs, ys) =>
      List.filter(~f=x => !List.mem(ys, x, ~equal=Id.equal), xs)
      |> List.map(~f=id =>
           switch (Id.Map.find(mono, id)) {
           | Some(i) => Cls.show(Info.cls_of(i))
           | None => Id.str8(id)
           }
         )
      |> String.concat(~sep=", ");
    if (mine(want) != mine(got)) {
      note(
        layer,
        what
        ++ " missing ["
        ++ only(mine(want), mine(got))
        ++ "] extra ["
        ++ only(mine(got), mine(want))
        ++ "]",
      );
    };
    if (minted(want) != minted(got)) {
      note(layer, what ++ " differ on minted ids");
    };
  };
  ids(
    Marks,
    "errors:",
    Statics.Map.error_ids(mono),
    DefStatics.all_error_ids(t),
  );
  ids(
    Warnings,
    "warnings:",
    Statics.Map.warning_ids(mono),
    DefStatics.all_warning_ids(t),
  );
  switch (DefStatics.whole_elab(t)) {
  | None => note(Elaboration, "no elaboration of the program")
  | Some(e) =>
    if (!ReadInfo.same_elab(elab, e)) {
      note(Elaboration, "the program's elaboration");
    }
  };
  Id.Map.iteri(mono, ~f=(~key as id, ~data as want) =>
    if (Stdlib.Hashtbl.mem(own, id)) {
      let at = (layer, what) => {
        ids_out := [(layer, id), ...ids_out^];
        note(layer, what ++ " at " ++ Cls.show(Info.cls_of(want)));
      };
      switch (Id.Map.find(t.merged, id)) {
      | None => at(Infos, "no info")
      | Some(got) =>
        List.iter(
          ReadInfo.differs(
            ~own=Stdlib.Hashtbl.mem(own),
            ~want_map=mono,
            want,
            ~got_map=t.merged,
            got,
          ),
          ~f=((part, what)) =>
          at(layer_of(part), what)
        );
        Option.iter(DefStaticsCheck.shown_differs(want, got), ~f=at(Types));
        Option.iter(
          DefStaticsCheck.place_differs(
            ~own,
            ~a_map=mono,
            want,
            ~b_map=t.merged,
            got,
          ),
          ~f=at(Infos),
        );
        switch (Id.Map.find(fresh.merged, id)) {
        | Some(f) =>
          Option.iter(
            ctx_differs(
              Ctx.entries(Info.ctx_of(want)),
              Ctx.entries(Info.ctx_of(f)),
            ),
            ~f=d =>
            at(Context, "ctx " ++ d)
          )
        | None => ()
        };
      };
    }
  );
  {
    diffs: List.rev(out^),
    at: ids_out^,
    whole: mono,
  };
};
let statics = (~settings, t: DefStatics.t): list(diff) =>
  statics_of(~settings, t).diffs;

/* ---- the syntax layers ---- */

/* [f]'s failed checks as differences of [layer] */
let caught = (layer, f: unit => unit): list(diff) =>
  switch (f()) {
  | () => []
  | exception (Stack_overflow as e) => raise(e)
  | exception e => [(layer, Exn.to_string(e))]
  };

let rec without_space = (seg: Segment.t): Segment.t =>
  List.filter_map(
    seg,
    ~f=
      fun
      | Piece.Secondary(_) => None
      | Tile(t) =>
        Some(
          Piece.Tile({
            ...t,
            children: List.map(~f=without_space, t.children),
          }),
        )
      | (Grout(_) | Projector(_)) as p => Some(p),
  );

/* the completion kept per item against the whole segment's. Design leaves
   open: the ids of the grout each run mints. Not compared: on which side of
   a space or line break a restored word goes, which can differ, and which
   the term doesn't show */
let completion = (~root: Sort.t, source: Segment.t): list(diff) => {
  let items = CanonicalCompletion.complete_items(~sort=root, source);
  let whole = CanonicalCompletion.complete_segment_deep(~sort=root, source);
  let text = Printer.of_segment(~holes="?", ~concave_holes="~");
  (
    Segment.equiv_mod_grout(
      without_space(whole.completed_seg),
      without_space(items.completed_seg),
    )
      ? []
      : [
        (
          Completion,
          (
            Segment.equiv_mod_grout(
              ~mold_sorts=false,
              without_space(whole.completed_seg),
              without_space(items.completed_seg),
            )
              ? "sorts only, " : ""
          )
          ++ "whole:\n"
          ++ text(whole.completed_seg)
          ++ "\nper item:\n"
          ++ text(items.completed_seg),
        ),
      ]
  )
  @ (
    Test_CompletionItems.records_sorted(whole.shard_records)
    == Test_CompletionItems.records_sorted(items.shard_records)
      ? [] : [(Completion, "shard records")]
  );
};

/* for a report: a program's spine, anything else by its class */
let show_term = (e: Exp.t): string => {
  let rec go = (e: Exp.t) =>
    switch (e.term) {
    | Module(ms) =>
      "{" ++ String.concat(~sep="; ", List.map(~f=item, ms)) ++ "}"
    | ModuleExp(_, d, b) => "module = " ++ go(d) ++ " in " ++ go(b)
    | Let(_, d, b) => "let = " ++ go(d) ++ " in " ++ go(b)
    | TyAlias(_, _, b) => "type in " ++ go(b)
    | _ => Cls.show(Cls.Exp(Exp.cls_of_term(e.term)))
    }
  and item = (m: Mod.t) =>
    switch (m.term) {
    | ModLet(_, d) => "let = " ++ go(d)
    | ModuleMod(_, d) => "module = " ++ go(d)
    | ModType(_) => "type"
    | ModExp(e) => go(e)
    /* only evaluation makes these two */
    | ModRenamed(_)
    | ModVal(_)
    | Invalid(_)
    | EmptyHole
    | MultiHole(_) => Cls.show(Cls.Mod(Mod.cls_of_term(m.term)))
    };
  go(e);
};

/* the term semantics read, from the parses kept per item, against the
   completed program parsed whole */
let term =
    (~root: Sort.t, ~source: Segment.t, ~completed: Segment.t, got: Exp.t)
    : list(diff) => {
  let (again, masks) = MakeTerm.semantic_segment(~root, source);
  let exact = want =>
    /* the editor's own completion, if its memo still holds it: the same
       pieces, so equal ids and all. Completed again, the grout it mints
       has other ids */
    Segment.ptr_eq(again, completed)
      ? compare(got, want) == 0 : Exp.fast_equal(got, want);
  switch (
    if (Sort.equal(root, Sort.Mod)) {
      if (Id.Map.is_empty(masks)) {
        let want = MakeTerm.go_mod_root(again).term;
        (want, exact(want));
      } else {
        /* completed whole too, with grout of its own */
        let want =
          MakeTerm.from_zip_for_sem(~root, Zipper.unzip(source)).term;
        (want, Exp.fast_equal(got, want));
      };
    } else {
      let want = MakeTerm.go_impl(~masks, again).term;
      (want, exact(want));
    }
  ) {
  /* two operands side by side, as in [record] */
  | exception Skel.Nonconvex_segment => []
  | (_, true) => []
  | (want, false) => [
      (
        Term,
        Exp.fast_equal(got, want)
          ? "ids or annotations: " ++ show_term(want)
          : "whole: " ++ show_term(want) ++ " kept: " ++ show_term(got),
      ),
    ]
  };
};

let any_name = (t: Any.t): string =>
  switch (t) {
  | Exp(e) => Cls.show(Exp(Exp.cls_of_term(e.term)))
  | Pat(p) => Cls.show(Pat(Pat.cls_of_term(p.term)))
  | Typ(t) => Cls.show(Typ(Typ.cls_of_term(t.term)))
  | Mod(m) => Cls.show(Mod(Mod.cls_of_term(m.term)))
  | TPat(_) => "type pattern"
  | Rul(_) => "rules"
  | Drv(_) => "derivation"
  | Sig(_) => "signature item"
  | MPat(_) => "module pattern"
  | Any(_) => "nothing"
  };

let map_differs = (~show=(_, _) => "", what, same, a, b): list(diff) => {
  let bad =
    Id.Map.merge(a, b, ~f=(~key as _, d) =>
      switch (d) {
      | `Both(a, b) => same(a, b) ? None : Some("differs" ++ show(a, b))
      | `Left(a) => Some("only whole" ++ show(a, a))
      | `Right(_) => Some("only kept")
      }
    )
    |> Id.Map.to_alist;
  switch (bad) {
  | [] => []
  | [(id, why), ..._] => [
      (
        Record,
        what
        ++ ": "
        ++ string_of_int(List.length(bad))
        ++ " ids, e.g. "
        ++ Id.str8(id)
        ++ " "
        ++ why,
      ),
    ]
  };
};

/* whether the editor's division ends an unfinished member at its member
   line somewhere in [seg], where a whole parse reads on (ItemSpans.ends) */
let is_cut = (~root: Sort.t, seg: Segment.t): bool => {
  let rec go = (lv: ItemSpans.level) =>
    lv.cut
    || List.exists(List.init(Array.length(lv.spans), ~f=Fn.id), ~f=k =>
         switch (ItemSpans.children(lv, k)) {
         | Some(below) => go(below)
         | None => false
         }
       );
  go(ItemSpans.top(~ends=Read, ~root, seg));
};

/* The known bugs of the unfinished states' completion and parse, by the shape
   of the program that has them. Test_PerItemLaw has the smallest example of
   each */
type shape =
  | Not_prefix
  | No_equals
  | Swallowed
  | Edge_grout
  | Signature_item
  | Grout_in_chain
  | Unfinished_quote
  | Unclosed
  | Unfinished_use
  | Without_in;

let show_shape =
  fun
  | Not_prefix => "a form lacks its opening word, or its `=`: what follows is completed or read otherwise"
  | No_equals => "a member or a binding lacks its `=` and definition: what comes after it is read in its slot"
  | Swallowed => "a `;` in the slot of an unfinished member"
  | Edge_grout => "a grout at the edge of a form's slot, which completion of the item keeps"
  | Signature_item => "an unfinished item of a signature isn't completed"
  | Grout_in_chain => "#2937 1: a member that is a `... in` chain takes the member after it when their `;` is missing"
  | Unfinished_quote => "a derivation quote without its `end`: which shards its term says were typed"
  | Unclosed => "a bracket without its closer around a member: a `;` that completion adds further down is a sequence's, not the module's"
  | Unfinished_use => "a `use` without its `in` as a member: grout further down goes elsewhere"
  | Without_in => "a `let ... in` as a member, all but its `in` there: the `;` after it is the member's or a sequence's";

let shapes = (~root: Sort.t, seg: Segment.t): list(shape) => {
  let found = ref([]);
  let add = x => found := [x, ...found^];
  let concave = (p: Piece.t) =>
    switch (p) {
    | Grout({ shape: Concave, _ }) => true
    | Grout({ shape: Convex, _ })
    | Tile(_)
    | Secondary(_)
    | Projector(_) => false
    };
  let is_in = (p: Piece.t) =>
    switch (p) {
    | Tile(t) =>
      Option.equal(String.equal, List.last(Tile.label(t)), Some("in"))
    | Grout(_)
    | Secondary(_)
    | Projector(_) => false
    };
  let rec go = (~within, seg: Segment.t) => {
    let solid = List.filter(~f=p => !Piece.is_secondary(p), seg);
    let members =
      Sort.equal(root, Mod)
      && within == None
      || Option.equal(String.equal, within, Some("{"));
    if (within != None
        && List.exists(
             ~f=concave,
             Option.to_list(List.hd(solid))
             @ Option.to_list(List.last(solid)),
           )) {
      add(Edge_grout);
    };
    if (members && List.exists(~f=concave, seg) && List.exists(~f=is_in, seg)) {
      add(Grout_in_chain);
    };
    let bare =
      List.filter(
        seg,
        ~f=
          fun
          | Piece.Grout(_)
          | Secondary(_) => false
          | Tile(_)
          | Projector(_) => true,
      );
    let binds = (t: Tile.t) =>
      List.exists(["type", "let", "module"], ~f=w =>
        Option.equal(String.equal, List.hd(Tile.label(t)), Some(w))
      );
    let sig_item = (p: Piece.t) =>
      switch (p) {
      | Tile(t) => Sort.equal(t.sort, Sig) && binds(t)
      | Grout(_)
      | Secondary(_)
      | Projector(_) => false
      };
    if (List.exists(
          fst(List.zip_with_remainder(bare, List.drop(bare, 1))),
          ~f=((a, b)) =>
          sig_item(a) && sig_item(b)
        )) {
      add(Signature_item);
    };
    if (List.exists(
          bare,
          ~f=
            fun
            | Piece.Tile(t) =>
              t.shards == [0]
              && Option.equal(
                   String.equal,
                   List.hd(Tile.label(t)),
                   Some("of_prop"),
                 )
            | Grout(_)
            | Secondary(_)
            | Projector(_) => false,
        )) {
      add(Unfinished_quote);
    };
    if (List.exists(
          bare,
          ~f=
            fun
            | Piece.Tile(t) => binds(t) && t.shards == [0]
            | Grout(_)
            | Secondary(_)
            | Projector(_) => false,
        )) {
      add(No_equals);
    };
    if (List.exists(
          bare,
          ~f=
            fun
            | Piece.Tile(t) =>
              t.shards == [0]
              && Option.equal(
                   String.equal,
                   List.hd(Tile.label(t)),
                   Some("use"),
                 )
            | Grout(_)
            | Secondary(_)
            | Projector(_) => false,
        )) {
      add(Unfinished_use);
    };
    if (members
        && List.exists(
             bare,
             ~f=
               fun
               | Piece.Tile(t) =>
                 t.shards == [0]
                 && List.mem(
                      ["(", "[", "{"],
                      Option.value(List.hd(Tile.label(t)), ~default=""),
                      ~equal=String.equal,
                    )
               | Grout(_)
               | Secondary(_)
               | Projector(_) => false,
           )) {
      add(Unclosed);
    };
    if (members
        && List.exists(
             bare,
             ~f=
               fun
               | Piece.Tile(t) =>
                 is_in(Tile(t)) && binds(t) && t.shards == [0, 1]
               | Grout(_)
               | Secondary(_)
               | Projector(_) => false,
           )) {
      add(Without_in);
    };
    if (List.exists(["type", "let", "module"], ~f=w =>
          Option.equal(String.equal, within, Some(w))
        )
        && List.exists(~f=Piece.is_semi, seg)) {
      add(Swallowed);
    };
    List.iter(
      seg,
      ~f=
        fun
        | Piece.Tile(t) => {
            if (List.existsi(t.shards, ~f=(i, k) => i != k)) {
              add(Not_prefix);
            };
            let is_sig = Sort.equal(t.sort, Sig);
            if (is_sig && !Tile.is_complete(t)) {
              add(Signature_item);
            };
            List.iter(~f=go(~within=List.hd(Tile.label(t))), t.children);
          }
        | Secondary(_)
        | Grout(_)
        | Projector(_) => (),
    );
  };
  go(~within=None, seg);
  List.dedup_and_sort(~compare=Poly.compare, found^);
};

/* MakeTerm's record in the editor's syntax against the segment parsed
   whole. Design leaves open: the terms at a Mod root's top-level
   separators (Test_ModRoot.check_parity); and where the division cuts an
   unfinished member (is_cut), which a whole parse reads otherwise: there
   the record is one from an empty cache's, and its modules hold only
   items that have a piece */
let record = (~root: Sort.t, s: CachedSyntax.t): list(diff) => {
  let seg = s.segment;
  let same = (x, y) => compare(x, y) == 0;
  /* an unfinished derivation's holes get ids of their own in each parse */
  let same_term = (x: Any.t, y: Any.t) =>
    same(x, y)
    || same(Any.ids(x), Any.ids(y))
    && Any.fast_equal_with_annotations(x, y);
  let compare_to = (~skip=_ => false, r: MakeTerm.t) => {
    let kept = m => Id.Map.filteri(m, ~f=(~key, ~data as _) => !skip(key));
    let adopted = ref(false);
    let f_exp = (cont, e: Exp.t) => {
      switch (e.term) {
      | Module(_) when List.length(IdTagged.ids(e)) > 1 => adopted := true
      | _ => ()
      };
      cont(e);
    };
    ignore(Exp.map_term(~f_exp, r.term));
    let name = what => adopted^ ? "one broken member, " ++ what : what;
    map_differs(
      ~show=
        (a, b) => {
          let one = (t: Any.t) =>
            any_name(t)
            ++ " "
            ++ String.concat(~sep=",", List.map(~f=Id.str8, Any.ids(t)));
          ": " ++ one(a) ++ " / " ++ one(b);
        },
      name("terms"),
      same_term,
      kept(r.terms),
      kept(s.terms),
    )
    @ map_differs(
        ~show=
          (a: TermData.data, b: TermData.data) =>
            ": "
            ++ String.concat(
                 ~sep=",",
                 (same(a.sort, b.sort) ? [] : ["sort"])
                 @ (same(a.root_piece, b.root_piece) ? [] : ["root_piece"])
                 @ (same(a.skel, b.skel) ? [] : ["skel"])
                 @ (same(a.base_seg, b.base_seg) ? [] : ["base_seg"]),
               ),
        name("term_data"),
        same,
        r.term_data,
        s.term_data,
      )
    @ map_differs("projectors", same, r.projectors, s.projectors)
    @ (
      same(r.projector_list, s.projector_list)
        ? [] : [(Record, "projector_list")]
    );
  };
  let mod_root = Sort.equal(root, Sort.Mod);
  if (!is_cut(~root, seg)) {
    let seps = mod_root ? Test_ModRoot.sep_ids(seg) : [];
    switch (mod_root ? MakeTerm.go_mod_root(seg) : MakeTerm.go(seg)) {
    /* the editor left two operands side by side, which no parse without a
       cache reads: nothing to compare with */
    | exception Skel.Nonconvex_segment => []
    | whole =>
      compare_to(~skip=id => List.mem(seps, id, ~equal=Id.equal), whole)
    };
  } else {
    switch (
      MakeTerm.Incr.go_incr(
        ~ends=Read,
        ~root,
        ~cache=MakeTerm.Incr.mk_cache(),
        seg,
      )
    ) {
    | exception Skel.Nonconvex_segment => []
    | cold =>
      let own = Stdlib.Hashtbl.create(64);
      List.iter(
        ~f=id => Stdlib.Hashtbl.replace(own, id, ()),
        Segment.ids(seg),
      );
      let invented = ref([]);
      let f_mod = (cont, m: Mod.t) => {
        if (!List.exists(IdTagged.ids(m), ~f=Stdlib.Hashtbl.mem(own))) {
          invented :=
            [Cls.show(Mod(Mod.cls_of_term(m.term))), ...invented^];
        };
        cont(m);
      };
      ignore(Exp.map_term(~f_mod, cold.term));
      List.map(
        ~f=((l, d)) => (l, "from an empty cache, " ++ d),
        compare_to(cold),
      )
      @ List.map(
          ~f=cls => (Record, "an item no piece stands for: " ++ cls),
          invented^,
        );
    };
  };
};

/* the chunked layout and view against the whole ones, as
   Test_MeasuredChunks and Test_ChunkViews compare them */
/* the editor left two copies of one shard, which both layouts hold, in no
   particular order: nothing to compare */
let copied_shard = (seg: Segment.t): bool => {
  let seen = Stdlib.Hashtbl.create(64);
  let rec go = seg =>
    List.exists(seg, ~f=(p: Piece.t) =>
      switch (p) {
      | Tile(t) =>
        List.exists(
          t.shards,
          ~f=i => {
            let again = Stdlib.Hashtbl.mem(seen, (t.id, i));
            Stdlib.Hashtbl.replace(seen, (t.id, i), ());
            again;
          },
        )
        || List.exists(t.children, ~f=go)
      | Grout(_)
      | Secondary(_)
      | Projector(_) => false
      }
    );
  go(seg);
};

let layout = (s: CachedSyntax.t): list(diff) =>
  copied_shard(s.segment)
    ? []
    : caught(Layout, () =>
        Test_MeasuredChunks.agree(
          "layout",
          s.segment,
          Measured.of_segment(s.segment, s.shape_map, s.refractor_rows),
          s.measured,
        )
      );

let view = (~buffer_ids, ~info_map, s: CachedSyntax.t): list(diff) =>
  caught(
    View,
    () => {
      module CV = Test_ChunkViews;
      let refine_sort = (id, sort) =>
        Info.refine_sort_from_mold(~info_map, ~id, sort);
      let (shape_map, refractor_rows, term_data) = (
        s.shape_map,
        s.refractor_rows,
        s.term_data,
      );
      CV.check_html(
        "view",
        s.measured,
        Web.Code.view(
          ~measured=Measured.of_segment(s.segment, shape_map, refractor_rows),
          ~settings=CV.settings,
          ~shape_map,
          ~refractor_rows,
          ~font_metrics=CV.font_metrics,
          ~term_data,
          ~refine_sort,
          ~buffer_ids,
          s.segment,
        ),
        Web.Code.view_chunked(
          ~measured=s.measured,
          ~settings=CV.settings,
          ~shape_map,
          ~refractor_rows,
          ~font_metrics=CV.font_metrics,
          ~term_data,
          ~refine_sort,
          ~statics_ident=Stdlib.Obj.repr(info_map),
          ~buffer_ids,
        ),
      );
    },
  );
