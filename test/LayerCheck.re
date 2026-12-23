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
  | Infos
  /* the evaluation request composed from pieces, and its result */
  | Request
  /* the request's program, but for a type written as an alias */
  | Request_types
  | Result;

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
  | Infos => "infos"
  | Request => "request"
  | Request_types => "request types"
  | Result => "result";

type diff = (layer, string);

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
  | View
  | Request
  | Request_types
  | Result => false;

let show = (ds: list(diff)): string =>
  String.concat(
    ~sep="\n",
    List.map(~f=((l, s)) => "  [" ++ name(l) ++ "] " ++ s, ds),
  );

let layers = (ds: list(diff)): list(layer) =>
  List.dedup_and_sort(~compare=Poly.compare, List.map(~f=fst, ds));

/* ---- statics ---- */

/* a mark with the types and names it reports, which the inspector shows.
   Types print by name: two runs may bind a recursive type afresh */
let mark = (m: Mark.t): string => {
  let ty = Typ.pretty_print;
  let names = String.concat(~sep=",");
  let detail =
    switch (m) {
    | ExpectationMismatch({ ana, syn }) => ty(ana) ++ " / " ++ ty(syn)
    | InvalidUseMode({ bad_typ, inner_typ }) =>
      ty(bad_typ) ++ " / " ++ ty(inner_typ)
    | ModuleTypeMemberMismatch({ name, expected, actual }) =>
      name ++ " " ++ ty(expected) ++ " / " ++ ty(actual)
    | TypWantModule({ name, typ }) => name ++ " " ++ ty(typ)
    | BadTrivAp(t)
    | BadLivelitModel(t)
    | TypWantProduct(t) => ty(t)
    | IsLivelitName({ name, exp_t }) => name ++ " " ++ ty(exp_t)
    | Free(x)
    | ModuleMemberIsType(x)
    | TypFreeTypeVariable(x)
    | BadOperator(x)
    | BadToken(x) => x
    | ModuleMissingMembers(xs)
    | ModuleExtraMembers(xs) => names(xs)
    | LabelNotFound(l, ls)
    | InvalidLabel(l, ls) => names([l, ...ls])
    | UnexpectedLabelSort(l) => l
    | BadTheorem(t)
    | TypWantConstructorFoundType(t)
    | DuplicateVar(_, t)
    | DuplicateLabel(_, t)
    | TypDuplicateLabels(_, t) => ty(t)
    | TypFreePathRoot(x)
    | FreeConstructor(x)
    | CtrPatMissingArg(x)
    | TypDuplicateConstructor(x)
    | TPatShadowsType(x, _) => x
    /* shown by its kind alone, or a report of syntax the item holds */
    | BuiltinError(_)
    | IsBadPartialAp(_)
    | InexhaustiveMatch(_)
    | DotOperatorRequiresTuple
    | TupleExtensionRequiresTuples
    | ModuleMemberNotFound(_)
    | SigDuplicateMember(_)
    | SigLetNotAName
    | BadLabel(_)
    | ExplicitNonlabel
    | TPatNotAVar(_)
    | TypWantTypeFoundAp
    | TypWantLabel
    | ModuleTypeMemberNotFound(_)
    | TypWantConstructorFoundAp
    | TypParseFailure
    | TupleLabelError(_)
    | IsDeferral(_)
    | CompareFun(_)
    | NoMeet(_)
    | Redundant
    | ExpectedConstructor
    | IsMulti => ""
    };
  Mark.Variants.to_name(m) ++ (detail == "" ? "" : "(" ++ detail ++ ")");
};

let marks = (i: Info.t): list(string) =>
  switch (i) {
  /* a derivation's errors are its status, not marks */
  | InfoDrv(d) => [DrvInfo.is_error(d) ? "derivation error" : "none"]
  | InfoExp(_)
  | InfoPat(_)
  | InfoTyp(_)
  | InfoTPat(_)
  | InfoMod(_)
  | InfoSig(_)
  | InfoMPat(_)
  | Secondary(_) =>
    Info.marks_of(i)
    |> List.sort(~compare=Mark.compare)
    |> List.map(~f=mark)
  };

/* Typ.fast_equal and the same names: it takes the name of a signature's
   type member for a binder's, so `{ type T = Int }` for `{ type U = Int }`.
   Printed only where the ids of a recursive type's binder may differ */
let same_type = (a: Typ.t, b: Typ.t): bool =>
  phys_equal(a, b)
  || Typ.equal(a, b)
  || Typ.fast_equal(a, b)
  && String.equal(Typ.pretty_print(a), Typ.pretty_print(b));

let types = (~same=same_type, a: Info.t, b: Info.t): option(string) => {
  let first =
    List.find_map(~f=((what, x, y)) =>
      same(x, y)
        ? None
        : Some(
            what
            ++ " "
            ++ Typ.pretty_print(x)
            ++ " / "
            ++ Typ.pretty_print(y),
          )
    );
  switch (a, b) {
  | (InfoExp(a), InfoExp(b)) =>
    first([
      ("type", a.syn_ty, b.syn_ty),
      ("elaborated type", a.elab_syn_ty, b.elab_syn_ty),
      ("expected type", a.ana, b.ana),
    ])
  | (InfoPat(a), InfoPat(b)) =>
    first([
      ("pattern type", a.ty, b.ty),
      ("pattern elaborated type", a.elab_syn_ty, b.elab_syn_ty),
      ("pattern expected type", a.ana, b.ana),
    ])
  | (InfoTyp(a), InfoTyp(b)) => first([("written type", a.ty, b.ty)])
  /* of two sorts, reported as that, or of a sort that has no type */
  | (
      InfoExp(_) | InfoPat(_) | InfoTyp(_) | InfoTPat(_) | InfoMod(_) |
      InfoSig(_) |
      InfoMPat(_) |
      InfoDrv(_) |
      Secondary(_),
      _,
    ) =>
    None
  };
};

/* not a recursive alias's binder, fresh each analysis (Typ.fast_equal) */
let entry_equal = (a: Ctx.entry, b: Ctx.entry): bool =>
  switch (a, b) {
  | (VarEntry(a), VarEntry(b))
  | (ConstructorEntry(a), ConstructorEntry(b)) =>
    TyVar.equal(a.name, b.name)
    && Id.equal(a.id, b.id)
    && same_type(a.typ, b.typ)
  | (TVarEntry(a), TVarEntry(b)) =>
    TyVar.equal(a.name, b.name)
    && Id.equal(a.id, b.id)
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

/* Not compared: how the hole of an unknown type name is spelled. An item
   whose type reaches one through another item isn't analyzed again when the
   name changes to another unknown one (Typ.fast_equal takes the holes for
   equal), so its elaboration spells the old */
let same_elab: (Exp.t, Exp.t) => bool = {
  let up_to_holes =
    Equality.(
      equality({
        ...syntactic_settings,
        ignore_parens: true,
        ignore_projectors: true,
        ignore_unknown_provenance: true,
      })
    ).
      exp;
  (a, b) => Exp.fast_equal(a, b) || up_to_holes(a, b);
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
   refresh of every such item. Not compared: which words of an unfinished
   item were typed, which its elaboration here doesn't record though the
   whole program's does. Only a comparison of two elaborations reads it */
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
    if (!same_elab(elab, e)) {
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
        let show = (what, xs, ys) =>
          what
          ++ " ["
          ++ String.concat(~sep=" ", xs)
          ++ "] / ["
          ++ String.concat(~sep=" ", ys)
          ++ "]";
        Option.iter(types(want, got), ~f=at(Types));
        let (ma, mb) = (marks(want), marks(got));
        if (ma != mb) {
          at(Marks, show("marks", ma, mb));
        };
        let warnings = i =>
          List.map(~f=Warning.show_list_item, Info.warnings_of(i));
        if (warnings(want) != warnings(got)) {
          at(Warnings, show("warnings", warnings(want), warnings(got)));
        };
        /* what the evaluator reads: elaboration, free names, witnesses */
        switch (want, got) {
        | (InfoExp(a), InfoExp(b)) =>
          if (!same_elab(a.elab_term, b.elab_term)) {
            at(Elaboration, "elaboration");
          };
          /* more targets than the whole program's only evaluate more again:
             a probe in a signature counts for the items above it here */
          if (!
                SubexpProbeTargets.equal(
                  SubexpProbeTargets.union(a.probe_targets, b.probe_targets),
                  b.probe_targets,
                )) {
            at(Probes, "probe targets missing");
          };
          if (a.cls != b.cls) {
            at(Infos, "class");
          };
        /* the evaluator reads expressions' infos */
        | (_, _) => ()
        };
        if (Info.sort_of(want) != Info.sort_of(got)) {
          at(Infos, "sort");
        };
        switch (
          DefStaticsCheck.co_names(want),
          DefStaticsCheck.co_names(got),
        ) {
        | (Some(a), Some(b)) when a != b => at(Context, show("uses", a, b))
        | _ => ()
        };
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
            ctx_differs(Info.ctx_of(want).entries, Info.ctx_of(f).entries),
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
  | Unfinished_use;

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
  | Unfinished_use => "a `use` without its `in` as a member: grout further down goes elsewhere";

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

/* the evaluation request: the program the worker composes from the pieces
   it holds and those posted, against the whole one; and [~eval] what each
   evaluates to. Design leaves open: the ids an evaluation mints
   (Test_EvalPieces.shipped) */
let request = (~eval: bool, st: CachedStatics.t): list(diff) => {
  module EP = Test_EvalPieces;
  switch (EP.composed(WorkerServer.receive(EP.post(EP.request_of(st))))) {
  | exception e => [(Request, Exn.to_string(e))]
  /* after refresh_compositional, which keeps the old elaboration by the new
     statics, the program is posted whole: slower, but the same */
  | v
      when
        List.mem(
          [
            Some("an elaboration not DefStatics'"),
            Some("no analysis of these statics"),
          ],
          EP.Split.went_whole^,
          ~equal=(==),
        ) =>
    let { same }: EP.same = EP.same_graph();
    same(fst(EP.whole(st)), v.expr) ? [] : [(Request, "posted whole")];
  | v =>
    let untyped = (e: Exp.t) =>
      Exp.map_term(
        ~f_typ=
          (_, t) =>
            Typ.temp(Unknown(Internal))
            |> (
              u => {
                ...t,
                term: u.term,
              }
            ),
        e,
      );
    let exact =
      switch (caught(Request, () => EP.check_exact("request", st, v))) {
      | [_, ..._]
          when Exp.fast_equal(untyped(fst(EP.whole(st))), untyped(v.expr)) => [
          (Request_types, ""),
        ]
      | ds => ds
      };
    let types_only = List.exists(exact, ~f=((l, _)) => l == Request_types);
    /* the values then differ in types too */
    eval && !types_only
      ? exact
        @ caught(Result, () =>
            EP.compare_results(
              "result",
              EP.evaluate(EP.whole(st)),
              EP.evaluate((v.expr, v.eval_info_map)),
            )
          )
      : exact;
  };
};
