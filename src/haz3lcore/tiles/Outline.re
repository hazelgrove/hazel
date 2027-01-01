open Language;
open Util;

type kind =
  | Module
  | Function
  | Value
  | Type
  | Theorem
  | Test
  | Use
  | Statement
  | Result;
type entry = {
  id: Id.t,
  kind,
  label: string,
  cls: option(Language.Cls.t),
  children: list(entry),
  /* Implementation brace, only if both ends are written. */
  body: option(Id.t),
  /* Pieces of this item outside the children. */
  owned: list(Id.t),
};
type t = list(entry);

/* A test is a row of its own, even as an operand. In test true end + 1;
   the statement belongs to the +. Don't jump to an inserted hole. */
let destination = (pieces: Segment.t) => {
  let rec first = (test, ps: Segment.t) =>
    switch (ps) {
    | [] => test
    | [p, ...rest]
        when Segment.skip_secondary_and_grout(p) || Piece.is_semi(p) =>
      first(test, rest)
    | [Tile({ form: Compound(Test | HintedTest), id, _ }), ...rest] =>
      first(Option.first_some(test, Some(id)), rest)
    | [p, ..._] => Some(Piece.id(p))
    };
  first(None, pieces);
};

/* A module member may contain a local let ... in. It ends only at
   a member separator. An expression can also start with a directive
   (use, hide, ...), whose in ends the directive. */
let partition = (~root, seg: Segment.t) => {
  let members = Sort.equal(root, Mod);
  let pieces = lazy(Array.of_list(seg));
  let ends = (i, p) =>
    members
      ? Piece.is_semi(p)
        && Segment.ends_item(p)
        || Piece.is_grout(p)
        && Segment.is_item_gap(Lazy.force(pieces), i)
      : Segment.ends_item(p)
        || Option.exists(Piece.is_tile(p), ~f=t =>
             Tile.is_complete(t) && Tile.ends_with_in(t)
           );
  let add = (out, rev) => {
    let part = List.rev(rev);
    switch (destination(part), out, part) {
    | (Some(id), _, _) => [(id, part), ...out]
    | (None, [(id, prev), ...rest], _) => [(id, prev @ part), ...rest]
    | (None, [], [p, ..._]) => [(Piece.id(p), part)]
    | (None, [], []) => []
    };
  };
  let (out, rev) =
    List.foldi(seg, ~init=([], []), ~f=(i, (out, rev), p) =>
      ends(i, p) ? (add(out, [p, ...rev]), []) : (out, [p, ...rev])
    );
  List.rev(List.is_empty(rev) ? out : add(out, rev));
};

/* The parser already distinguishes binders from function parameters
   and record labels. Show the written pattern if it binds no names. */
let written = seg =>
  Printer.of_segment(~holes="?", seg)
  |> String.split_lines
  |> List.map(~f=String.strip)
  |> String.concat(~sep=" ")
  |> String.strip;
let heading = (terms: TermMap.t, tile: Tile.t) => {
  let first = () =>
    Option.value_map(List.hd(tile.children), ~default="?", ~f=written);
  let names = p =>
    Option.value_or_thunk(
      HighLevelNodeMap.Namer.bound_name(p),
      ~default=first,
    );
  let alias = p => (
    Type,
    Option.value_map(TPat.head_name_of(p), ~default="?", ~f=TyVar.written),
    None,
  );
  /* The implementation can have a signature on either side of =. */
  let body = def =>
    Exp.value_path(def)
    |> List.take_while(~f=(e: Exp.t) =>
         switch (e.term) {
         | Projector({ kind, _ }, _) => ProjectorCore.Kind.equal(kind, Fold)
         /* The value path already selects the implementation. Only projector
            storage hides its contents from an ordinary caret. */
         | _ => true
         }
       )
    |> List.find_map(~f=e => Exp.is_module(e) ? Some(Exp.rep_id(e)) : None);
  let md = (mp, def) => (
    Module,
    Option.value(MPat.name(mp), ~default="?"),
    body(def),
  );
  let binding = (p, def) =>
    switch (SugaredLet.detect(p)) {
    | Some((binder, _, _)) => (Function, names(binder), None)
    | None when Exp.is_fun(def) => (Function, names(p), None)
    | None =>
      let body = body(def);
      (Option.is_some(body) ? Module : Value, names(p), body);
    };
  let exp = (e: Exp.t) => {
    let row = ((kind, label, body)) =>
      Some((kind, label, Some(Cls.Exp(Exp.cls_of_term(e.term))), body));
    switch (e.term) {
    | Let(p, d, _) => row(binding(p, d))
    | ModuleExp(p, d, _) => row(md(p, d))
    | Theorem(h, _, _) =>
      row((
        Theorem,
        Option.value_or_thunk(Hyp.name(h), ~default=first),
        None,
      ))
    | TyAlias(p, _, _) => row(alias(p))
    | Use(_) => row((Use, "use " ++ first(), None))
    | Filter(_) =>
      row((
        Statement,
        List.hd_exn(Tile.label(tile)) ++ " " ++ first(),
        None,
      ))
    | HintedTest(_, { term: Atom(String(hint)), _ })
        when !String.is_empty(hint) =>
      row((Test, hint, None))
    | Test(_)
    | HintedTest(_) =>
      let text =
        Option.value_map(List.last(tile.children), ~default="", ~f=written);
      row((
        Test,
        String.is_empty(text) || String.equal(text, "?") ? "test" : text,
        None,
      ));
    /* Other expressions contribute their contents to the surrounding row. */
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | DynamicErrorHole(_)
    | Deferral(_)
    | Undefined
    | Atom(_)
    | DrvQuote(_)
    | ListLit(_)
    | Constructor(_)
    | Fun(_)
    | TypFun(_)
    | Tuple(_)
    | LabelLit(_)
    | Dot(_)
    | LivelitName(_)
    | Var(_)
    | Forall(_)
    | FixF(_)
    | Ap(_)
    | TypAp(_)
    | DeferredAp(_)
    | If(_)
    | Seq(_)
    | Closure(_)
    | Parens(_)
    | Projector(_)
    | Cons(_)
    | ListConcat(_)
    | UnOp(_)
    | BinOp(_)
    | BuiltinFun(_)
    | Match(_)
    | TupleExtension(_)
    | Asc(_)
    | Module(_) => None
    };
  };
  let member = (m: Mod.t) => {
    let row = ((kind, label, body)) =>
      Some((kind, label, Some(Cls.Mod(Mod.cls_of_term(m.term))), body));
    switch (m.term) {
    | ModLet(p, d) => row(binding(p, d))
    | ModuleMod(p, d) => row(md(p, d))
    | ModType(p, _) => row(alias(p))
    | ModExp(_)
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | ModRenamed(_)
    | ModVal(_) => None
    };
  };
  /* MakeTerm.guest_or_kids puts a misplaced form in a single-child
     hole. Read through it only to the form with this same head. */
  let rec title = (tm: Any.t) =>
    switch (tm) {
    | Exp({ term: MultiHole([kid]), _ })
    | Pat({ term: MultiHole([kid]), _ })
    | TPat({ term: MultiHole([kid]), _ })
    | MPat({ term: MultiHole([kid]), _ })
    | Hyp({ term: MultiHole([kid]), _ })
    | Sig({ term: MultiHole([kid]), _ })
    | Mod({ term: MultiHole([kid]), _ }) => title(kid)
    | Mod({ term: ModExp(e), _ }) => title(Exp(e))
    | Mod(m) when Id.equal(Mod.rep_id(m), tile.id) => member(m)
    | Exp(e) when Id.equal(Exp.rep_id(e), tile.id) => exp(e)
    | Typ(t) =>
      switch (Typ.written_term(t)) {
      | Unknown(Hole(MultiHole([kid]))) => title(kid)
      | _ => None
      }
    | Exp(_)
    | Pat(_)
    | TPat(_)
    | Rul(_)
    | Drv(_)
    | Mod(_)
    | Sig(_)
    | MPat(_)
    | Label(_)
    | Hyp(_)
    | Any(_) => None
    };
  Option.bind(Id.Map.find(terms, tile.id), ~f=title);
};

/* Parse a list of members in the same braces as in a program. The
   wrapper supplies context only and can never be a destination. */
let parse = (~root, source) => {
  let members = Sort.equal(root, Mod);
  let seg =
    members
      ? [Piece.mk_tile((Compound(ModBody), Exp), [source])] : source;
  let ((terms, c), masks) = MakeTerm.from_segment_for_sem(seg);
  /* A memo hit may return equal pieces from an earlier zipper. When
     completion did nothing, keep sharing the current unchanged children. */
  let completed = phys_equal(c.source, c.completed) ? seg : c.completed;
  let program =
    switch (members, completed) {
    | (true, [Tile({ children: [body], _ })]) => body
    | (true, _) => source
    | (false, seg) => seg
    };
  (terms, program, masks);
};

/* Track the pieces a row can see. A projector's storage cannot
   take ownership of a gap on the other side of the projector. */
let children = (~tile, ~fold, p: Piece.t) =>
  switch (p) {
  | Tile({ children: [], _ }) => []
  | Tile(t) => tile(t)
  | Projector({ kind: Fold, syntax, _ }) => [
      fold(syntax, Piece.unparenthesize(syntax)),
    ]
  | Grout(_)
  | Secondary(_)
  | Projector(_) => []
  };

/* Only building a new row needs the sorts of the children. Looking
   up their written ids must not request the molds a second time. */
let rec visible_ids = segment =>
  List.concat_map(
    segment,
    ~f=p => {
      let parts = children(~tile=t => t.children, ~fold=(_, seg) => seg, p);
      [Piece.id(p), ...List.concat_map(parts, ~f=visible_ids)];
    },
  );
let sorted_children =
  children(~tile=Tile.sorted_children, ~fold=(p, seg) =>
    (fst(Piece.sort(p)), seg)
  );

/* The rows come from completion but the caret and Problems use the
   written pieces. Attach a partial delimiter (tes in tes true end) to
   its tile, and a replaced gap (1 2 in let x = 1 2) to the piece before
   it, or to the first survivor if nothing preceded it. An invented
   piece has no location of its own. */
let written_ids = (source, program, masks) => {
  open IdTagged.IdTag;
  let prefixes =
    Id.Map.fold(
      masks,
      ~init=Id.Map.empty,
      ~f=(~key, ~data as mask: incomplete_mask, map) =>
      List.fold(mask.prefixes, ~init=map, ~f=(map, sp) =>
        List.fold(
          [sp.token_id, ...Option.to_list(sp.debris)],
          ~init=map,
          ~f=(map, id) =>
          Id.Map.set(map, ~key=id, ~data=key)
        )
      )
    );
  let kept = Id.Set.of_list(visible_ids(program));
  let surviving = id =>
    switch (Id.Map.find(prefixes, id)) {
    | Some(_) as key => key
    | None => Id.Set.mem(kept, id) ? Some(id) : None
    };
  let ids = visible_ids(source);
  let first = List.find_map(ids, ~f=surviving);
  let (_, pieces) =
    List.fold(
      ids,
      ~init=(first, Id.Map.empty),
      ~f=((before, pieces), id) => {
        let owner = Option.first_some(surviving(id), before);
        let pieces =
          switch (owner) {
          | Some(key) =>
            Id.Map.update(pieces, key, ~f=old =>
              [id, ...Option.value(old, ~default=[])]
            )
          | None => pieces
          };
        (owner, pieces);
      },
    );
  id => Option.value_map(Id.Map.find(pieces, id), ~f=List.rev, ~default=[]);
};

/* In let x = 1 followed by let y = 2 in y, completion supplies in.
   In an unclosed module the same line break stays inside the body.
   Cut at the written starts of completed items. Never insert the
   inferred delimiters into a cell. */
let items = (~root, source) =>
  if (List.for_all(source, ~f=Piece.is_complete)) {
    partition(~root, source);
  } else {
    let (_, completed, masks) = parse(~root, source);
    let written = written_ids(source, completed, masks);
    let outer = Id.Set.of_list(List.map(source, ~f=Piece.id));
    let starts =
      List.filter_map(partition(~root, completed), ~f=((_, part)) =>
        List.find_map(Segment.ids(part), ~f=id =>
          List.find(written(id), ~f=Id.Set.mem(outer))
        )
      );
    let rec cut = (rev, before, rest, ps) => {
      let finish = () => {
        let part = List.rev(before);
        let id =
          Option.value_or_thunk(destination(part), ~default=() =>
            Piece.id(List.hd_exn(part))
          );
        [(id, part), ...rev];
      };
      switch (ps, rest) {
      | ([], _) => List.rev(List.is_empty(before) ? rev : finish())
      | ([p, ...ps], [id, ...rest]) when Id.equal(id, Piece.id(p)) =>
        cut(List.is_empty(before) ? rev : finish(), [p], rest, ps)
      | ([p, ...ps], _) => cut(rev, [p, ...before], rest, ps)
      };
    };
    cut([], [], List.drop(starts, 1), source);
  };

type block = {
  rows: t,
  outside: list(Id.t),
};
let collect = visit => {
  let rows = ref([]);
  let ids = ref([]);
  let add = block => {
    rows := List.rev_append(block.rows, rows^);
    ids := List.rev_append(block.outside, ids^);
  };
  visit(add, id => ids := [id, ...ids^]);
  {
    rows: List.rev(rows^),
    outside: List.rev(ids^),
  };
};

/* The completed tree can copy a piece or change which written pieces
   it stands for. Of that relation keep only the differences from the
   identity on this item. A mask in another item has no bearing here. */
type provenance =
  list((Id.t, list(Id.t), option(IdTagged.IdTag.incomplete_mask)));
let provenance = (source, program, masks) =>
  if (phys_equal(source, program)) {
    (Fn.id, _ => []);
  } else {
    let written = written_ids(source, program, masks);
    let changed = id =>
      switch (written(id), Id.Map.find(masks, id)) {
      | ([original], None) when Id.equal(id, original) => None
      | (owned, mask) => Some((id, owned, mask))
      };
    (
      List.concat_map(~f=written),
      part => List.filter_map(visible_ids(part), ~f=changed),
    );
  };

/* Remember exactly the last tree. A reused item keeps the table for
   its children so a subsequent edit can reuse their siblings too. */
type slice = {
  root: Sort.t,
  part: Segment.t,
  context: provenance,
  block,
  children: Lazy.t(Stdlib.Hashtbl.t(Id.t, slice)),
};
let table = () => lazy(Stdlib.Hashtbl.create(4));
type cache = {
  mutable count: int,
  mutable last: option((Sort.t, Segment.t, t)),
  mutable slices: Lazy.t(Stdlib.Hashtbl.t(Id.t, slice)),
};
let create = () => {
  count: 0,
  last: None,
  slices: table(),
};
[@for_tests]
let built = c => c.count;

let build = (~root=Sort.Exp, cache, source) =>
  switch (cache.last) {
  | Some((sort, prev, rows))
      when Sort.equal(root, sort) && Segment.ptr_eq(prev, source) => rows
  | _ =>
    let (parse, program, masks) = parse(~root, source);
    let (owned, context_of) = provenance(source, program, masks);
    let row = (id, (kind, label, cls, body), inside) => {
      cache.count = cache.count + 1;
      let body = Option.filter(body, ~f=id => !Id.Map.mem(masks, id));
      /* A bare rule has a case around it in the parse. Its first
         written piece is the destination, never the inferred case. */
      let id =
        switch (Id.Map.find(masks, id)) {
        | Some({ present: [], _ }) =>
          Option.value(
            List.find(inside.outside, ~f=piece =>
              Option.exists(Segment.find_ctx(source, piece), ~f=((_, _, p)) =>
                !Segment.skip_secondary_and_grout(p)
              )
            ),
            ~default=id,
          )
        | _ => id
        };
      let e = {
        id,
        kind,
        label,
        cls,
        body,
        children: inside.rows,
        owned: owned(inside.outside),
      };
      {
        rows: [e],
        outside: [],
      };
    };
    let rec level = (~root, ~top, before, after, pieces) =>
      collect((add, _) =>
        List.iter(
          partition(~root, pieces),
          ~f=((id, part)) => {
            let context = context_of(part);
            let old = Stdlib.Hashtbl.find_opt(Lazy.force(before), id);
            let slice =
              switch (old) {
              | Some(prev)
                  when
                    Sort.equal(root, prev.root)
                    && Poly.equal(context, prev.context)
                    && (
                      Segment.ptr_eq(prev.part, part)
                      || Poly.equal(prev.part, part)
                    ) => prev
              | _ =>
                let prev =
                  Option.value_map(old, ~default=table(), ~f=s => s.children);
                let children = table();
                let block = item(~root, ~top, prev, children, part);
                {
                  root,
                  part,
                  context,
                  block,
                  children,
                };
              };
            Stdlib.Hashtbl.replace(Lazy.force(after), id, slice);
            add(slice.block);
          },
        )
      )
    and item = (~root, ~top, before, after, part) => {
      let head =
        List.find(part, ~f=p => !Segment.skip_secondary_and_grout(p));
      let title = p =>
        Option.bind(Piece.is_tile(p), ~f=heading(parse.terms));
      let primary = Option.bind(head, ~f=title);
      let wrap =
        switch (primary) {
        | Some((Test, _, _, _)) =>
          Option.equal(
            Id.equal,
            destination(part),
            Option.map(head, ~f=Piece.id),
          )
        | Some(_) => true
        | None => false
        };
      let inner =
        collect((add, _) =>
          List.iter(
            part,
            ~f=p => {
              let id = Piece.id(p);
              let under =
                collect((add, own) => {
                  own(id);
                  let descend = ((sort, child)) =>
                    add(level(~root=sort, ~top=false, before, after, child));
                  List.iter(sorted_children(p), ~f=descend);
                });
              switch (
                wrap && Option.exists(head, ~f=phys_equal(p))
                  ? None : title(p)
              ) {
              | Some(d) => add(row(id, d, under))
              | None => add(under)
              };
            },
          )
        );
      /* The semicolon belongs to the sequence, not to the statement
         before it. At the root there is no surrounding row to take it. */
      let wrap_row = (id, d) =>
        switch (List.last(part)) {
        | Some(p) when !top && Piece.is_semi(p) =>
          let outside =
            List.filter(inner.outside, ~f=i => !Id.equal(i, Piece.id(p)));
          {
            ...
              row(
                id,
                d,
                {
                  ...inner,
                  outside,
                },
              ),
            outside: [Piece.id(p)],
          };
        | _ => row(id, d, inner)
        };
      switch (primary, head) {
      | (Some(d), Some(p)) when wrap => wrap_row(Piece.id(p), d)
      | _ =>
        let ending =
          Sort.equal(root, Mod)
          || Sort.equal(root, Exp)
          && List.exists(part, ~f=Piece.is_semi);
        switch (destination(part)) {
        | Some(id)
            when
              (ending || top) && List.mem(inner.outside, id, ~equal=Id.equal) =>
          let result =
            top
            && Sort.equal(root, Exp)
            && !List.exists(part, ~f=Piece.is_semi);
          let d =
            result
              ? (Result, "result", None, None)
              : (Statement, "statement", Some(Cls.Exp(Seq)), None);
          wrap_row(id, d);
        | _ => inner
        };
      };
    };
    let next = table();
    let rows = level(~root, ~top=true, cache.slices, next, program).rows;
    cache.slices = next;
    cache.last = Some((root, source, rows));
    rows;
  };
