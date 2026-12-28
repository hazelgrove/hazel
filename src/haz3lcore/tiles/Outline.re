open Util;
open Language;
module S = ItemSpans;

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
  /* The brace of the module literal, when this row has one. */
  body: option(Id.t),
  fixed: bool,
  owned: list(Id.t),
};
type t = list(entry);

type heading = (kind, string, option(Cls.t));

/* Read names from the parse of these very pieces. In particular a
   function's parameters and a tuple pattern's labels aren't its names. */
let title = (terms: TermMap.t, tile: Tile.t): option(heading) => {
  /* The first child spells a use path, or a pattern. A pattern without
     a bound variable (e.g. _, [] or an unfinished name) can still be
     quite informative. */
  let written = child =>
    switch (child) {
    | None => "?"
    | Some(seg) =>
      Printer.of_segment(~holes="?", seg)
      |> String.split_lines
      |> List.map(~f=String.strip)
      |> String.concat(~sep=" ")
      |> String.strip
    };
  let first = () => written(List.hd(tile.children));
  let names = (pat, kind) =>
    Some((
      kind,
      Option.value_or_thunk(BinderName.pat(pat), ~default=first),
    ));
  let binding = (pat, def) => {
    switch (SugaredLet.detect(pat)) {
    | Some((binder, _, _)) => names(binder, Function)
    | None when Exp.is_fun(def) => names(pat, Function)
    | None when Exp.is_module(Exp.strip_wrappers(def)) => names(pat, Module)
    | None => names(pat, Value)
    };
  };
  let module_name = mp =>
    Some((Module, Option.value(BinderName.mpat(mp), ~default="?")));
  let alias = tp =>
    Some((Type, Option.value(BinderName.tpat(tp), ~default="?")));
  let exp_title = (e: Exp.t) =>
    switch (e.term) {
    | Let(p, d, _) => binding(p, d)
    | Theorem(p, _, _) => names(p, Theorem)
    | ModuleExp(p, _, _) => module_name(p)
    | TyAlias(p, _, _) => alias(p)
    | Use(_) => Some((Use, "use " ++ first()))
    | Filter(_) =>
      Some((Statement, List.hd_exn(Tile.label(tile)) ++ " " ++ first()))
    | HintedTest(_, { term: Atom(String(hint)), _ })
        when !String.is_empty(hint) =>
      Some((Test, hint))
    | Test(_)
    | HintedTest(_) =>
      /* A run of checks without hints still has distinct destinations. */
      let body = written(List.last(tile.children));
      Some((
        Test,
        String.is_empty(body) || String.equal(body, "?") ? "test" : body,
      ));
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
    | TupleExtension(_)
    | LabelLit(_)
    | Dot(_)
    | Var(_)
    | ProofObject(_)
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
    | LivelitName(_)
    | Asc(_)
    | Module(_) => None
    };
  let exp = (e: Exp.t) =>
    Option.map(exp_title(e), ~f=((kind, label)) =>
      (kind, label, Some(Cls.Exp(Exp.cls_of_term(e.term))))
    );
  let of_member = (m: Mod.t) => {
    let member = title =>
      Option.map(title, ~f=((kind, label)) =>
        (kind, label, Some(Cls.Mod(Mod.cls_of_term(m.term))))
      );
    switch (m.term) {
    | ModExp(e) => exp(e)
    | ModLet(p, d) => member(binding(p, d))
    | ModuleMod(p, _) => member(module_name(p))
    | ModType(p, _) => member(alias(p))
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | ModRenamed(_)
    | ModVal(_) => None
    };
  };
  switch (Id.Map.find(terms, tile.id)) {
  | Some(Mod(m)) => of_member(m)
  /* A misplaced opener can put a member inside an expression hole.
     The definition still owns its head tile. */
  | Some(Exp({ term: MultiHole([Mod(m)]), _ }))
      when Id.equal(Mod.rep_id(m), tile.id) =>
    of_member(m)
  | Some(Exp(e)) => exp(e)
  /* MakeTerm.hosted_exp preserves an expression stranded in a pattern,
     type or signature. The outer hole has the same tile id. */
  | Some(
      Pat({ term: MultiHole([Exp(e)]), _ }) |
      TPat({ term: MultiHole([Exp(e)]), _ }) |
      MPat({ term: MultiHole([Exp(e)]), _ }) |
      Typ({ term: Unknown(Hole(MultiHole([Exp(e)]))), _ }) |
      Sig({ term: MultiHole([Exp(e)]), _ }),
    )
      when Id.equal(Exp.rep_id(e), tile.id) =>
    exp(e)
  | Some(
      Pat(_) | Typ(_) | TPat(_) | Rul(_) | Drv(_) | Sig(_) | MPat(_) | Label(_) |
      Any(_),
    )
  | None => None
  };
};

/* Keep each item separately. Remembering a whole level would invalidate
   every sibling when one member changes. No entry retains the containing
   program or an index into it. */
type block = {
  rows: t,
  outside: list(Id.t),
};
type cached = {
  sort: Sort.t,
  kind: S.kind,
  ending: option(heading),
  mutable pieces: Segment.t,
  block,
};
type cache = {
  items: Swept.t(Id.t, cached),
  closed: Swept.t(Id.t, Piece.t),
  elements: Swept.t(Id.t, (Piece.t, block)),
  mutable count: int,
  mutable last: option((Sort.t, Segment.t, t)),
};
let create = () => {
  items: Swept.mk(),
  closed: Swept.mk(),
  elements: Swept.mk(),
  count: 0,
  last: None,
};
let built = c => c.count;

/* As we descend a piece, any items inside it become children. The
   remaining pieces, e.g. a function's parameters and final expression,
   belong to the enclosing item. */
let collect = f => {
  let rows = ref([]);
  let outside = ref([]);
  let add = b => {
    rows := List.rev_append(b.rows, rows^);
    outside := List.rev_append(b.outside, outside^);
  };
  f(add, id => outside := [id, ...outside^]);
  {
    rows: List.rev(rows^),
    outside: List.rev(outside^),
  };
};

/* A member with no value can have all its delimiters. Ask completion
   about the entire module, including its member boundaries. At the Exp
   root each such module or bare rule is within a single piece, so we
   can keep the answer for each unchanged piece. */
let closed_pieces = (cache, source) => {
  /* A new spelling of an operand cannot introduce a member head,
     open slot or case rule. Use the parser's test down to the edit:
     the shape of the enclosing module alone says nothing about its
     members. The kept/cold law checks this against completion. */
  let rec alike = (p: Piece.t, q: Piece.t) =>
    phys_equal(p, q)
    || (
      switch (p, q) {
      | (Tile(a), Tile(b)) =>
        Skel.alike(p, q)
        && List.equal(
             (xs, ys) => phys_equal(xs, ys) || List.equal(alike, xs, ys),
             a.children,
             b.children,
           )
      | (Tile(_) | Grout(_) | Secondary(_) | Projector(_), _) =>
        Piece.identical(p, q)
      }
    );
  Swept.next_pass(cache.closed);
  List.for_all(source, ~f=(p: Piece.t) =>
    switch (p) {
    | Tile({ id, _ }) =>
      switch (Swept.find_opt(cache.closed, id)) {
      | Some(prev) when phys_equal(prev, p) => true
      | prev
          when
            Option.exists(prev, ~f=alike(p))
            || !CanonicalCompletion.has_open_end(~sort=Exp, [p]) =>
        Swept.replace(cache.closed, id, p);
        true;
      | _ => false
      }
    | Grout(_)
    | Secondary(_)
    | Projector(_) => true
    }
  );
};

let build = (~root=Sort.Exp, ~terms=?, cache, source: Segment.t): t => {
  let root = Segment.root_sort(root);
  switch (cache.last) {
  | Some((sort, prev, rows))
      when Sort.equal(sort, root) && Segment.ptr_eq(prev, source) => rows
  | _ =>
    Swept.next_pass(cache.items);
    Swept.next_pass(cache.elements);
    let (terms, program) =
      switch (terms) {
      /* At a member root an open slot and the head that ends it can be
         in different pieces. Completion needs the whole member list. */
      | Some(terms)
          when
            Sort.equal(root, Mod)
              ? !CanonicalCompletion.has_open_end(~sort=root, source)
              : closed_pieces(cache, source) => (
          terms,
          source,
        )
      | _ =>
        let (parse, completion) =
          MakeTerm.from_segment_for_sem(source, ~root);
        (
          parse.terms,
          phys_equal(completion.completed, completion.source)
            ? source : completion.completed,
        );
      };
    /* ItemSpans chooses the heads of definitions and directives. Inside
       an expression a tile can also introduce a row, e.g. a test. In
       either case ask the parser directly, with no second list of forms. */
    let description = (p: Piece.t) =>
      switch (p) {
      | Tile(tile) => title(terms, tile)
      | Secondary(_)
      | Grout(_)
      | Projector(_) => None
      };
    let row = (~body=?, id, (kind, label, cls), inside) => {
      cache.count = cache.count + 1;
      let entry = {
        id,
        kind,
        label,
        cls,
        body,
        fixed: Poly.equal(kind, Result),
        children: inside.rows,
        owned: inside.outside,
      };
      {
        rows: [entry],
        outside: [],
      };
    };
    let named = (~body=?, id, d, inside) =>
      row(
        ~body?,
        id,
        d,
        {
          ...inside,
          outside: [id, ...inside.outside],
        },
      );
    let result = Some((Result, "result", None));
    let statement = sort =>
      Some((
        Statement,
        "statement",
        Some(Sort.equal(sort, Sort.Mod) ? Cls.Mod(ModExp) : Cls.Exp(Seq)),
      ));
    /* A test can fill the last expression slot by itself. It keeps
       its label and signs, but has the editing rules of a result.
       A test in a module literal is a member, even at the end. */
    let as_tail = (pieces, block) =>
      switch (block.rows) {
      | [{ kind: Test, id, _ } as test]
          when
            List.for_all(pieces, ~f=p =>
              Segment.skip_secondary_and_grout(p)
              || Id.equal(Piece.id(p), id)
            ) => {
          ...block,
          rows: [
            {
              ...test,
              fixed: true,
            },
          ],
        }
      | _ => block
      };
    let rec level = (~tail, lv: S.level) =>
      collect((add, own) =>
        Array.iteri(
          lv.spans,
          ~f=(k, sp: S.span) => {
            /* A function head before a block's first item belongs to
               the surrounding definition, including all its parameters. */
            if (k == 0 && fst(sp.core) > 0) {
              let before =
                Array.to_list(
                  Array.sub(lv.pieces, ~pos=0, ~len=fst(sp.core)),
                );
              add(scan(None, before));
            };
            /* The same pieces can move from a binding's body to a
               statement or the final expression. Their role is part of
               the cache key. At Mod even the last expression is a Stmt. */
            let ending =
              switch (sp.kind) {
              | Tail => tail
              | Stmt when Option.is_some(tail) =>
                k == Array.length(lv.spans) - 1 && Option.is_none(sp.sep)
                  ? result : statement(lv.sort)
              | Stmt
              | Def
              | Use => None
              };
            let pieces = S.core(lv, k);
            let block =
              switch (Swept.find_opt(cache.items, sp.anchor)) {
              | Some(old)
                  when
                    Sort.equal(old.sort, lv.sort)
                    && Poly.equal(old.kind, sp.kind)
                    && Poly.equal(old.ending, ending)
                    && Segment.same_pieces(old.pieces, pieces) =>
                /* Restoring the editor can give us an equal copy. Compare
                   with the current objects on subsequent keys. */
                old.pieces = pieces;
                old.block;
              | _ =>
                let block = item(lv, k, pieces, ending);
                Swept.replace(
                  cache.items,
                  sp.anchor,
                  {
                    sort: lv.sort,
                    kind: sp.kind,
                    ending,
                    pieces,
                    block,
                  },
                );
                block;
              };
            add(block);
            /* A separator (`;` of a Seq, or a missing `;`'s grout) is
               outside each item's core, so the enclosing item owns it. */
            Option.iter(sp.sep, ~f=j => own(Piece.id(lv.pieces[j])));
          },
        )
      )
    and item = (lv: S.level, k, pieces, ending) => {
      let below = S.children(lv, k);
      switch (below, lv.spans[k].kind) {
      | (Some({ owner: Chain(_), _ } as chain), _) =>
        /* A chain followed by another top-level member ends in a
           statement. A chain inside a literal keeps its local result. */
        level(~tail=Option.first_some(ending, result), chain)
      | (_, Stmt) =>
        expression(
          below,
          pieces,
          Option.first_some(ending, statement(lv.sort)),
        )
      | (_, Tail) => as_tail(pieces, expression(below, pieces, ending))
      | (_, Def | Use) =>
        switch (List.drop_while(pieces, ~f=Piece.is_secondary)) {
        | [] => scan(below, pieces)
        | [p, ...rest] =>
          switch (description(p)) {
          | None => scan(below, pieces)
          | Some(d) =>
            let inside =
              collect((add, _) => {
                add(under(below, p));
                /* A member's definition follows its head on this level. */
                add(nested(below, rest));
              });
            named(~body=?lv.spans[k].body, Piece.id(p), d, inside);
          }
        }
      };
    }
    /* A test is one operand. The tests to either side of a + are
       siblings. Neither owns the operation. */
    and expression = (below, pieces, ending) => {
      let block = scan(below, pieces);
      /* Ignore a leading hole. Completion can have supplied it,
         so there need not be a place to jump to, as in "type T *". */
      let destination = p =>
        !Segment.skip_secondary_and_grout(p)
        && List.mem(block.outside, Piece.id(p), ~equal=Id.equal);
      let wrap = d =>
        switch (List.find(pieces, ~f=destination)) {
        | Some(p) => row(Piece.id(p), d, block)
        | None => block
        };
      Option.value_map(ending, ~default=block, ~f=wrap);
    }
    /* At either root a binding contains an expression. A branch of a
       case or an argument can itself contain a binding. */
    and nested = (~collection=false, below, pieces) =>
      switch (
        List.find(pieces, ~f=p => Segment.is_in_tile(p) || Piece.is_semi(p))
      ) {
      | None => as_tail(pieces, scan(~collection, below, pieces))
      | Some(p) =>
        /* Recovery can put a member sequence inside an unfinished
           module name. Its Mod semicolon also introduces a last
           statement. An Exp semicolon leaves a final expression. */
        let root = Segment.root_sort(fst(Piece.sort(p)));
        collect((add, _) =>
          List.iter(S.rule_parts(pieces), ~f=part =>
            add(level(~tail=None, S.top(~ends=Read, ~root, part)))
          )
        );
      }
    and scan = (~collection=false, below, pieces) =>
      collect((add, own) =>
        List.iter(
          pieces,
          ~f=p => {
            /* As in MakeTerm.read_children, the enclosing collection
               still owns the separators. Only a complete, unchanged
               element can give back the rows inside its delimiters. */
            let inside =
              switch (collection ? S.element(p) : None) {
              | Some((t, _)) =>
                switch (Swept.find_opt(cache.elements, t.id)) {
                | Some((prev, block)) when phys_equal(prev, p) => block
                | _ =>
                  let block = under(below, p);
                  Swept.replace(cache.elements, t.id, (p, block));
                  block;
                }
              | None => under(below, p)
              };
            switch (description(p)) {
            | Some(d) => add(named(Piece.id(p), d, inside))
            | None =>
              own(Piece.id(p));
              add(inside);
            };
          },
        )
      )
    and under = (below: option(S.level), p: Piece.t) =>
      switch (p) {
      | Tile({ id, children: [members], _ })
          when Option.is_some(S.module_body(p)) =>
        switch (below) {
        | Some({ owner: Members(brace), _ } as lv) when Id.equal(brace, id) =>
          level(~tail=None, lv)
        | _ => level(~tail=None, S.top(~ends=Read, ~root=Mod, members))
        }
      | Tile({ form: Compound(ModBody), children: [signature], _ }) =>
        /* Signature items are part of the type that declares them. */
        scan(None, signature)
      | Tile({ children: [], _ }) => {
          rows: [],
          outside: [],
        }
      | Tile(t) =>
        let collection = Option.is_some(S.collection_child(p));
        collect((add, _) =>
          List.iter(t.children, ~f=kid =>
            add(nested(~collection, below, kid))
          )
        );
      /* A projector is a single editable piece. Its hidden syntax has
         no caret positions (Segment.ids makes the same distinction). */
      | Projector(_)
      | Grout(_)
      | Secondary(_) => {
          rows: [],
          outside: [],
        }
      };
    let rows = level(~tail=result, S.top(~ends=Read, ~root, program)).rows;
    /* Equal completed pieces can have different written delimiters.
       Check destinations after cache lookup. An inferred brace has no
       zoom, and a case inferred around bare rules has no tile to jump
       to, so jump to the first written piece of its own. */
    let rows =
      if (phys_equal(program, source)) {
        rows;
      } else {
        let missing = Segment.incomplete_tiles_incr(source);
        let inserted =
          CanonicalCompletion.for_editor(~root, source).shard_records
          |> List.filter_map(~f=(r: CanonicalCompletion.shard_record) =>
               List.is_empty(r.original_shards) ? Some(r.tile_id) : None
             )
          |> Id.Set.of_list;
        if (List.is_empty(missing) && Id.Set.is_empty(inserted)) {
          rows;
        } else {
          let missing =
            Id.Set.of_list(List.map(missing, ~f=(t: Tile.t) => t.id));
          let original = lazy(EditIdentity.index(source));
          let written = id =>
            Option.exists(Id.Map.find(Lazy.force(original), id), ~f=p =>
              !Segment.skip_secondary_and_grout(p)
            );
          let rec available = (row: entry) => {
            let children = ListUtil.map_keep(available, row.children);
            let body =
              Option.filter(row.body, ~f=id => !Id.Set.mem(missing, id));
            /* Only bare rules introduce a whole inferred head. Even
               without a scrutinee their written rule bar belongs to it. */
            let id =
              Id.Set.mem(inserted, row.id)
                ? List.find_exn(row.owned, ~f=written) : row.id;
            phys_equal(children, row.children)
            && Option.equal(Id.equal, body, row.body)
            && Id.equal(id, row.id)
              ? row
              : {
                ...row,
                id,
                children,
                body,
              };
          };
          ListUtil.map_keep(available, rows);
        };
      };
    cache.last = Some((root, source, rows));
    rows;
  };
};
