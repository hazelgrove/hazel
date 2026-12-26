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
  children: list(entry),
  owned: list(Id.t),
};
type t = list(entry);

/* Read names from the parse of these very pieces. In particular a
   function's parameters and a tuple pattern's labels aren't its names. */
let title = (terms: TermMap.t, tile: Tile.t): option((kind, string)) => {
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
  let names = (pat, kind) => {
    let names = Pat.bound_vars(pat);
    let label =
      switch (names) {
      | [] => first()
      | _ => String.concat(~sep=", ", names)
      };
    Some((kind, label));
  };
  let binding = (pat, def) => {
    switch (SugaredLet.detect(pat)) {
    | Some((binder, _, _)) => names(binder, Function)
    | None when Exp.is_fun(def) => names(pat, Function)
    | None when Exp.is_module(Exp.strip_wrappers(def)) => names(pat, Module)
    | None => names(pat, Value)
    };
  };
  let module_name = mp =>
    Some((Module, Option.value(MPat.name(mp), ~default="?")));
  let alias = tp =>
    Some((
      Type,
      Option.value_map(
        TPat.head_name_of(tp),
        ~default="?",
        ~f=TyVar.written,
      ),
    ));
  let exp = (e: Exp.t) =>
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
  switch (Id.Map.find(terms, tile.id)) {
  | Some(Exp(e)) => exp(e)
  /* MakeTerm.hosted_exp preserves an expression stranded in a pattern,
     type or signature. The outer hole has the same tile id. */
  | Some(
      Pat({ term: MultiHole([Exp(e)]), _ }) |
      Typ({ term: Unknown(Hole(MultiHole([Exp(e)]))), _ }) |
      Sig({ term: MultiHole([Exp(e)]), _ }),
    )
      when Id.equal(Exp.rep_id(e), tile.id) =>
    exp(e)
  | Some(Mod(m)) =>
    switch (m.term) {
    | ModExp(e) => exp(e)
    | ModLet(p, d) => binding(p, d)
    | ModuleMod(p, _) => module_name(p)
    | ModType(p, _) => alias(p)
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | ModRenamed(_)
    | ModVal(_) => None
    }
  | Some(
      Pat(_) | Typ(_) | TPat(_) | Rul(_) | Drv(_) | Sig(_) | MPat(_) |
      Label(_) | Any(_),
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
  show_result: bool,
  mutable pieces: Segment.t,
  block,
};
type cache = {
  items: Swept.t(Id.t, cached),
  closed: Swept.t(Id.t, Piece.t),
  mutable count: int,
  mutable last: option((Segment.t, t)),
};
let create = () => {
  items: Swept.mk(),
  closed: Swept.mk(),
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
let closed = (cache, source) => {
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

let build = (~terms=?, cache, source: Segment.t): t =>
  switch (cache.last) {
  | Some((prev, rows)) when Segment.ptr_eq(prev, source) => rows
  | _ =>
    Swept.next_pass(cache.items);
    let (terms, program) =
      switch (terms) {
      | Some(terms) when closed(cache, source) => (terms, source)
      | _ =>
        let (parse, completion) =
          MakeTerm.from_segment_for_sem(source, ~root=Exp);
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
    let row = (id, (kind, label), inside) => {
      cache.count = cache.count + 1;
      let entry = {
        id,
        kind,
        label,
        children: inside.rows,
        owned: inside.outside,
      };
      {
        rows: [entry],
        outside: [],
      };
    };
    let named = (id, d, inside) =>
      row(
        id,
        d,
        {
          ...inside,
          outside: [id, ...inside.outside],
        },
      );
    let rec level = (~result, lv: S.level) =>
      collect((add, _) =>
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
            let show_result = result && Poly.equal(sp.kind, Tail);
            let pieces = S.core(lv, k);
            let block =
              switch (Swept.find_opt(cache.items, sp.anchor)) {
              | Some(old)
                  when
                    Sort.equal(old.sort, lv.sort)
                    && Poly.equal(old.kind, sp.kind)
                    && Bool.equal(old.show_result, show_result)
                    && Segment.same_pieces(old.pieces, pieces) =>
                /* Restoring the editor can give us an equal copy. Compare
                   with the current objects on subsequent keys. */
                old.pieces = pieces;
                old.block;
              | _ =>
                let block = item(lv, k, pieces, show_result);
                Swept.replace(
                  cache.items,
                  sp.anchor,
                  {
                    sort: lv.sort,
                    kind: sp.kind,
                    show_result,
                    pieces,
                    block,
                  },
                );
                block;
              };
            add(block);
          },
        )
      )
    and item = (lv: S.level, k, pieces, show_result) => {
      let below = S.children(lv, k);
      switch (below, lv.spans[k].kind) {
      | (Some({ owner: Chain(_), _ } as chain), _) =>
        level(~result=true, chain)
      | (_, (Stmt | Tail) as kind) =>
        /* In an expression a test is one operand. The tests to either
           side of a + are siblings. Neither owns the operation. */
        expression(below, pieces, kind, show_result)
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
            named(Piece.id(p), d, inside);
          }
        }
      };
    }
    and expression = (below, pieces, kind, show_result) => {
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
      show_result
        ? wrap((Result, "result"))
        : Poly.equal(kind, Stmt) ? wrap((Statement, "statement")) : block;
    }
    /* Inside a definition, descend through ordinary expressions too.
       A branch of a case or an argument can itself contain a binding. */
    and nested = (below, pieces) =>
      List.exists(pieces, ~f=p => Segment.is_in_tile(p) || Piece.is_semi(p))
        ? level(~result=false, S.top(~ends=Read, ~root=Exp, pieces))
        : scan(below, pieces)
    and scan = (below, pieces) =>
      collect((add, own) =>
        List.iter(
          pieces,
          ~f=p => {
            let inside = under(below, p);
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
          level(~result=false, lv)
        | _ => level(~result=false, S.top(~ends=Read, ~root=Mod, members))
        }
      | Tile({ form: Compound(ModBody), children: [signature], _ }) =>
        /* Signature items are part of the type that declares them. */
        scan(None, signature)
      | Tile({ children: [], _ }) => {
          rows: [],
          outside: [],
        }
      | Tile(t) =>
        collect((add, _) =>
          List.iter(t.children, ~f=kid => add(nested(below, kid)))
        )
      /* A projector is a single editable piece. Its hidden syntax has
         no caret positions (Segment.ids makes the same distinction). */
      | Projector(_)
      | Grout(_)
      | Secondary(_) => {
          rows: [],
          outside: [],
        }
      };
    let rows =
      level(~result=true, S.top(~ends=Read, ~root=Exp, program)).rows;
    cache.last = Some((source, rows));
    rows;
  };
