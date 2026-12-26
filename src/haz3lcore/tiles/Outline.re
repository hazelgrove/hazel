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
  let written = () =>
    switch (tile.children) {
    | [] => "?"
    | [first, ..._] =>
      Printer.of_segment(~holes="?", first)
      |> String.split_lines
      |> List.map(~f=String.strip)
      |> String.concat(~sep=" ")
    };
  let names = (pat, kind) => {
    let names = Pat.bound_vars(pat);
    let label =
      switch (names) {
      | [] => written()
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
    | Use(_) => Some((Use, "use " ++ written()))
    | Filter(_) =>
      Some((Statement, List.hd_exn(Tile.label(tile)) ++ " " ++ written()))
    | HintedTest(_, { term: Atom(String(hint)), _ })
        when !String.is_empty(hint) =>
      Some((Test, hint))
    | Test(_)
    | HintedTest(_) => Some((Test, "test"))
    | _ => None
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
  | Some(Mod({ term: ModExp(e), _ })) => exp(e)
  | Some(Mod({ term: ModLet(p, d), _ })) => binding(p, d)
  | Some(Mod({ term: ModuleMod(p, _), _ })) => module_name(p)
  | Some(Mod({ term: ModType(p, _), _ })) => alias(p)
  | _ => None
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
  pieces: Segment.t,
  block,
};
type cache = {
  items: Swept.t(Id.t, cached),
  mutable count: int,
  mutable last: option((Segment.t, t)),
};
let create = () => {
  items: Swept.mk(),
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

let build = (~terms=?, cache, source: Segment.t): t =>
  switch (cache.last) {
  | Some((prev, rows)) when Segment.ptr_eq(prev, source) => rows
  | _ =>
    Swept.next_pass(cache.items);
    /* Use this edition's pieces. On Backspace the parser can return a
       previous edition equal down to the ids, with different pointers. */
    let (terms, program) =
      switch (terms) {
      | Some(terms) => (terms, source)
      | None =>
        let (parse, completion) =
          MakeTerm.from_segment_for_sem(source, ~root=Exp);
        (
          parse.terms,
          phys_equal(completion.completed, completion.source)
            ? source : completion.completed,
        );
      };
    let description = (p: Piece.t) =>
      switch (p) {
      | Tile(
          {
            form:
              Compound(
                Let | ModLet | Theorem | TypeAlias | ModType | ModuleExp |
                ModuleMod |
                Test |
                HintedTest |
                FilterHide |
                FilterEval |
                FilterPause |
                FilterDebug |
                Use,
              ),
            _,
          } as tile,
        ) =>
        title(terms, tile)
      | _ => None
      };
    let row = (id, (kind, label), inside) => {
      cache.count = cache.count + 1;
      let entry = {
        id,
        kind,
        label,
        children: inside.rows,
        owned: [id, ...inside.outside],
      };
      {
        rows: [entry],
        outside: [],
      };
    };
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
            let previous =
              Option.filter(Swept.find_opt(cache.items, sp.anchor), ~f=old =>
                Sort.equal(old.sort, lv.sort)
                && Poly.equal(old.kind, sp.kind)
                && Bool.equal(old.show_result, show_result)
              );
            let block =
              switch (previous) {
              | Some(old) when Segment.ptr_eq(old.pieces, pieces) => old.block
              | _ =>
                /* An editor restored from history can have fresh records
                   for unchanged pieces. Check all fields including ids
                   once, then remember the current pointers. */
                let block =
                  switch (previous) {
                  | Some(old) when Poly.compare(old.pieces, pieces) == 0 =>
                    old.block
                  | _ => item(lv, k, pieces, show_result)
                  };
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
      switch (below, List.drop_while(pieces, ~f=Piece.is_secondary)) {
      | (Some({ owner: Chain(_), _ } as chain), _) =>
        level(~result=true, chain)
      | (_, [p, ...rest]) =>
        let label =
          switch (description(p)) {
          | Some(_) as d => d
          | None when Piece.is_grout(p) && List.is_empty(rest) => None
          | None when show_result => Some((Result, "result"))
          | None when Poly.equal(lv.spans[k].kind, Stmt) =>
            Some((Statement, "statement"))
          | None => None
          };
        switch (label) {
        | None => scan(below, pieces)
        | Some((kind, _) as d) =>
          let inside =
            collect((add, _) => {
              add(under(below, p));
              /* A member's definition follows the head on its own level. */
              add(
                switch (kind) {
                | Statement
                | Result => scan(below, rest)
                | _ => nested(below, rest)
                },
              );
            });
          row(Piece.id(p), d, inside);
        };
      | (_, []) => {
          rows: [],
          outside: [],
        }
      };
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
            | Some(d) => add(row(Piece.id(p), d, inside))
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
