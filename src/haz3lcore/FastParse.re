open Util;
open Poly;

/* Fast text→segment for agent chunk inserts.

   The simulated-typing parser (Parser.to_segment) settles the code after
   each char. It sets finished pieces aside, but is still far slower, and
   quadratic where there is no place to cut, as in one long expression
   without blanks. This fast path:

     1. lexes the source once, keeping every token's text and the gap
        (whitespace/comments) before it;
     2. parses with the Menhir batch parser (linear);
     3. renders the term through ExpToSegment in PreserveExact +
        Structural mode, which with empty annotations yields a segment
        whose leaves are EXACTLY the program's tokens, no synthesized
        whitespace or parens;
     4. WEAVES the source back into that scaffold: token texts must
        match 1:1, and the source gaps are re-inserted as Secondary
        pieces at the position where the next token is emitted.

   The weave is the safety argument: any token mismatch (unsupported
   form, printer divergence, exotic lexeme) returns None and the caller
   falls back to the typing parser. On success the landed tokens are
   the source's own, with parentheses where erasing a trigger would
   change the grouping. MakeTerm re-reads the segment as usual, and the
   differential suites (corpus, fuzz, roundtrip) pin menhir-parse ≡
   editor-parse. Source formatting survives verbatim. */

exception Mismatch;

/* Why the last of_text call bailed — fallback telemetry and debugging. */
let bail_note: ref(option(string)) = ref(None);
let note = msg => bail_note := Some(msg);

type tok = {
  gap: string, /* whitespace/comments between previous token and this */
  text: string,
};

let is_potential_token = Form.is_potential_token;
let token = MenhirParser.Lexer.token(~is_potential_token);
let parse_program = MenhirParser.Interface.parse_program(~is_potential_token);

type lexed = {
  toks: list(tok),
  trailing_gap: string,
  /* the same tokens as Menhir reads them */
  for_menhir: list(MenhirParser.Interface.located_token),
};

/* Tokenize once, with Menhir's lexer, for the weave and the Menhir parse, so
   tokenization can not disagree with the parse. */
let lex_with_gaps = (src: string): option(lexed) => {
  MenhirParser.Lexer.reset();
  let lexbuf = Lexing.from_string(src);
  let toks = ref([]);
  let for_menhir = ref([]);
  let prev_end = ref(0);
  let next = () => {
    let token = token(lexbuf);
    for_menhir :=
      [(token, lexbuf.lex_start_p, lexbuf.lex_curr_p), ...for_menhir^];
    token;
  };
  let rec go = () => {
    switch (next()) {
    | MenhirParser.Parser.EOF =>
      Some({
        toks: List.rev(toks^),
        trailing_gap:
          String.sub(
            src,
            ~pos=prev_end^,
            ~len=String.length(src) - prev_end^,
          ),
        for_menhir: List.rev(for_menhir^),
      })
    /* Keep the original spelling of every non-EOF token for the weave. */
    | _ =>
      let start = Lexing.lexeme_start(lexbuf);
      let stop = Lexing.lexeme_end(lexbuf);
      let gap = String.sub(src, ~pos=prev_end^, ~len=start - prev_end^);
      toks :=
        [
          {
            gap,
            text: Lexing.lexeme(lexbuf),
          },
          ...toks^,
        ];
      prev_end := stop;
      go();
    | exception e =>
      note("lex: " ++ Exn.to_string(e));
      None;
    };
  };
  go();
};

/* Menhir represents ?, ?? and ?a alike. A hole's spelling matters to
   the editor. Recover it by matching the hole tiles to the lexer's tokens.
   Structural layout puts them in source order, even in a pipeline where
   the argument precedes the function. */
let with_hole_tokens = (toks, term) => {
  Language.(
    if (!List.exists(toks, ~f=t => Token.is_llm_hole(t.text))) {
      Some(term);
    } else {
      let rec collect_holes = (acc, toks: list(tok)) =>
        switch (toks) {
        | [] => List.rev(acc)
        | [t, paren, ...rest]
            when
              Option.is_some(Token.of_projector_invoke(t.text))
              && String.equal(paren.gap, "")
              && String.equal(paren.text, "()") =>
          collect_holes(["?", ...acc], rest)
        | [t, open_p, close_p, ...rest]
            when
              Option.is_some(Token.of_projector_invoke(t.text))
              && String.equal(open_p.gap, "")
              && String.equal(open_p.text, "(")
              && String.equal(close_p.text, ")") =>
          collect_holes(["?", ...acc], rest)
        | [t, ...rest]
            when
              Token.is_llm_hole(t.text)
              || Token.is_explicit_hole(t.text)
              || Token.is_implicit_hole_marker(t.text) =>
          collect_holes([t.text, ...acc], rest)
        | [_, ...rest] => collect_holes(acc, rest)
        };
      let holes = collect_holes([], toks);
      let rec ids = (seg: Segment.t, rest) =>
        List.fold_right(Segment.tiles(seg), ~init=rest, ~f=(t, rest) =>
          Tile.is_explicit_hole(t)
            ? [t.id, ...rest]
            : List.fold_right(t.children, ~init=rest, ~f=ids)
        );
      let tiles = ids(ExpToSegment.read_exp_to_segment(term), []);
      switch (List.zip(tiles, holes)) {
      | Unequal_lengths =>
        note("hole tokens differ from the parse");
        None;
      | Ok(pairs) =>
        let by_id = Id.Map.of_list(pairs);
        Some(
          Grammar.map_exp_annotation(
            (ann: IdTagged.IdTag.t) =>
              switch (Id.Map.find(by_id, IdTagged.IdTag.rep_id(ann))) {
              | Some(token) when Token.is_llm_hole(token) => {
                  ...ann,
                  lexeme: Some(token),
                }
              | Some(_)
              | None => ann
              },
            term,
          ),
        );
      };
    }
  );
};

let term_of_lexed = ({ toks, for_menhir, _ }: lexed) =>
  switch (MenhirParser.Interface.parse_lexed_program(for_menhir)) {
  | exception e =>
    note("menhir: " ++ Exn.to_string(e));
    None;
  | ast =>
    Language.Grammar.map_exp_annotation(
      _ => Language.IdTagged.IdTag.fresh(),
      MenhirParser.Conversion.Exp.of_menhir_ast(ast),
    )
    |> with_hole_tokens(toks)
  };

/* Float literals lose their source spelling through the menhir AST (the
   printer emits e.g. "400.0" for source "400.000"). Accept spellings of the
   same float, the sign of zero included — the SOURCE token is what lands, so
   MakeTerm re-reads the source spelling and meaning is preserved. Both sides
   must be float-syntax (dot/exponent): an int/float pair is a genuine sort
   difference and must still mismatch. */
let float_equal_toks = (a: string, b: string): bool => {
  let float_value = (s: string): option(float) =>
    String.exists(
      ~f=
        c => Char.equal(c, '.') || Char.equal(c, 'e') || Char.equal(c, 'E'),
      s,
    )
      ? float_of_string_opt(s) : None;
  switch (float_value(a), float_value(b)) {
  | (Some(x), Some(y)) => FloatUtil.same(x, y)
  | (None, None)
  | (None, Some(_))
  | (Some(_), None) => false
  };
};

/* A gap string becomes Secondary pieces: comments whole, whitespace
   char-by-char (matching what typing produces). */
let gap_pieces = (gap: string): list(Piece.t) => {
  let n = String.length(gap);
  let rec go = (i: int, acc: list(Piece.t)) =>
    if (i >= n) {
      List.rev(acc);
    } else {
      switch (gap.[i]) {
      | ' '
      | '\t' =>
        go(i + 1, [Piece.Secondary(Secondary.mk_space(Id.mk())), ...acc])
      | '\n' =>
        go(i + 1, [Piece.Secondary(Secondary.mk_newline(Id.mk())), ...acc])
      | '\r' => go(i + 1, acc)
      | '#' =>
        /* A comment is one secondary, including its internal linebreaks. */
        let j = ref(i + 1);
        while (j^ < n && !Char.equal(gap.[j^], '#')) {
          incr(j);
        };
        if (j^ < n && Char.equal(gap.[j^], '#')) {
          let comment = String.sub(gap, ~pos=i, ~len=j^ - i + 1);
          if (String.contains(comment, '\r')) {
            raise(Mismatch);
          };
          go(
            j^ + 1,
            [Piece.Secondary(Secondary.mk(Id.mk(), comment)), ...acc],
          );
        } else {
          raise(Mismatch);
        };
      | _ => raise(Mismatch)
      };
    };
  go(0, []);
};

/* Materializes a projector trigger: gets the full trigger token
   ("^^livelit") and the zipped syntax it wraps, returns the projector
   piece — or None to bail. Passed in by callers (Triggers.invoked_projector)
   to keep FastParse below the action layer. */
type materialize = (string, Segment.t) => option(Piece.t);

/* Direct targets in one segment, in reverse source order. Nested triggers
   are grouped inside consume_trigger before the enclosing root is pinned. */
type target = (Id.t, Id.t);

/* A trigger acts like parentheses. Keep its pieces bare exactly when they
   already form a subtree. Ignore the gaps at its ends for the skel test,
   but keep them inside any new parentheses. */
let wrap_target = (tree, i, target) => {
  let solid = p => !Piece.is_secondary(p);
  switch (
    List.findi(target, ~f=(_, p) => solid(p)),
    List.findi(List.rev(target), ~f=(_, p) => solid(p)),
  ) {
  | (Some((a, first)), Some((b, _))) =>
    let range = (i + a, i + List.length(target) - b - 1);
    if (Skel.has_range(range, Lazy.force(tree))) {
      None;
    } else {
      /* A paste after an operand can turn unary minus into subtraction,
         or parentheses into application. Restore the standalone mold. */
      let target =
        switch (Piece.shapes(first)) {
        | Some((Concave(_), _)) =>
          Segment.remold(target, fst(Piece.sort(first)))
        | Some((Convex, _))
        | None => target
        };
      Some(Segment.parenthesize(target));
    };
  | _ => None
  };
};

/* Disjoint targets can share a skel. Consume the original indices
   in source order, keeping a reversed prefix. An unfinished paste
   context may have no skel. */
let group_targets = (~sort, targets, seg) =>
  switch (targets) {
  | [] => None
  | _ =>
    let index =
      List.foldi(seg, ~init=Id.Map.empty, ~f=(i, m, p) =>
        Id.Map.set(m, ~key=Piece.id(p), ~data=i)
      );
    let tree = lazy(Segment.skel(~sort, seg));
    let rec go = (changed, pos, rev, rest, todo) =>
      switch (todo) {
      | [] => changed ? Some(List.rev_append(rev, rest)) : None
      | [(first, last), ...todo] =>
        switch (Id.Map.find(index, first), Id.Map.find(index, last)) {
        | (Some(i), Some(j)) when pos <= i && i <= j =>
          let (before, target, after) =
            ListUtil.split_sublist(i - pos, j + 1 - pos, rest);
          let rev = List.rev_append(before, rev);
          switch (wrap_target(tree, i, target)) {
          | Some(p) => go(true, j + 1, [p, ...rev], after, todo)
          | None
          | exception (Skel.Nonconvex_segment | Failure(_)) =>
            go(changed, j + 1, List.rev_append(target, rev), after, todo)
          };
        | _ => go(changed, pos, rev, rest, todo)
        }
      };
    go(false, 0, [], seg, List.rev(targets));
  };

/* Weave the source's tokens and gaps into the printed scaffold.
   Whitespace is deliberately NEVER attached to terms on this path:
   gaps land positionally (before the next token; inside the child when
   that token is a closing shard), so MakeTerm's secondary-attachment
   policy remains the codebase's single implementation of "which term
   owns which whitespace" — a term-side copy here would have to be kept
   in agreement with it forever. (Not the zipper's zip/unzip.) */
let weave =
    (
      ~literal_triggers=false,
      ~dropped: Int.Set.t=Int.Set.empty,
      ~materialize: materialize,
      ~loading,
      ~collect_refractors: bool,
      tokens: list(tok),
      seg: Segment.t,
    )
    : (Segment.t, list((Id.t, string)), Int.Set.t, list(target)) => {
  let toks = Array.of_list(tokens);
  let idx = ref(0);
  /* Refractor triggers (^^probe/^^statics, optionally ^^kind_opt) consumed
     from the source: (target term id, verbatim trigger token). Accumulated
     alongside idx because both are written deep in weave_seg's recursion,
     and returned so callers never read parser state after the fact — the
     token is parsed back into a kind by Triggers.refractor_of_invoke_token,
     keeping FastParse below the action layer. */
  let refractors = ref([]);
  /* RETIREMENT LIST for the planned completion-provenance work (tiles
     retaining their source lexemes/shards, making print∘parse the
     identity on tokens). These token equivalences (and the hole_tiles
     printer setting) exist only because the menhir AST loses concrete
     syntax: atom spellings, optional tokens, display-flag ids. When
     provenance lands, each one deletes; if this list grows past a
     handful, flip priorities and land provenance first. Members: float
     spellings, label quoting, optional leading sum +, nullary f() vs
     f(()). */
  /* The printer quotes labels only when necessary; a source label may
     carry backticks the reprint drops. Source spelling lands. (The
     both-plain and both-quoted arms only see unequal spellings — equal
     tokens hit expect's primary equality — but comparing keeps this
     helper total on its own terms.) */
  let unquote = (s: string): option(string) =>
    String.length(s) >= 2
    && Char.equal(s.[0], '`')
    && Char.equal(s.[String.length(s) - 1], '`')
      ? Some(String.sub(s, ~pos=1, ~len=String.length(s) - 2)) : None;
  let label_equal_toks = (src: string, printed: string): bool =>
    switch (unquote(src), unquote(printed)) {
    | (Some(s), None) => String.equal(s, printed)
    | (None, Some(p)) => String.equal(src, p)
    | (None, None)
    | (Some(_), Some(_)) => String.equal(src, printed)
    };
  let trigger_kind = (trigger: string): option(Language.ProjectorKind.t) =>
    Option.bind(
      Token.of_projector_invoke_base(trigger),
      ~f=Language.ProjectorKind.of_name_opt,
    );
  /* A pin retains only options that select a renderer. Measure the
     spelling in the file even when the printer omitted its option. */
  let same_refractor = (src, printed) =>
    literal_triggers
    && Option.exists(trigger_kind(src), ~f=kind =>
         Language.ProjectorKind.is_refractor(kind)
         && trigger_kind(printed) == Some(kind)
       );
  /* Keep the source spelling whenever the printer chose an equivalent
     token, so later file positions still line up. */
  let expect = (text: string): (string, string) => {
    if (idx^ >= Array.length(toks)) {
      note(
        "segment expects '" ++ text ++ "' but source tokens are exhausted",
      );
      raise(Mismatch);
    };
    let t = toks[idx^];
    if (String.equal(t.text, text)
        || float_equal_toks(t.text, text)
        || label_equal_toks(t.text, text)
        || same_refractor(t.text, text)) {
      incr(idx);
      (t.gap, t.text);
    } else if (idx^
               + 1 < Array.length(toks)
               && String.equal(toks[idx^ + 1].gap, "")
               && String.equal(t.text ++ toks[idx^ + 1].text, text)) {
      /* the segment fuses adjacent source tokens into one (e.g. the
         empty list "[]" vs lexed "[", "]") — accept when gapless */
      idx := idx^ + 2;
      (t.gap, text);
    } else {
      note(
        "token "
        ++ string_of_int(idx^)
        ++ ": segment has '"
        ++ text
        ++ "', source has '"
        ++ t.text
        ++ "'",
      );
      raise(Mismatch);
    };
  };
  /* Fast-path half of the `¿` convention (MarkerParse is the
     recovering-parser half): markers become Grout directly in the weave. */
  let implicit_hole = Token.implicit_hole_marker;
  let concave_hole = Token.concave_hole_marker;
  let expect_hole = (): (string, string) => {
    if (idx^ >= Array.length(toks)) {
      note("segment expects a hole but source tokens are exhausted");
      raise(Mismatch);
    };
    let t = toks[idx^];
    if (String.equal(t.text, "?")
        || String.equal(t.text, implicit_hole)
        || String.equal(t.text, concave_hole)) {
      incr(idx);
      (t.gap, t.text);
    } else {
      note(
        "token "
        ++ string_of_int(idx^)
        ++ ": segment has a hole, source has '"
        ++ t.text
        ++ "'",
      );
      raise(Mismatch);
    };
  };
  let peek = (k: int): option(string) =>
    idx^ + k < Array.length(toks) ? Some(toks[idx^ + k].text) : None;
  /* Projector trigger in the source (^^kind( ... ) or ^^kind()): the menhir
     parse dropped it, so the segment holds the bare wrapped term (or a hole
     for an empty trigger). Consume the trigger tokens around the corresponding
     pieces and materialize the projector piece. The first unmatched `)` closes
     the trigger: inner parens are consumed symmetrically by the wrapped
     pieces. */
  let is_trigger_next = (): bool =>
    switch (peek(0), peek(1)) {
    | (Some(t), Some("(" | "()")) =>
      Option.is_some(Token.of_projector_invoke(t))
      && String.equal(toks[idx^ + 1].gap, "")
    | (Some(_), Some(_) | None)
    | (None, Some(_) | None) => false
    };
  /* Refractor triggers (^^probe / ^^statics) are decorations added
     through the zipper's refractor path, not projector pieces — bail so
     the typing parser's trigger machinery handles them. Unknown kinds
     answer None on both predicates. Token splits the ^^ prefix and the
     _opt suffix. */
  let trigger_is_refractor = (trigger: string): bool =>
    Option.exists(
      trigger_kind(trigger),
      ~f=Language.ProjectorKind.is_refractor,
    );
  let trigger_is_projector = (trigger: string): bool =>
    Option.exists(trigger_kind(trigger), ~f=kind =>
      !Language.ProjectorKind.is_refractor(kind)
    );
  /* An empty trigger (`^^probe()` or `^^probe( )`) expands to a Grout hole
     in the editor, whose measured width would be 1 column. When measuring file
     positions, represent its parens directly with the hole's id so the hole
     stays locatable and the trigger has its exact width in the file. */
  let empty_paren_tile = (~id: Id.t, close_gap: option(string)): Piece.t =>
    switch (close_gap) {
    | None =>
      Piece.Tile({
        id,
        form: Form.Compound(ApEmpty),
        sort: Sort.Exp,
        shards: [0],
        children: [],
      })
    | Some(gap) =>
      Piece.Tile({
        id,
        form: Form.Compound(Ap),
        sort: Sort.Exp,
        shards: [0, 1],
        children: [gap_pieces(gap)],
      })
    };
  let single_grout = (seg: Segment.t): option(Grout.t) =>
    switch (List.filter(seg, ~f=p => !Piece.is_secondary(p))) {
    | [Piece.Grout(g)] => Some(g)
    | []
    | [Piece.Tile(_) | Piece.Secondary(_) | Piece.Projector(_), ..._]
    | [Piece.Grout(_), _, ..._] => None
    };
  /* At file load the outer segment is remolded already. Inside a child,
     a type sum or tuple extension can straddle an ascription, as in
     (1 : A + B) and (a:A ... b). Paste settles children later. */
  let annotation = ref(`Absent);
  let operator = () =>
    if (annotation^ == `Seen) {
      annotation := `Ambiguous;
    };
  let weave_child = (sort, read) => {
    let outer = annotation^;
    annotation := `Absent;
    let (child, rest) = read();
    let child =
      annotation^ == `Ambiguous ? Segment.remold(child, sort()) : child;
    annotation := outer;
    (child, rest);
  };
  let rec weave_seg = (~sort, ~inside_trigger=false, targets, seg: Segment.t) => {
    /* A flat segment, such as a long list in a module member, can have
       many more pieces than fit on the JS stack. Consume tokens in order,
       recursing on the stack only to enter a child. */
    let rec loop = (acc, seg: Segment.t) =>
      if (inside_trigger && peek(0) == Some(")")) {
        (List.rev(acc), seg);
      } else {
        switch (seg) {
        /* Expanded segments carry whitespace from earlier passes, while
           gaps come from the source tokens. Drop secondaries first so
           weave_trigger and literal_triggers see the next real piece. */
        | [Secondary(_), ...rest] => loop(acc, rest)
        | []
        | [Tile(_) | Grout(_) | Projector(_), ..._] =>
          switch (weave_trigger(targets, seg)) {
          | Some((head, rest)) => loop(List.rev_append(head, acc), rest)
          | None =>
            switch (seg) {
            | [] => (List.rev(acc), [])
            | [
                Tile({ form: Form.Compound(Parens), children: [child], _ }),
                ...rest,
              ]
                when literal_triggers && is_trigger_next() =>
              /* For file positions, the kept invocation starts here (dropped
                 triggers were already consumed above). Only the editor added
                 these grouping parens; written ones start with "(" in the
                 source. */
              loop(acc, child @ rest)
            | [Tile(pt), ...rest]
                when
                  Tile.has_label(pt, ["+"])
                  && Tile.mold(pt).out == Sort.Typ
                  && peek(0) != Some("+") =>
              /* the printer emits a leading + on sums; the source may not have
                 one (both spellings read as the same Sum) — skip the piece */
              loop(acc, rest)
            | [Tile(t), ..._] as seg
                when
                  Tile.mold(t).out == Sort.Typ
                  && !Tile.has_label(t, ["+"])
                  && peek(0) == Some("+") =>
              /* the mirror case: the source spells the optional leading + on a
                 sum the printer omitted (menhir terms lose the leading-plus id
                 evidence this branch's printer reads) — land the prefix tile
                 the typing parser would make. An inserted prefix may follow
                 another plus. Let the same remolding as typing settle it. */
              let (gap, _) = expect("+");
              if (loading) {
                annotation := `Ambiguous;
              };
              let plus =
                Piece.mk_tile((Form.Compound(SumSingle), Sort.Typ), []);
              loop([plus, ...List.rev_append(gap_pieces(gap), acc)], seg);
            | [p, ...rest] =>
              loop(List.rev_append(weave_piece(p), acc), rest)
            }
          }
        };
      };
    let (woven, rest) = loop([], seg);
    let grouped =
      List.is_empty(targets^)
        ? woven
        : group_targets(~sort=sort(), targets^, woven)
          |> Option.value(~default=woven);
    (grouped, rest);
  }
  /* Trigger at the head of a segment, possibly inside another trigger.
     Returns the pieces the trigger contributes and the segment left over;
     None when the next source token is not a trigger this parse handles. */
  and weave_trigger =
      (targets, seg: Segment.t): option((list(Piece.t), Segment.t)) =>
    switch (seg) {
    | [] => None
    | [_, ..._] when !is_trigger_next() => None
    | [_, ..._] when literal_triggers && Set.mem(dropped, idx^) =>
      /* The collecting weave dropped this trigger because a later one
         pinned the same root. Measure it from the file, keeping the
         operand IDs. */
      let (_, gap, invocation, rest) = consume_trigger(seg);
      Some((gap_pieces(gap) @ invocation, rest));
    | [_, ..._] when literal_triggers => None
    | [_, ..._]
        when collect_refractors && trigger_is_refractor(toks[idx^].text) =>
      /* refractor decoration: consume the trigger, splice the wrapped
         pieces bare, and record the target and token index for pin
         deduplication at the end of weave */
      let tok_idx = idx^;
      let (trigger, trig_gap, inner, rest) = consume_trigger(seg);
      targets :=
        [
          (Piece.id(List.hd_exn(inner)), Piece.id(List.last_exn(inner))),
          ...targets^,
        ];
      refractors :=
        [
          (Segment.root_id(Segment.skel(inner), inner), trigger, tok_idx),
          ...refractors^,
        ];
      Some((gap_pieces(trig_gap) @ inner, rest));
    | [_, ..._] when trigger_is_projector(toks[idx^].text) =>
      let (trigger, trig_gap, inner, rest) = consume_trigger(seg);
      /* Turning a type hole into grout removes its sort. A projector
         built from grout alone would wrap an expression hole. Let the
         editor mold the hole in its enclosing type before folding it. */
      if (switch (seg) {
          | [Tile(t), ..._] =>
            t.sort == Sort.Typ
            && Tile.is_explicit_hole(t)
            && List.for_all(inner, ~f=p =>
                 Piece.is_grout(p) || Piece.is_secondary(p)
               )
          | []
          | [_, ..._] => false
          }) {
        note("a projected type hole needs its enclosing sort");
        raise(Mismatch);
      };
      switch (materialize(trigger, inner)) {
      | Some(proj) => Some((gap_pieces(trig_gap) @ [proj], rest))
      | None =>
        note("trigger '" ++ trigger ++ "' could not materialize");
        raise(Mismatch);
      };
    | [_, ..._] => None
    }
  and weave_piece = (p: Piece.t): list(Piece.t) =>
    switch (p) {
    /* PreserveExact with empty annotations emits no secondaries; drop
       defensively if any appear. */
    | Secondary(_) => []
    | Grout(g) =>
      /* residual structural grout: either hole spelling is acceptable */
      let (gap, _) = expect_hole();
      gap_pieces(gap) @ [Piece.Grout(g)];
    | Tile({ children: [[Tile(unit_tile)]], _ } as ap_tile)
        when
          Tile.is_paren_shaped(ap_tile)
          && Tile.is_empty_tuple_shaped(unit_tile)
          && peek(0) == Some("()") =>
      /* nullary ap: the term prints f(()) (the nullary flag id is lost
         to fresh annotations); the source spells f() — land the POSTFIX
         empty-ap tile (operand-molded unit would read as juxtaposition) */
      let (gap, _) = expect("()");
      /* A module binder also takes a pattern here. The sort is
         that of the application, not that of its argument. */
      let sort = Tile.mold(ap_tile).out;
      let ap = Piece.mk_tile((Form.Compound(ApEmpty), sort), []);
      gap_pieces(gap) @ [ap];
    | Tile({ form: Form.Compound(Ap), children: [child], _ })
        when
          literal_triggers
          && (
            peek(0) == Some("()")
            || peek(0) == Some("(")
            && peek(1) == Some(")")
          )
          && Option.is_some(single_grout(child)) =>
      /* Empty trigger (`^^probe()` or `^^probe( )`) whose hole was expanded
         into `^^probe(¿)`. Measure the source parens directly under the hole's
         id instead of adding a 1-column Grout. */
      let g = Option.value_exn(single_grout(child));
      if (peek(0) == Some("()")) {
        let (gap, _) = expect("()");
        gap_pieces(gap) @ [empty_paren_tile(~id=g.id, None)];
      } else {
        let (open_gap, _) = expect("(");
        let (close_gap, _) = expect(")");
        gap_pieces(open_gap)
        @ [empty_paren_tile(~id=g.id, Some(close_gap))];
      };
    | Tile(t) when Tile.is_explicit_hole(t) =>
      /* source `?` keeps the explicit tile; `¿` means implicit Grout */
      let (gap, tok) = expect_hole();
      gap_pieces(gap)
      @ [
        String.equal(tok, implicit_hole)
          ? Piece.Grout(Grout.mk(~id=t.id, Convex)) : Piece.Tile(t),
      ];
    | Projector(_) => raise(Mismatch)
    | Tile(t) =>
      if (!Tile.is_complete(t)) {
        raise(Mismatch);
      };
      if (loading) {
        switch (t.form, t.sort) {
        | (Compound(TypeAsc), _) when annotation^ == `Absent =>
          annotation := `Seen
        | (Compound(Plus | SumSingle), Typ)
        | (Compound(TupleExtension), _) => operator()
        /* Only these operators can disagree with Menhir about the end of the
           type. One added to the grammar that does too fails the test "every
           operator after a type in brackets" (Test_TypingOrder). */
        | _ => ()
        };
      };
      let label = Tile.label(t);
      let (gap0, tok0) = expect(List.hd_exn(label));
      let (children, label_rev) =
        List.fold2_exn(
          ~f=
            ((children_acc, label_acc), label_tok, child_seg) => {
              /* each child sits between consecutive shards; the gap
                 before the closing token belongs inside the child */
              let sort = () =>
                Mold.child_sort(Tile.mold(t), List.length(children_acc));
              let (child, (gap, tok)) =
                weave_child(
                  sort,
                  () => {
                    let (child, _) = weave_seg(~sort, ref([]), child_seg);
                    (child, expect(label_tok));
                  },
                );
              /* Menhir has already grouped the next line into the
                 current member. A missing semicolon restarts the sort,
                 and can even split a form such as rec t -> t. Only
                 the editor has read those tokens at their new sort. */
              if (t.form == Compound(ModBody) && Segment.has_item_gap(child)) {
                note("line break at a missing item separator");
                raise(Mismatch);
              };
              (
                children_acc @ [child @ gap_pieces(gap)],
                [tok, ...label_acc],
              );
            },
          ~init=([], [tok0]),
          List.tl_exn(label),
          t.children,
        );
      /* expect's float/backtick equivalence can accept a source token
         that differs from the reference tile's label; the source text
         is what must land. Such mismatches arise only on single-token
         atoms, where reclassifying the source token at the tile's
         stored sort reproduces the tile's mold. */
      let src_label = List.rev(label_rev);
      let (form, sort) =
        src_label == label
          ? (t.form, t.sort) : Form.classify_label(t.sort, src_label);
      gap_pieces(gap0)
      @ [
        Piece.Tile({
          ...t,
          form,
          sort,
          children,
        }),
      ];
    }
  /* Trigger syntax ^^kind( ... ) or ^^kind(): consume the trigger token and
     its parens around the woven wrapped pieces. Shared by collecting,
     projectors and dropped triggers in literal_triggers mode; returns
     (trigger, gap before it, the woven pieces inside — or the full
     invocation when measuring a dropped trigger — and remaining segment).
     The first unmatched `)` closes the trigger: inner parens are consumed
     symmetrically by the wrapped pieces. */
  and consume_trigger =
      (seg: Segment.t): (string, string, Segment.t, Segment.t) => {
    let trigger = toks[idx^].text;
    let (trig_gap, _) = expect(trigger);
    let empty_body = (close_gap: option(string)) => {
      let gap = Option.value(close_gap, ~default="");
      if (literal_triggers) {
        switch (seg) {
        | [Grout(g), ...rest] => (
            trigger,
            trig_gap,
            [
              Piece.mk_tile(Form.classify_label(Exp, [trigger]), []),
              empty_paren_tile(~id=g.id, close_gap),
            ],
            rest,
          )
        | []
        | [Tile(_) | Secondary(_) | Projector(_), ..._] => raise(Mismatch)
        };
      } else {
        switch (seg) {
        | [Tile(t), ...rest] when Tile.is_explicit_hole(t) => (
            trigger,
            trig_gap,
            [Piece.Grout(Grout.mk(~id=t.id, Convex)), ...gap_pieces(gap)],
            rest,
          )
        | []
        | [Tile(_) | Grout(_) | Secondary(_) | Projector(_), ..._] =>
          raise(Mismatch)
        };
      };
    };
    if (peek(0) == Some("()")) {
      let (paren_gap, _) = expect("()");
      if (!String.equal(paren_gap, "")) {
        raise(Mismatch);
      };
      empty_body(None);
    } else {
      let (paren_gap, _) = expect("(");
      if (!String.equal(paren_gap, "")) {
        raise(
          Mismatch /* triggers are written ^^kind( adjacent */
        );
      };
      if (peek(0) == Some(")")) {
        let (close_gap, _) = expect(")");
        empty_body(Some(close_gap));
      } else {
        let (wrapped, rest) =
          weave_seg(
            ~sort=() => Sort.Exp,
            ~inside_trigger=true,
            ref([]),
            seg,
          );
        let (close_gap, _) = expect(")");
        let body = wrapped @ gap_pieces(close_gap);
        (
          trigger,
          trig_gap,
          literal_triggers ? Segment.invocation(trigger, body) : body,
          rest,
        );
      };
    };
  };
  let targets = ref([]);
  let (woven, _) = weave_seg(~sort=() => Sort.Exp, targets, seg);
  if (idx^ != Array.length(toks)) {
    note(
      "segment ended with "
      ++ string_of_int(Array.length(toks) - idx^)
      ++ " source tokens unconsumed (next: '"
      ++ toks[idx^].text
      ++ "')",
    );
    raise(Mismatch);
  };
  /* Apply pins in closing order (reverse of refractors^): when two target
     the same root id, the outer (later-closing) one survives and the inner
     one's token index is recorded as dropped so measurement never guesses. */
  let (_, surviving, dropped_refractors) =
    List.fold(
      refractors^,
      ~init=(Id.Set.empty, [], Int.Set.empty),
      ~f=((seen, kept, dropped), (id, trigger, tok_idx)) =>
      if (Id.Set.mem(seen, id)) {
        (seen, kept, Set.add(dropped, tok_idx));
      } else {
        (Id.Set.add(seen, id), [(id, trigger), ...kept], dropped);
      }
    );
  (woven, surviving, dropped_refractors, targets^);
};

/* After expanding pins, the tokens have their original IDs but a gap
   inside a trigger may have moved outside it, and dropped inner triggers
   are absent. Match the expanded tokens literally using the dropped trigger
   indices recorded during collection, and take the gaps from the file.
   Recovering parses need not match the lexer, in which case keep their best
   available positions. */
let with_source_gaps = (~dropped=Int.Set.empty, text, segment) =>
  switch (lex_with_gaps(StringUtil.unix_linebreaks(text))) {
  | None => segment
  | Some({ toks, trailing_gap, _ }) =>
    try({
      let (woven, _, _, _) =
        weave(
          ~literal_triggers=true,
          ~dropped,
          ~materialize=(_, _) => None,
          ~loading=false,
          ~collect_refractors=false,
          toks,
          segment,
        );
      woven @ gap_pieces(trailing_gap);
    }) {
    | Mismatch => segment
    }
  };

/* A successful fast parse: the woven segment plus the refractor triggers
   the weave consumed from the source. Each attempt builds its own, so a
   bailed attempt leaves nothing behind for the next one to inherit. */
type parsed = {
  segment: Segment.t,
  refractors: list((Id.t, string)),
  dropped_refractors: Int.Set.t,
  targets: list(target),
};

let attempt =
    (
      ~materialize: materialize,
      ~loading,
      ~collect_refractors: bool,
      text: string,
    )
    : option(parsed) =>
  switch (lex_with_gaps(text)) {
  | None => None
  | Some({ toks, trailing_gap, _ } as lexed) =>
    switch (term_of_lexed(lexed)) {
    | None => None
    | Some(term) =>
      switch (ExpToSegment.read_exp_to_segment(term)) {
      | exception _ => None
      | seg =>
        switch (weave(~materialize, ~loading, ~collect_refractors, toks, seg)) {
        | exception _ => None
        | (woven, refractors, dropped_refractors, targets) =>
          Some({
            segment: woven @ gap_pieces(trailing_gap),
            refractors,
            dropped_refractors,
            targets,
          })
        }
      }
    }
  };

/* `seg` as typing its text at `place`, from left to right, would give it, or
   None if that has other tokens or forms. Typed, a character joins the token
   before it if the two can be one: `in^x` is a name, and two to Menhir.
   What a token opens is asked of the function that typing asks, so a `let` in a
   signature opens a signature's; Menhir takes a word that it does not know for a
   variable, as the derivations' `of_prop`.
   Nor may there be a token that typing never makes.
   What a symbol is where, remolding says: Menhir has another `+` in
   `(1 : A + B)`. */
let as_typed =
    (~place: Form.Expansion.place, seg: Segment.t): option(Segment.t) => {
  open OptUtil.Syntax;
  /* `before` is the token that the next one would stand against, if any; and
     `place.local` what comes after the last tile, as in Relatives.sort */
  let rec go =
          ((before, place: Form.Expansion.place), seg: Segment.t)
          : option((option(Token.t), Form.Expansion.place)) =>
    List.fold(
      seg,
      ~init=Some((before, place)),
      ~f=(state, p) => {
        let* (before, place) = state;
        switch (p) {
        | Piece.Secondary(_)
        | Grout(_)
        | Projector(_) => Some((None, place))
        | Tile(t) =>
          let shard = (before, i) => {
            let token = Tile.token(t, i);
            let is_token =
              Tile.arity(t) > 1 || Form.is_potential_token(token);
            let fused =
              Option.exists(before, ~f=prev =>
                SpaceNormalize.joins(prev, token)
              );
            fused || !is_token || i == 0 && !Segment.opens_as_typed(place, t)
              ? None : Some(Some(token));
          };
          let+ (before, _) =
            Aba.mk(t.shards, t.children)
            |> Aba.fold_left(
                 i => {
                   let+ before = shard(before, i);
                   (before, i);
                 },
                 (state, child, i) => {
                   let* (before, last) = state;
                   let* (before, _) =
                     go(
                       (
                         before,
                         Segment.place_inside(
                           ~in_case=place.in_case,
                           t,
                           last,
                         ),
                       ),
                       child,
                     );
                   let+ before = shard(before, i);
                   (before, i);
                 },
               );
          let local = Segment.next_sort(place.local, t);
          (
            before,
            Sort.equal(local, place.local)
              ? place
              : {
                ...place,
                local,
              },
          );
        };
      },
    );
  let seg = Segment.settle(~was=[], seg, place.local);
  switch (go((None, place), seg)) {
  | Some(_) => Some(seg)
  | None =>
    note("typed, it has other tokens");
    None;
  };
};

/* Binding-chain fragments (agent insert convention: "let y = 2 in") are
   not complete programs; complete with a hole, then strip exactly the
   space+grout we appended. */
let strip_appended_hole = (seg: Segment.t): option(Segment.t) =>
  switch (List.rev(seg)) {
  | [Piece.Tile(qt), Piece.Secondary(sp), ...rest]
      when Tile.is_explicit_hole(qt) && Secondary.is_space(sp) =>
    Some(List.rev(rest))
  | _ => None
  };

/* Full result: the segment plus the refractor triggers the weave consumed.
   Only callers that re-pin those triggers (text-slide loading, paste) need
   this; everything else takes of_text below. Error carries the bail
   reason (the most specific note the attempt recorded), so result-based
   callers never read the bail_note ref. */
let parsed_of_text =
    (
      ~materialize: materialize=(_, _) => None,
      ~loading=false,
      ~collect_refractors: bool=false,
      ~root: Sort.t,
      text: string,
    )
    : result(parsed, string) => {
  bail_note := None;
  let text = StringUtil.unix_linebreaks(text);
  let attempt = attempt(~loading, ~collect_refractors);
  let fail = (): result(parsed, string) =>
    Error(Option.value(bail_note^, ~default="no note"));
  if (root == Sort.Mod) {
    /* Module-member chunks (update_binding_clause on a member): parse
       as a braced module body, then unwrap the brace tile. Chunks with
       spliced separators (leading/trailing ;) fail the wrap parse and
       fall back — they are small. */
    switch (attempt(~materialize, "{" ++ String.strip(text) ++ "}")) {
    | Some(
        {
          segment: [Tile({ children: [inner], _ } as bt)],
          dropped_refractors,
          _,
        } as parsed,
      )
        when Tile.has_label(bt, ["{", "}"]) =>
      Ok({
        ...parsed,
        segment: inner,
        dropped_refractors:
          Set.map((module Int), dropped_refractors, ~f=i => i - 1),
      })
    | _ =>
      /* keep the attempt's own note when it bailed; the generic wrap
         message only describes a successful parse of the wrong shape */
      if (Option.is_none(bail_note^)) {
        note("mod-root wrap did not yield a single module body");
      };
      fail();
    };
  } else if (root != Sort.Exp) {
    note("root sort is not fast-parseable (Exp and Mod only)");
    fail();
  } else {
    switch (attempt(~materialize, text)) {
    | Some(p) => Ok(p)
    | None =>
      /* keep the first attempt's bail note: the retry's failure mode
         (usually "menhir: parse error on text + ?") is less telling */
      let first_note = bail_note^;
      switch (attempt(~materialize, text ++ " ?")) {
      | Some(p) =>
        switch (strip_appended_hole(p.segment)) {
        | Some(segment) =>
          Ok({
            ...p,
            segment,
          })
        | None =>
          bail_note := first_note;
          fail();
        }
      | None =>
        bail_note := first_note;
        fail();
      };
    };
  };
};

let of_text =
    (
      ~materialize: materialize=(_, _) => None,
      ~collect_refractors: bool=false,
      ~root: Sort.t,
      text: string,
    )
    : option(Segment.t) =>
  switch (parsed_of_text(~materialize, ~collect_refractors, ~root, text)) {
  | Ok(p) => Some(p.segment)
  | Error(_) => None
  };
