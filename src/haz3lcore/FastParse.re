open Util;
open Poly;

/* Linear-time text→segment for agent chunk inserts.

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
   the source's own; MakeTerm re-reads the segment as usual, and the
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
    let token = MenhirParser.Lexer.token(lexbuf);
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

/* Weave the source's tokens and gaps into the printed scaffold.
   Whitespace is deliberately NEVER attached to terms on this path:
   gaps land positionally (before the next token; inside the child when
   that token is a closing shard), so MakeTerm's secondary-attachment
   policy remains the codebase's single implementation of "which term
   owns which whitespace" — a term-side copy here would have to be kept
   in agreement with it forever. (Not the zipper's zip/unzip.) */
let weave =
    (
      ~materialize: materialize,
      ~loading,
      ~collect_refractors: bool,
      tokens: list(tok),
      seg: Segment.t,
    )
    : (Segment.t, list((Id.t, string))) => {
  let toks = Array.of_list(tokens);
  let idx = ref(0);
  /* Refractor triggers (^^probe/^^statics, optionally ^^kind_opt) consumed
     from the source: (target term id, verbatim trigger token, grouping). Accumulated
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
  /* Returns (gap before the token, the SOURCE spelling that matched).
     The source spelling is what must land in the zipped piece: it equals
     the segment's token except through the float-equivalence accept. */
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
        || label_equal_toks(t.text, text)) {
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
  /* Projector trigger in the source (^^kind( ... )): the menhir parse
     dropped it, so the segment holds the bare wrapped term. Consume the
     trigger tokens around the corresponding pieces and materialize the
     projector piece. The first unmatched `)` closes the trigger: inner
     parens are consumed symmetrically by the wrapped pieces. */
  let is_trigger_next = (): bool =>
    switch (peek(0), peek(1)) {
    | (Some(t), Some("(")) => Option.is_some(Token.of_projector_invoke(t))
    | _ => false
    };
  /* Refractor triggers (^^probe / ^^statics) are decorations added
     through the zipper's refractor path, not projector pieces — bail so
     the typing parser's trigger machinery handles them. Unknown kinds
     answer None on both predicates. Token splits the ^^ prefix and the
     _opt suffix. */
  let trigger_kind = (trigger: string): option(Language.ProjectorKind.t) =>
    Option.bind(
      Token.of_projector_invoke_base(trigger),
      ~f=Language.ProjectorKind.of_name_opt,
    );
  let trigger_is_refractor = (trigger: string): bool =>
    Option.exists(
      trigger_kind(trigger),
      ~f=Language.ProjectorKind.is_refractor,
    );
  let trigger_is_projector = (trigger: string): bool =>
    Option.exists(trigger_kind(trigger), ~f=kind =>
      !Language.ProjectorKind.is_refractor(kind)
    );
  /* Remolding looks past grout. If the following tile can take the
     opposite shape on its left, loading can erase the written hole:
     `¿(x)` becomes `(x)`, `x ⧖ (y)` becomes a call, and `t` can start a
     delimiter. Let MarkerParse keep the marker until after molding. */
  let ambiguous_after_marker = t =>
    idx^ > 0
    && {
      let prev = toks[idx^ - 1].text;
      (String.equal(prev, implicit_hole) || String.equal(prev, concave_hole))
      && List.exists(Form.base_molds(Tile.label(t)), ~f=mold =>
           Nib.Shape.fits(
             fst(Tile.shapes(t)),
             fst(Mold.nib_shapes(~index=0, mold)),
           )
         );
    };
  /* At file load the outer segment is remolded already. Inside a child,
     a type sum or tuple extension can straddle an ascription, as in
     (1 : A + B) and (a:A ... b). Paste settles children later, but neither
     pass goes inside a projector once it has been materialized. */
  let annotation = ref(`Absent);
  let in_projector = ref(false);
  let operator = () =>
    if (annotation^ == `Seen) {
      annotation := `Ambiguous;
    };
  let weave_child = (~projector=false, sort, read) => {
    let outer = annotation^;
    let nested = in_projector^;
    annotation := `Absent;
    in_projector := nested || projector;
    let (child, rest) = read();
    let child =
      if (annotation^ == `Ambiguous) {
        let child = Segment.remold(child, sort(child));
        /* A leading sum sign that becomes addition needs a left operand. */
        in_projector^
          ? Segment.regrout(Nib.Shape.(concave(), concave()), child) : child;
      } else {
        child;
      };
    annotation := outer;
    in_projector := nested;
    (child, rest);
  };
  /* A flat list may have thousands of pieces. Consume tokens from the
     left, keeping the woven prefix in reverse as in consume_trigger. */
  let rec weave_seg = (~acc=[], seg: Segment.t): Segment.t => {
    switch (weave_trigger(seg)) {
    | Some((head, rest)) => weave_seg(~acc=List.rev_append(head, acc), rest)
    | None =>
      switch (seg) {
      | [] => List.rev(acc)
      | [Tile(pt), ...rest]
          when
            Tile.has_label(pt, ["+"])
            && Tile.mold(pt).out == Sort.Typ
            && peek(0) != Some("+") =>
        /* the printer emits a leading + on sums; the source may not have
           one (both spellings read as the same Sum) — skip the piece */
        weave_seg(~acc, rest)
      | [Tile(t), ..._] as seg
          when
            Tile.mold(t).out == Sort.Typ
            && !Tile.has_label(t, ["+"])
            && peek(0) == Some("+") =>
        /* the mirror case: the source spells the optional leading + on a
           sum the printer omitted (menhir terms lose the leading-plus id
           evidence this branch's printer reads) — land the prefix tile
           the typing parser would make */
        /* Let the usual tile path check the marker before this + too.
           Remolding an annotation could otherwise swallow its hole. */
        weave_seg(
          ~acc,
          [
            Piece.mk_tile((Form.Compound(SumSingle), Sort.Typ), []),
            ...seg,
          ],
        )
      | [Tile(t), ..._] when ambiguous_after_marker(t) =>
        note("ambiguous tile after a hole marker");
        raise(Mismatch);
      | [Tile({ children: [[Tile(unit_tile)]], _ } as ap_tile), ...rest]
          when
            Tile.is_paren_shaped(ap_tile)
            && Tile.is_empty_tuple_shaped(unit_tile)
            && peek(0) == Some("()") =>
        /* nullary ap: the term prints f(()) (the nullary flag id is lost
           to fresh annotations); the source spells f() — land the POSTFIX
           empty-ap tile (operand-molded unit would read as juxtaposition) */
        let (gap, _) = expect("()");
        let sort = Tile.mold(unit_tile).out == Sort.Pat ? Sort.Pat : Sort.Exp;
        let ap = Piece.mk_tile((Form.Compound(ApEmpty), sort), []);
        weave_seg(
          ~acc=[ap, ...List.rev_append(gap_pieces(gap), acc)],
          rest,
        );
      | [p, ...rest] =>
        weave_seg(~acc=List.rev_append(weave_piece(p), acc), rest)
      }
    };
  }
  /* Trigger at the head of a segment, shared by weave_seg and by the
     grab inside consume_trigger — so triggers nest (^^probe(^^slider(1))).
     Returns the pieces the trigger contributes and the segment left over;
     None when the next source token is not a trigger this parse handles. */
  and weave_trigger = (seg: Segment.t): option((list(Piece.t), Segment.t)) =>
    switch (seg) {
    | [] => None
    | [_, ..._] when !is_trigger_next() => None
    | [_, ..._]
        when collect_refractors && trigger_is_refractor(toks[idx^].text) =>
      /* Use the same grouping and target as typed invocations. */
      let (trigger, trig_gap, inner, rest) = consume_trigger(seg);
      let (id, inner) = Segment.probe_argument(~loading, inner);
      refractors := [(id, trigger), ...refractors^];
      Some((gap_pieces(trig_gap) @ inner, rest));
    | [_, ..._] when trigger_is_projector(toks[idx^].text) =>
      let (trigger, trig_gap, inner, rest) =
        consume_trigger(~projector=true, seg);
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
      if (loading || in_projector^) {
        switch (t.form, t.sort) {
        | (Compound(TypeAsc), _) when annotation^ == `Absent =>
          annotation := `Seen
        | (Compound(Plus | SumSingle), Typ)
        | (Compound(TupleExtension), _) => operator()
        /* Only these operators can disagree with Menhir about the end of the type. */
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
              let (child, (gap, tok)) =
                weave_child(
                  _ =>
                    Mold.child_sort(
                      Tile.mold(t),
                      List.length(children_acc),
                    ),
                  () => {
                    let child = weave_seg(child_seg);
                    (child, expect(label_tok));
                  },
                );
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
  /* Trigger syntax ^^kind( ... ): consume the trigger token and its
     parens around the woven wrapped pieces. Shared by the refractor and
     projector arms of weave_seg; returns (trigger, gap before it, the
     woven pieces inside the parens incl. the closing gap, remaining
     segment). The first unmatched `)` closes the trigger: inner parens
     are consumed symmetrically by the wrapped pieces. */
  and consume_trigger =
      (~projector=false, seg: Segment.t)
      : (string, string, Segment.t, Segment.t) => {
    let trigger = toks[idx^].text;
    let (trig_gap, _) = expect(trigger);
    let (paren_gap, _) = expect("(");
    if (!String.equal(paren_gap, "")) {
      raise(
        Mismatch /* triggers are written ^^kind( adjacent */
      );
    };
    let rec grab = (ps: Segment.t, acc: Segment.t) =>
      if (peek(0) == Some(")")) {
        (List.rev(acc), ps);
      } else {
        switch (weave_trigger(ps)) {
        | Some((head, rest)) => grab(rest, List.rev(head) @ acc)
        | None =>
          switch (ps) {
          | [] => raise(Mismatch)
          | [q, ...qs] => grab(qs, List.rev(weave_piece(q)) @ acc)
          }
        };
      };
    /* A probe decorates the surrounding segment. Only a projector
       encloses a separate child, with its own root sort. */
    let (wrapped, rest) =
      projector
        ? weave_child(
            ~projector=true,
            inner => Segment.sort_of(Segment.skel(inner), inner),
            () => grab(seg, []),
          )
        : grab(seg, []);
    let (close_gap, _) = expect(")");
    (trigger, trig_gap, wrapped @ gap_pieces(close_gap), rest);
  };
  let woven = weave_seg(seg);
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
  (woven, refractors^);
};

/* A successful fast parse: the woven segment plus the refractor triggers
   the weave consumed from the source. Each attempt builds its own, so a
   bailed attempt leaves nothing behind for the next one to inherit. */
type parsed = {
  segment: Segment.t,
  refractors: list((Id.t, string)),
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
  | Some({ toks, trailing_gap, for_menhir }) =>
    switch (MenhirParser.Interface.parse_lexed_program(for_menhir)) {
    | exception e =>
      note("menhir: " ++ Exn.to_string(e));
      None;
    | ast =>
      let term =
        Language.Grammar.map_exp_annotation(
          _ => Language.IdTagged.IdTag.fresh(),
          MenhirParser.Conversion.Exp.of_menhir_ast(ast),
        );
      let settings =
        ExpToSegment.Settings.{
          ...ExpToSegment.Settings.editable(~inline=true),
          secondary: PreserveExact,
          parenthesization: Structural,
          /* a source `?` lands as the explicit hole TILE; `¿` (the
             MarkerParse marker, lexed like ?) becomes Grout in zip */
          hole_tiles: true,
          show_implicit_quantifiers: true,
        };
      switch (ExpToSegment.exp_to_segment(~settings, term)) {
      | exception _ => None
      | seg =>
        switch (weave(~materialize, ~loading, ~collect_refractors, toks, seg)) {
        | exception _ => None
        | (woven, refractors) =>
          Some({
            segment: woven @ gap_pieces(trailing_gap),
            refractors,
          })
        }
      };
    }
  };

/* `seg` as typing its text at `place`, from left to right, would give it, or
   None if that has other tokens or forms. Typed, a character joins the token
   before it if the two can be one: `+-` in `1+-2` is one, and two to Menhir.
   What a token opens is asked of the function that typing asks, so a `let` in a
   signature opens a signature's; Menhir takes a word that it does not know for a
   variable, as the derivations' `of_prop`.
   Nor may there be a token that typing never makes.
   What a symbol is where, remolding says: Menhir has another `+` in
   `(1 : A + B)`. */
let as_typed =
    (~separate=false, ~place: Form.Expansion.place, seg: Segment.t)
    : option(Segment.t) => {
  open OptUtil.Syntax;
  /* Only complete parsed source may supply missing separators.
     A cached segment must still agree with its clipboard text. */
  let joined = ref(false);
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
          let mold = Tile.mold(t);
          let opens_the_same = token => {
            let (_, label, _) = Form.Expansion.typed(place, token);
            /* A complete expression is also a module member. With its
               `in` already present, a let need not open a ModLet. */
            List.equal(String.equal, label, Tile.label(t))
            || place.local == Mod
            && t.sort == Exp
            && Tile.is_complete(t)
            && Form.is_compound(Tile.label(t), place.local);
          };
          let shard = (before, i) => {
            let token = Tile.token(t, i);
            let is_token =
              Tile.arity(t) > 1 || Token.is_potential_token(token);
            let fused =
              Option.exists(before, ~f=prev =>
                SpaceNormalize.joins(prev, token)
              );
            if (fused) {
              joined := true;
            };
            fused
            && !separate
            || !is_token
            || i == 0
            && !opens_the_same(token)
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
                   let inside =
                     Form.Expansion.inside(place, t.form, mold, last);
                   let* (before, _) = go((before, inside), child);
                   let+ before = shard(before, i);
                   (before, i);
                 },
               );
          let local = Relatives.next_sort(place.local, t);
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
  | Some(_) => Some(joined^ ? SpaceNormalize.go(~only_joins=true, seg) : seg)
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
    | Some({
        segment: [Tile({ children: [inner], _ } as bt)],
        refractors,
      })
        when Tile.has_label(bt, ["{", "}"]) =>
      Ok({
        segment: inner,
        refractors,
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
