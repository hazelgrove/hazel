open Haz3lcore;
open Language;
open MenhirParser;

/* Loading and typing should agree except where typing expands a probe
   before its right neighbour exists. There the grammar gives the grouping
   and the trigger text gives the tokens the probe covers.

   A text has up to four readings: the editor's, the grammar's own term, what
   FastParse weaves of that and the text, and what loads. The properties below
   say how they agree. [broken] composes them, and the tables and the random
   texts at the end of the file are held to it. */

/* What the editor makes of a text, as it loads one with hole markers. */
let editor_zipper = (text: string): option(Zipper.t) =>
  MarkerParse.of_text(text, ~root=Exp);
let segment = Zipper.unselect_and_zip(~erase_buffer=true);
let read = (seg: Segment.t): Exp.t => MakeTerm.go(seg).term;

/* FastParse may give up after parsing, but handing Menhir the tokens
   already lexed must give exactly the same tree or error position. */
let parse = run =>
  switch (run()) {
  | ast => Ok(ast)
  | exception (Failure(why)) => Error(why)
  };

let check_lexed = (text, expected, tokens) => {
  let actual = parse(() => Interface.parse_lexed_program(tokens));
  if (!Result.equal(AST.equal_exp, String.equal, expected, actual)) {
    Alcotest.(check(result(testable(AST.pp_exp, AST.equal_exp), string)))(
      text,
      expected,
      actual,
    );
  };
};

let menhir_term = (text: string): option(Exp.t) => {
  let parsed = parse(() => Haz3lcore.FastParse.parse_program(text));
  Option.iter(FastParse.lex_with_gaps(text), ~f=lexed =>
    check_lexed(text, parsed, lexed.for_menhir)
  );
  switch (parsed) {
  | Ok(ast) =>
    Some(
      Conversion.Exp.of_menhir_ast(ast)
      |> Grammar.map_exp_annotation(_ => IdTagged.IdTag.fresh()),
    )
  | Error(_) => None
  };
};

/* Parentheses count. Projectors do not, as the grammar drops their triggers:
   [loads_the_text] looks at those. */
let same_term: (Exp.t, Exp.t) => bool =
  Equality.(
    equality({
      ...syntactic_settings,
      ignore_projectors: true,
    })
  ).
    exp;

let tokens_of = text => List.map(EditingPrelude.tokens_at(text), ~f=snd);

/* Line and display column (0-based) of byte offset `offset` in unix-normalized `text`. */
let point_at = (text: string, offset: int): Util.Point.t => {
  let prefix = String.prefix(text, offset);
  let lines = String.split(prefix, ~on='\n');
  {
    row: List.length(lines) - 1,
    col: Token.columns(List.last_exn(lines)),
  };
};

let is_known_trigger = (token: string): bool =>
  Token.is_projector_invoke(token) || Triggers.is_refractor_trigger(token);

/* Non-trigger, non-implicit-hole tokens of `text` with their direct
   character positions. All trigger wrappers (both kept and dropped) are
   stripped, leaving the tokens that stand in the loaded zipper. */
let source_tokens = (text: string): list((Util.Point.t, string)) => {
  let text = Util.StringUtil.unix_linebreaks(text);
  let rec go = (stack, tokens) =>
    switch (tokens) {
    | [(off, token), (paren_off, "()"), ...rest]
        when
          is_known_trigger(token) && paren_off == off + String.length(token) =>
      go(stack, rest)
    | [(off, token), (paren_off, "("), ...rest]
        when
          is_known_trigger(token) && paren_off == off + String.length(token) =>
      go([true, ...stack], rest)
    | [(off, "("), ...rest] => [
        (point_at(text, off), "("),
        ...go([false, ...stack], rest),
      ]
    | [(off, ")"), ...rest] =>
      switch (stack) {
      | [true, ...stack] => go(stack, rest)
      | [false, ...stack] => [
          (point_at(text, off), ")"),
          ...go(stack, rest),
        ]
      | [] => [(point_at(text, off), ")"), ...go([], rest)]
      }
    | [(_, token), ...rest]
        when
          Token.is_implicit_hole_marker(token)
          || Token.is_concave_hole_marker(token) =>
      go(stack, rest)
    | [(off, token), ...rest] => [
        (point_at(text, off), token),
        ...go(stack, rest),
      ]
    | [] => []
    };
  go([], EditingPrelude.tokens_at(text));
};

/* Reported (origin, token) for every tile shard in `seg`, skipping only
   editor-added grouping parentheses that were unwrapped for measurement,
   and checking that every Grout piece stays present in `measured.grout`. */
let rec reported_tokens =
        (measured: Measured.t, seg: Segment.t)
        : option(list((Util.Point.t, string))) => {
  open Util.OptUtil.Syntax;
  let piece = (p: Piece.t) =>
    switch (p) {
    | Secondary(_) => Some([])
    | Grout(g) => Id.Map.mem(measured.grout, g.id) ? Some([]) : None
    | Projector(pr) =>
      reported_tokens(measured, Piece.unparenthesize(pr.syntax))
    | Tile(t) =>
      switch (Id.Map.find(measured.tiles, t.id)) {
      | None =>
        switch (t.form, t.children) {
        | (Form.Compound(Parens), [child]) =>
          reported_tokens(measured, child)
        /* Only editor-added grouping parentheses may be absent from
           measured.tiles; any other form or arity is a lost real tile. */
        | _ => None
        }
      | Some(shards) =>
        let shard_point = i =>
          List.Assoc.find(shards, i, ~equal=Int.equal)
          |> Option.map(~f=(m: Measured.measurement) => m.origin);
        Util.Aba.mk(t.shards, t.children)
        |> Util.Aba.fold_left(
             i => {
               let+ pt = shard_point(i);
               [(pt, Tile.token(t, i))];
             },
             (acc, child, i) => {
               let* acc = acc;
               let* child_toks = reported_tokens(measured, child);
               let+ pt = shard_point(i);
               acc @ child_toks @ [(pt, Tile.token(t, i))];
             },
           );
      }
    };
  let+ parts = List.map(seg, ~f=piece) |> Option.all;
  List.concat(parts);
};

let rec token_positions_match = (reported, expected) =>
  switch (reported, expected) {
  | ([], []) => true
  | ([(rp, rt), ...rs], [(ep, et), ...es])
      when Util.Point.equals(rp, ep) && String.equal(rt, et) =>
    token_positions_match(rs, es)
  | ([(rp, rt), ...rs], [(ep, et1), (_, et2), ...es])
      when Util.Point.equals(rp, ep) && String.equal(rt, et1 ++ et2) =>
    token_positions_match(rs, es)
  | ([], [_, ..._])
  | ([_, ..._], [])
  | ([_, ..._], [_, ..._]) => false
  };

/* THE PROPERTIES */

/* The position reported for every term's tokens equals their place in the
   source text, whatever marks stand around them. */
let positions_match_source = (~grouping_parens, ~text, ~loaded) => {
  let measured =
    PersistentZipper.source_positions(~grouping_parens, text, loaded);
  switch (reported_tokens(measured, segment(loaded))) {
  | Some(reported) => token_positions_match(reported, source_tokens(text))
  | None => false
  };
};

/* Same position law on the slow parser (MarkerParse.of_text), used when
   FastParse rejects an incomplete or unparseable program. */
let slow_positions_match_source = (text: string) =>
  Result.is_error(PersistentZipper.fast_load(~root=Exp, text))
  && (
    switch (MarkerParse.of_text(~root=Exp, text)) {
    | Some(typed) =>
      positions_match_source(
        ~grouping_parens=Id.Set.empty,
        ~text,
        ~loaded=typed,
      )
    | None => false
    }
  );

/* What loads is the program that the editor makes of the text. */
let loads_the_program = (~loaded, ~editor) =>
  same_term(read(segment(editor)), read(segment(loaded)));

/* What loads prints as what the editor makes of the text prints: with every
   token as it is spelled, blank, comment, probe and projector. */
let loads_the_text = (~loaded, ~editor) => {
  /* Only where an empty `¿` stands between blanks may differ. */
  let text = z =>
    MarkerParse.to_text(z)
    |> String.substr_replace_all(
         ~pattern=Token.implicit_hole_marker,
         ~with_="",
       );
  String.equal(
    text(loaded),
    text(Zipper.remold_regrout(Left, ~root=Exp, editor)),
  );
};

/* What FastParse weaves is that program already, before loading molds it. Of a
   text that parses only with a hole after it, the last operand is not there
   yet. */
let weaves_the_program = (~woven, ~editor) =>
  same_term(read(segment(editor)), read(woven));

/* The grammar's own term is the program that the editor makes of the text. */
let parses_the_program = (~term, ~editor) =>
  same_term(read(segment(editor)), term);

/* The editor's reader keeps every character of the text, a tab as a space and
   each kind of line end as `\n`, and adds only holes. */
let editor_keeps_the_text = (~text, ~editor) => {
  let is_hole = c =>
    Token.is_implicit_hole_marker(c) || Token.is_concave_hole_marker(c);
  let rec keeps = (written, printed) =>
    switch (written, printed) {
    | ([w, ...written], [p, ...printed])
        when
          String.equal(w, p)
          || String.equal(w, "\t")
          && String.equal(p, Token.space) =>
      keeps(written, printed)
    | (_, [p, ...printed]) when is_hole(p) => keeps(written, printed)
    | ([], []) => true
    | _ => false
    };
  keeps(
    Token.to_list(Util.StringUtil.unix_linebreaks(text)),
    Token.to_list(MarkerParse.to_text(editor)),
  );
};

/* THE EXCEPTIONS, each to one property, and only at the places it names. */

/* `parses_the_program`, at a `⧖` that stands after a `:` or among the members
   of a `{`, in the same brackets: the editor has the hole around the whole
   pattern in `fun x : A ⧖ B -> 1`, or two members in `{ let x = 1 ⧖ A }`. The
   grammar has it inside. FastParse makes the same tokens of both, so what loads
   is right. */
let hole_after_a_type_or_in_braces = (text: string): bool => {
  /* For each bracket around the token, whether a `⧖` there is such a one. */
  let rec go = (around, tokens) =>
    switch (around, tokens) {
    | (_, ["(" | "[", ...rest]) => go([false, ...around], rest)
    | (_, ["{", ...rest]) => go([true, ...around], rest)
    | ([_, ...[_, ..._] as around], [")" | "]" | "}", ...rest]) =>
      go(around, rest)
    | ([_, ...around], [":", ...rest]) => go([true, ...around], rest)
    | ([true, ..._], [token, ..._])
        when Token.is_concave_hole_marker(token) =>
      true
    | (_, [_, ...rest]) => go(around, rest)
    | (_, []) => false
    };
  go([false], tokens_of(text));
};

/* The caller has consumed the opening parenthesis. */
let rec after_group = (depth, tokens) =>
  switch (tokens) {
  | [")", ...rest] when depth == 1 => rest
  | [")", ...rest] => after_group(depth - 1, rest)
  | ["(", ...rest] => after_group(depth + 1, rest)
  | [_, ...rest] => after_group(depth, rest)
  | [] => []
  };

/* `parses_the_program`, at a `^^fold(...)` that is an entry of a sum, a label
   after a `.` or beside a `⧖`: the projector makes another term of a bare name
   there, and the grammar drops the trigger. FastParse puts it back. */
let folded_entry_or_label = (text: string): bool => {
  /* What follows the trigger's parentheses, and those of its arguments */
  let rec after = tokens =>
    switch (tokens) {
    | ["(", ...rest] => after(after_group(1, rest))
    | ["()", ...rest] => after(rest)
    | []
    | [_, ..._] => tokens
    };
  let rec go = (before, tokens) =>
    switch (tokens) {
    | [token, ...rest] when Token.is_projector_invoke(token) =>
      List.mem([".", "+", "⧖"], before, ~equal=String.equal)
      || (
        switch (after(rest)) {
        | ["+" | "⧖", ..._] => true
        | _ => false
        }
      )
      || go(token, rest)
    | [token, ...rest] => go(token, rest)
    | [] => false
    };
  go("", tokens_of(text));
};

/* `editor_keeps_the_text`, where the last quote is not closed, as in `"a\"b"`:
   the editor closes a quote as it is typed. */
let quote_left_open = (text: string): bool =>
  List.fold(Token.to_list(text), ~init=None, ~f=(quote, c) =>
    switch (quote) {
    | Some(q) => String.equal(q, c) ? None : quote
    | None => Token.is_string_or_comment_delim(c) ? Some(c) : None
    }
  )
  |> Option.is_some;

/* Typing can extend a probed operator or the final branch of an if.
   Its printed text then differs from the source. Loading sees the entire
   expression and can keep the target grouped. */
let probe_can_change = (text: string): bool => {
  let rec can_extend = (depth, tokens) =>
    switch (tokens) {
    | ["(" | "[" | "{", ...rest] => can_extend(depth + 1, rest)
    | [")" | "]" | "}", ...rest] => depth > 1 && can_extend(depth - 1, rest)
    | [token, ...rest] =>
      depth == 1
      && (Token.is_potential_operator(token) || String.equal(token, "if"))
      || can_extend(depth, rest)
    | [] => false
    };
  let rec go = tokens =>
    switch (tokens) {
    | [token, "(", ...rest]
        when Option.is_some(Triggers.refractor_of_invoke_token(token)) =>
      can_extend(1, rest) || go(rest)
    | [_, ...rest] => go(rest)
    | [] => false
    };
  go(tokens_of(text));
};

/* `editor_keeps_the_text`, when a refractor trigger has whitespace or a
   comment right inside its parens: printing a pin moves edge gaps outside. */
let probe_has_edge_gap = (text: string): bool => {
  let rec closes_with_gap = (depth, prev_end, tokens) =>
    switch (tokens) {
    | [(off, ")"), ..._] when depth == 1 => off > prev_end
    | [(off, ")"), ...rest] => closes_with_gap(depth - 1, off + 1, rest)
    | [(off, "("), ...rest] => closes_with_gap(depth + 1, off + 1, rest)
    | [(off, tok), ...rest] =>
      closes_with_gap(depth, off + String.length(tok), rest)
    | [] => false
    };
  let rec go = tokens =>
    switch (tokens) {
    | [(_, token), (open_off, "("), (next_off, next_tok), ...rest]
        when Option.is_some(Triggers.refractor_of_invoke_token(token)) =>
      next_off > open_off
      + 1
      || closes_with_gap(
           1,
           next_off + String.length(next_tok),
           [(next_off, next_tok), ...rest],
         )
      || go([(next_off, next_tok), ...rest])
    | [_, ...rest] => go(rest)
    | [] => false
    };
  go(EditingPrelude.tokens_at(Util.StringUtil.unix_linebreaks(text)));
};

/* `editor_keeps_the_text`, at a `^^probe(...)` between a `poly`, `rec` or `abs`
   and its `->`. KNOWN FAILURE, on dev too: in `poly ^^probe(t) -> t`, where an
   expression has to stand, the probe comes back around all of it. In a type it
   stays. To repair it, the editor would have to mold a type's binder before its
   `->` is there. */
let probed_type_binder = (text: string): bool => {
  let rec go = (in_binder, tokens) =>
    switch (tokens) {
    | ["poly" | "rec" | "abs", ...rest] => go(true, rest)
    | ["->", ...rest] => go(false, rest)
    | [token, ...rest] =>
      in_binder
      && Option.is_some(Triggers.refractor_of_invoke_token(token))
      || go(in_binder, rest)
    | [] => false
    };
  go(false, tokens_of(text));
};

let exceptions = [
  ("parses_the_program", hole_after_a_type_or_in_braces),
  ("parses_the_program", folded_entry_or_label),
  ("parses_the_program", probe_can_change),
  ("editor_keeps_the_text", probe_can_change),
  ("editor_keeps_the_text", probe_has_edge_gap),
  ("editor_keeps_the_text", probed_type_binder),
  ("editor_keeps_the_text", quote_left_open),
];

type speed =
  | Loads
  /* The grammar reads the text, and FastParse or loading refuses it */
  | NotLanded
  /* The grammar refuses the text */
  | GivesUp;

/* Compare the tokens inside every trigger, including nested ones.
   Grouping parentheses do not count, but a trigger's closing edge does.
   Triggers in `dropped` (recorded by FastParse's collecting weave) are
   skipped so no second rule has to guess which nested pins survive. */
let probe_coverage = (~dropped=Int.Set.empty, text) => {
  let rec go = (i, stack, tokens) =>
    switch (tokens) {
    | [token, "(", ...rest]
        when Option.is_some(Triggers.refractor_of_invoke_token(token)) =>
      if (Set.mem(dropped, i)) {
        go(i + 2, [false, ...stack], rest);
      } else {
        [token, ...go(i + 2, [true, ...stack], rest)];
      }
    | ["(", ...rest] => go(i + 1, [false, ...stack], rest)
    | [")", ...rest] =>
      switch (stack) {
      | [true, ...stack] => [")", ...go(i + 1, stack, rest)]
      | [false, ...stack] => go(i + 1, stack, rest)
      | [] => tokens
      }
    | [token, ...rest] when Token.is_implicit_hole_marker(token) =>
      go(i + 1, stack, rest)
    | [token, ...rest] => [token, ...go(i + 1, stack, rest)]
    | [] => []
    };
  go(0, [], tokens_of(text));
};

/* Every saved trigger must cover the same tokens, even if typing also agrees. */
let keeps_probes = (~dropped=Int.Set.empty, text, loaded) =>
  List.equal(
    String.equal,
    probe_coverage(~dropped, text),
    probe_coverage(MarkerParse.to_text(loaded)),
  );

/* Loading groups the marked operand as the grammar does. Type holes
   already have a separate disagreement with the grammar. */
let groups_probes = (text, term, loaded) =>
  hole_after_a_type_or_in_braces(text)
  || Test_MenhirFuzz.equal_terms(term, read(segment(loaded)));

/* How a text loads, the properties that fail for it, and those that fail as an
   exception says. */
type outcome = {
  speed,
  broken: list(string),
  excused: list(string),
};

let outcome = (text: string): outcome => {
  let term = menhir_term(text);
  let fast = PersistentZipper.fast_load(~root=Exp, text);
  let typed =
    editor_zipper(text)
    |> Option.value_or_thunk(~default=() =>
         failwith("the editor does not read " ++ text)
       );
  let kept = editor_keeps_the_text(~text, ~editor=typed);
  /* Typing sees only the prefix at trigger expansion. In that case
     check the saved text by typing it back, and check it against the
     source and grammar independently below. */
  let probed =
    List.exists(tokens_of(text), ~f=Triggers.is_refractor_trigger);
  let has_dropped =
    switch (fast) {
    | Ok({ dropped_refractors, _ }) => !Set.is_empty(dropped_refractors)
    | Error(_) => false
    };
  let moved = !kept && probe_can_change(text);
  let editor =
    switch (fast) {
    | Ok({ zipper: loaded, _ }) when moved =>
      editor_zipper(MarkerParse.to_text(loaded)) |> Option.value_exn
    | Ok(_)
    | Error(_) => typed
    };
  let on_loading = holds =>
    Option.for_all(Result.ok(fast), ~f=(loaded: PersistentZipper.loaded) =>
      holds(loaded)
    );
  let (excused, broken) =
    [
      ("editor_keeps_the_text", kept),
      (
        "keeps_probes",
        !probed
        || on_loading(({ zipper: loaded, dropped_refractors, _ }) =>
             keeps_probes(~dropped=dropped_refractors, text, loaded)
           ),
      ),
      (
        "groups_probes",
        !probed
        || Option.for_all(term, ~f=t =>
             on_loading(({ zipper: loaded, _ }) =>
               groups_probes(text, t, loaded)
             )
           ),
      ),
      (
        "positions_match_source",
        on_loading(({ zipper: loaded, grouping_parens, _ }) =>
          positions_match_source(~grouping_parens, ~text, ~loaded)
        ),
      ),
      (
        "loads_the_program",
        on_loading(({ zipper: loaded, _ }) =>
          loads_the_program(~loaded, ~editor)
        ),
      ),
      (
        "loads_the_text",
        on_loading(({ zipper: loaded, _ }) =>
          loads_the_text(~loaded, ~editor)
        ),
      ),
      (
        "weaves_the_program",
        Option.is_none(term)
        || on_loading(({ segment: woven, _ }) =>
             weaves_the_program(~woven, ~editor)
           ),
      ),
      (
        "parses_the_program",
        Option.for_all(term, ~f=term =>
          parses_the_program(~term, ~editor=typed)
        ),
      ),
    ]
    |> List.filter_map(~f=((property, holds)) =>
         holds ? None : Some(property)
       )
    |> List.partition_tf(~f=property =>
         String.equal(property, "editor_keeps_the_text")
         && has_dropped
         || List.exists(exceptions, ~f=((excused, applies)) =>
              String.equal(excused, property) && applies(text)
            )
       );
  {
    speed:
      switch (fast, term) {
      | (Ok(_), _) => Loads
      | (Error(_), Some(_)) => NotLanded
      | (Error(_), None) => GivesUp
      },
    broken,
    excused,
  };
};

/* Texts: a term over the whole grammar, printed with only the parentheses it
   has, so that forms meet at every precedence, then changed at a few tokens,
   and with gaps left out or added. Each token carries the gap before it. */
let print_loose = (e: AST.exp): string =>
  QCheck_Util.print_generated(
    ~settings={
      ...ExpToSegment.Settings.editable(~inline=true),
      parenthesization: Structural,
    },
    e,
  );

let text_of = (tokens: list((string, string))): string =>
  String.concat(List.map(~f=((token, gap)) => token ++ gap, tokens));

/* A full term, changed at up to two tokens. */
let gen_changed_term = (~fuel=?, ()): QCheck.Gen.t(list(string)) => {
  open QCheck.Gen;
  let* term = AST.gen_exp_full(~size=4, ~fuel?, ());
  let+ seed = int_bound(1000);
  Mistyped.change(~loose=true, seed, _ => print_loose(term))
  |> List.map(~f=(t: FastParse.tok) => t.text);
};

/* A chain of operands and operators of one sort, with no parentheses around
   any two, in one of the places that sort can stand. What binds tighter, and
   where a form ends, is all there is to such a text, and full terms, being
   large, rarely have two given forms side by side. */
let gen_chain: QCheck.Gen.t(list(string)) = {
  open QCheck.Gen;
  /* `|` between the choices, spaces between their tokens. */
  let choice = choices =>
    String.split(choices, ~on='|') |> List.map(~f=String.strip) |> oneof_list;
  let chain = (~operands, ~operators) => {
    let* first = choice(operands);
    let* n = int_range(0, 3);
    let+ rest =
      list_size(pure(n), pair(choice(operators), choice(operands)));
    String.concat(
      ~sep=" ",
      [first, ...List.map(rest, ~f=((op, e)) => op ++ " " ++ e)],
    );
  };
  let typ_operands = "A | A | Int | a | ? | ^o^ | A ( Int ) | A ( a = Int ) | + A | + A ( Int ) | + Int | rec t -> t | poly t -> A | abs t , u -> t | poly ( t , u ) -> t ( Int ) | a ( Int , _ ) | ( A ) ( _ ) | A . A ( Int ) | [ Int ] | ( A ) | Void | _ | `a-b` | ( a = Int ) | ( _ = A , ? = B ) | A ( ? = Int ) | [ `a-b` = Int ]";
  let typ =
    chain(~operands=typ_operands, ~operators="-> | ... | . | + | + | ⧖");
  /* What parentheses hold: entries, labeled or not. */
  let typ_entries =
    chain(~operands=typ_operands, ~operators="= | = | , | , | -> | . | +");
  let pat = {
    let* t = typ;
    chain(
      ~operands=
        "x | y | A | 1 | 007 | - 1 | - 1.5 | ( - 1 ) ( x ) | ? | _ | ^o^ | ^o^ | A ( x ) | ^o^ ( x ) | x ( ) | [ x ] | ( x ) | `a-b` | ( a = x ) | ( _ = x , ? = y ) | A ( ? = x ) | x : "
        ++ t,
      ~operators=":: | :: | ⧖ | = | = | ,",
    );
  };
  let exp = {
    let* t = typ;
    /* Include a nonbreaking space inside a would-be dollar name. */
    chain(
      ~operands=
        "x | y | $x | $A | $x y | A | 1 | 007 | 1.50 | ? | _ | ^o^ | ^o^ | - x | ! x | f ( x ) | ^o^ ( x ) | x @< A > | let x = 1 in x | type t = A in x | module M = 1 in x | theorem x = 1 in x | use A in x | eval x in x | fun x -> x | if x then y else x | ( x ) | [ x ] | `a-b` | ( a = x ) | ( _ = x , ? = y ) | f ( ? = x ) | f ( a = _ ) | t . a | x : A | x : "
        ++ t,
      ~operators="+ | - | :: | @ | ... | . | ; | && | == | ⧖ | , | , | = | =",
    );
  };
  let path_arguments = {
    let* label = choice("a = | _ = | ");
    let* value = choice("1 | B . x");
    let+ rest = choice(" | , 2 | , b = 2");
    label ++ " " ++ value ++ " " ++ rest;
  };
  let places = [
    (path_arguments, "x : A (", ")"),
    (path_arguments, "x : (", ")"),
    (typ, "type t =", "in 1"),
    (typ_entries, "type t = ^^fold(¿) ,", "in 1"),
    (typ_entries, "use", ", ^^fold(¿) in 1"),
    (typ, "let x :", "= 1 in 2"),
    (typ, "fun x :", "-> 1"),
    (typ, "case 1 | x :", "=> 1 end"),
    (typ, "x :", ""),
    (typ, "x @<", ">"),
    (typ_entries, "x @<", ">"),
    (typ_entries, "type t = A (", ") in 1"),
    (typ, "type t ( a , b ) =", "in 1"),
    (typ, "fun x : A (", ") -> 1"),
    (typ, "module M :", "= 1 in 2"),
    (typ, "{ type t =", "}"),
    (typ, "type s = { type t =", "} in 1"),
    (typ, "type t = [", "] in 1"),
    (typ_entries, "type t = (", ") in 1"),
    (typ_entries, "type t = [", "] in 1"),
    (typ_entries, "type t = A (", ") + B in 1"),
    (typ_entries, "x : (", ")"),
    (typ_entries, "fun x : (", ") -> 1"),
    (pat, "let", "= 1 in 2"),
    (pat, "fun", "-> 1"),
    (pat, "fix", "-> 1"),
    (pat, "forall", "-> 1"),
    (pat, "fun x ,", "-> 1"),
    (pat, "case 1 |", "=> 1 end"),
    (pat, "case 1 | A (", ") => 1 end"),
    (pat, "let (", ") = 1 in 2"),
    (pat, "fun (", ") -> 1"),
    (pat, "{ let", "= 1 }"),
    (pat, "type t = { let", "} in 1"),
    (pat, "type t = { let y ; let", "} in 1"),
    (exp, "", ""),
    (exp, "(", ")"),
    (exp, "[", "]"),
    (exp, "f (", ")"),
    (exp, "{", "}"),
    (exp, "{ let x = 1 ;", "}"),
    (exp, "{ let x =", "}"),
    (exp, "let x =", "in x"),
    (exp, "case", "end"),
    (exp, "case 1 | x =>", "end"),
    (exp, "if", "then 1 else 2"),
    (exp, "test", "end"),
  ];
  let* (sort, before, after) = oneof_list(places);
  let+ chain = sort;
  String.split(before ++ " " ++ chain ++ " " ++ after, ~on=' ')
  |> List.filter(~f=token => !String.is_empty(token));
};

/* A chain with one of its names or literals in a projector or a probe. The
   trigger is one token, as a gap inside it is no trigger. */
let gen_marked_chain: QCheck.Gen.t(list(string)) = {
  open QCheck.Gen;
  let is_operand =
    List.mem(["x", "y", "A", "1", "Int", "a", "t"], ~equal=String.equal);
  let* tokens = gen_chain;
  let* mark =
    oneof_list([
      t => "^^fold(" ++ t ++ ")",
      t => "^^probe(" ++ t ++ ")",
      t => "^^probe(" ++ t ++ " :: " ++ t ++ ")",
    ]);
  switch (
    List.filter_mapi(tokens, ~f=(i, t) => is_operand(t) ? Some(i) : None)
  ) {
  | [] => pure(tokens)
  | places =>
    let+ place = oneof_list(places);
    List.mapi(tokens, ~f=(i, t) => i == place ? mark(t) : t);
  };
};

let wrap_triggers = (n, body) => {
  open QCheck.Gen;
  let mark =
    oneof_list(["^^probe", "^^statics", "^^probe_table", "^^probe_card"]);
  let pad =
    oneof_weighted([(4, pure("")), (1, pure(" ")), (1, pure("\n  "))]);
  let rec go = (k, acc) =>
    if (k <= 0) {
      pure(acc);
    } else {
      let* m = mark;
      let* l = pad;
      let* r = pad;
      go(k - 1, m ++ "(" ++ l ++ acc ++ r ++ ")");
    };
  go(n, body);
};

/* Random programs with random nested marks (including renderer options),
   written parentheses, tuples, applications and extendible operands. */
let gen_probed_expression = {
  open QCheck.Gen;
  let* x = oneof_list(["1", "x", "f()"]);
  let* inner_depth =
    oneof_weighted([(2, pure(0)), (2, pure(1)), (1, pure(2))]);
  let* sub = wrap_triggers(inner_depth, x);
  let* operand =
    oneof_list([
      sub,
      "(" ++ sub ++ ")",
      "(" ++ sub ++ ", y)",
      sub ++ " + 2",
      sub ++ " * 3",
      "(" ++ sub ++ " + 2)",
      "if true then " ++ sub ++ " else 2",
      sub ++ "(y)",
    ]);
  let* outer_depth =
    oneof_weighted([(1, pure(1)), (3, pure(2)), (2, pure(3))]);
  let* marked = wrap_triggers(outer_depth, operand);
  let* prefix =
    oneof_list([
      [],
      ["let f : ^^statics(+ A + B) -> Int = ? in"],
      ["^^probe(x+2)*y;"],
    ]);
  let* suffix =
    oneof_list([["+", "3"], ["*", "3"], ["-", "3"], [";", "z"]]);
  pure(prefix @ [marked] @ suffix);
};

/* Incomplete or slow-parsed programs with nested triggers 2 to 4 deep (same
   and different kinds), text after triggers at each depth, and outer triggers
   enclosing precedence-dropped inner triggers. */
let gen_slow_probed_expression = {
  open QCheck.Gen;
  let* x = oneof_list(["1", "x", "f()"]);
  let* depth = int_range(2, 4);
  let step = (acc, k) => {
    let* wrapped = wrap_triggers(1, acc);
    if (k == 0) {
      pure(wrapped);
    } else {
      oneof_list([
        wrapped,
        wrapped ++ " + 2",
        "1 + " ++ wrapped,
        wrapped ++ " * 3",
        wrapped ++ " :: xs",
        "let a = 1 in " ++ wrapped,
      ]);
    };
  };
  let rec nest = (k, acc) =>
    if (k <= 0) {
      pure(acc);
    } else {
      let* next = step(acc, k - 1);
      nest(k - 1, next);
    };
  let* body = nest(depth, x);
  oneof_list([
    body ++ "; y : (1, 2)",
    body ++ "; 1 + +",
    body ++ " 2",
    body ++ "; 1 2",
    body ++ "; ^^probe(^^probe); y",
    body ++ "; ^^fold(); y",
    "let b = " ++ body,
    "if true then " ++ body,
    "(" ++ body ++ "; y",
  ]);
};

/* Empty brackets mostly stay `[]`: with a gap in them Menhir gives up. */
let rec close_brackets = (tokens: list((string, string))) =>
  switch (tokens) {
  | [(("[" | "{") as l, " "), (("]" | "}") as r, gap), ...rest] => [
      (l, ""),
      ...close_brackets([(r, gap), ...rest]),
    ]
  | [token, ...rest] => [token, ...close_brackets(rest)]
  | [] => []
  };

let arb_text = (~fuel=?, ()) => {
  open QCheck;
  open Gen;
  let gen = {
    let* tokens =
      oneof_weighted([
        (4, gen_changed_term(~fuel?, ())),
        (3, gen_chain),
        (1, gen_marked_chain),
      ]);
    let gap =
      oneof_weighted([
        (12, pure(" ")),
        (1, pure("")),
        (
          1,
          oneof_list([
            "\n",
            "\r",
            "\r\n",
            "  ",
            "\t",
            "\n\t",
            " # c # ",
            "#c#",
          ]),
        ),
      ]);
    let+ gaps = list_size(pure(List.length(tokens)), gap);
    close_brackets(List.zip_exn(tokens, gaps));
  };
  make(~print=text_of, ~shrink=Shrink.list_spine, gen);
};

/* Check the properties on random texts. A share of the texts must load
   so the parser cannot pass by giving up on everything. */
let random_texts = {
  let loads = QuickAndSlow.aim(~minimum=7000, "load fast");
  let not_landed = QuickAndSlow.aim("parse, and are left to the editor");
  let gives_up = QuickAndSlow.aim("are left to the editor by the grammar");
  let excused = QuickAndSlow.aim(~maximum=600, "excused from a property");
  QuickAndSlow.law(
    ~quick=10,
    ~count=20000,
    ~slow_cases=arb_text(),
    ~aims=[loads, not_landed, gives_up, excused],
    "random texts",
    arb_text(~fuel=2, ()),
    tokens => {
      let text = text_of(tokens);
      let outcome = outcome(text);
      QuickAndSlow.reach(
        switch (outcome.speed) {
        | Loads => loads
        | NotLanded => not_landed
        | GivesUp => gives_up
        },
      );
      if (!List.is_empty(outcome.excused)) {
        QuickAndSlow.reach(excused);
      };
      List.is_empty(outcome.broken)
      || QCheck.Test.fail_reportf(
           "%s: %S",
           String.concat(~sep=", ", outcome.broken),
           text,
         );
    },
  );
};

/* What the law found, or a review did, by the reason in Parser.mly or
   Lexer.mll. Giving up is as good as agreeing, so either passes. */
let found = [
  ("Folded grout in a tuple type", ["type T = ^^fold(¿), Int in 1"]),
  (
    "literals outside a call cannot form a tuple type",
    ["x:(1,2)", "x:(a=1,B)", "x:[Int,2]", "x@<A,2>"],
  ),
  (
    "unfinished fact names",
    [
      "theorem 1 = true in 0",
      "theorem _ = true in 0",
      "theorem (x, y) = true in 0",
      "theorem (t) = true in 0",
      "theorem t : Bool = true in 0",
      "theorem t@<a> = true in 0",
      "theorem M.C = true in 0",
      "theorem M.N.C(x) = true in 0",
      "theorem ^^fold(x) = 1 in x",
      "( A :: theorem ^^fold(x) = 1 in x )",
      "{let x=1 ; theorem ^^fold(x) = 1 in x }",
      "theorem ^^fold(?) = true in ()",
      "theorem ^^fold(^o^) = true in ()",
      "theorem ^^fold(^^fold(x)) = true in ()",
      "theorem ^^probe(^^fold(x)) = true in ()",
    ],
  ),
  ("A wildcard module binder", ["x : {module _ : Int}"]),
  (
    "An invalid module name agrees when accepted",
    ["x : { module $_$ : Int }"],
  ),
  (
    "what stands right after a probe or a quote joins neither",
    [
      "let x = ^^probe(1)in x",
      "let y = 1+-1 in let x = ^^probe(1)in x",
      "let y = 1+-1 in let x = ^^probe()in x",
      "^^probe(x)y",
      "^^probe(1)^^probe(2)",
      "\"a\"\"b\"",
      "`a``b`",
    ],
  ),
  (
    "a tab, in code, in a string and in a comment",
    [
      "let x=-1 in\n\tx + 2",
      "\tx\t+\t1",
      "case !!true\n\t| true => 1\n\t| false => 2\nend",
      "x=-\"a\tb\"",
      "x=-\"\t\"",
      "x=-1 #a\tb#",
    ],
  ),
  (
    "every kind of line end",
    ["let x=-1 in\rx + 2", "let x=-1 in\r\nx + 2", "x\r+ 1"],
  ),
  (
    "a name with a character that the editor takes for no letter",
    ["x\xc2\xa0y", "x\xc2\xa0+ 1", "A\xc2\xa0b", "^Ć"],
  ),
  ("an error of no known name", ["<<1 ? `NoSuchError`>>"]),
  (
    "an operator hole with a hole after it",
    [
      "5 ⧖ ¿",
      "5 ⧖ ",
      "x ⧖",
      "¿ ⧖ x",
      "1 + 2 ⧖ ¿",
      "(x ⧖ ¿)",
      "let y = x ⧖ ¿ in y",
    ],
  ),
  (
    "a missing operator at a line break can start another item",
    [
      "{ type t = _⧖\n`a-b` + rec t-> t -> A }",
      "type t = { let x ⧖\r\nA (? =\rx ) } in 1 ",
      "{ type t = A . A ( Int )⧖\r( _ = A ,  ? = B) + Void }#c#",
      "type s = { type t = + A ( Int )\n⧖ + ^^probe(Int) + A } in 1",
      "{ let x = 0 ⧖ #comment#\nlet y = 1 }",
      "type t = {type T = Int \n #comment# ⧖ let x : T} in 1",
    ],
  ),
  (
    "a hole before an ambiguous tile must survive loading",
    [
      "¿(x)",
      "¿ ()",
      "x ⧖ t",
      "x ⧖ - y",
      "case 1 | x : A ⧖ + Int + Int + A => 1 end",
      "^o^ ⧖ (x)",
      "^o^ ⧖ ()",
      "^o^ ⧖ (x) + 1",
      "a ⧖ ^o^ ⧖ ()",
    ],
  ),
  (
    "an invalid token at the start of a longer pattern",
    [
      "type t = { let ^o^ : Int } in 1",
      "type t = { let ^o^(x) } in 1",
      "type t = { let ^o^() } in 1",
      "type t = { let ^o^ :: x } in 1",
      "type t = { let ^o^ ⧖ x } in 1",
      "type t = { let x :: ^o^(x) } in 1",
      "type t = { let x : A -> ^o^ :: y } in 1",
      "let ^o^ ⧖ x = 1 in 2",
      "fun ^o^ ⧖ x -> 1",
      "case 1 | ^o^ ⧖ x => 2 end",
    ],
  ),
  (
    "a hole or an invalid token beside a `⧖` in a binder",
    [
      "typfun ? ⧖ b -> 1",
      "typfun b ⧖ ? -> 1",
      "typfun $_$ ⧖ x -> 1",
      "typfun ($_$ ⧖ x, y) -> 1",
      "1 @<poly ? ⧖ y -> Nat>",
      "type ^o^ ⧖ x = Int in 1",
      "type t(? ⧖ x) = Int in 1",
    ],
  ),
  (
    "a hole for the parameters of a type",
    ["type A ( ) = ? in 9", "typfun A ( ) -> x", "type A() = ? in 9"],
  ),
  (
    "an applied variant in a sum after a leading plus",
    [
      "type t = + A(Int) + B -> C in 1",
      "type t = + A(Int) + B ... C in 1",
      "type t = + A(Int) + B.c in 1",
      "type t = + A(Int, Bool) + B -> C in 1",
      "type t = + A(_=Int) + B -> C in 1",
    ],
  ),
  (
    "a single variant after a leading plus",
    [
      "type t = + A(Int) -> B in 1",
      "type t = + A(Int) ... B in 1",
      "type t = + A(Int).b in 1",
      "type t = A -> + B(Int) -> C in 1",
      "type t = [+ Void] in 1",
    ],
  ),
  (
    "a chain of labels in a parameter",
    [
      "fun a=b=x -> x",
      "fix a=b=x -> x",
      "forall a=b=x -> x",
      "fun a=b=x, c=y -> x",
    ],
  ),
  (
    "a comma after the body of a form with `in`",
    [
      "[theorem x = 1 in x, 2]",
      "(theorem x = 1 in x, 2)",
      "[let x = 1 in x, 2]",
      "(let x=a in a, b)",
      "(hide x in a, b)",
      "(eval x in a, b)",
      "(debug x in a, b)",
      "f(use Int in x, 2)",
      "(a=type t = Int in x, 2)",
      "[fun y -> let x = 1 in x, 2]",
      "let y = let x = 1 in x, 2 in y",
    ],
  ),
  (
    "a comma before a closing bracket",
    ["(1,)", "f(a, b,)", "let (x,) = 1 in x"],
  ),
  (
    "an expression as a module's member",
    [
      "{ let x = 1 in 2 }",
      "{ type y = ? in $_$ }",
      "{ module M = 1 in 2 }",
      "{ let y = 1; x : A }",
      "{ let y = 1; 2 + x : A }",
    ],
  ),
  (
    "tokens the editor joins without a gap",
    [
      "x=-1",
      "let x=-1 in x",
      "x|>-y",
      "1+-2",
      "64--20",
      "!!true",
      "[1,-2]",
      "x::-y",
      "test$_$ end",
      "type?= Int in x",
      "if x then^x else x",
      "fun?-> x",
      "f@<A>==1",
    ],
  ),
  (
    "a `⧖` after an ascription",
    [
      "let y = x : A ⧖ a in 2",
      "(x : A ⧖ a, 1)",
      "x : A ⧖ Int",
      "x : A ⧖ (a)",
      "x : A ⧖ -x",
      "x : A ⧖ y ⧖ (x)",
      "let y = 1 in x : A ⧖ y",
      "x : A ⧖ t",
      "x : A ⧖ t . a",
      "1 : Int ⧖ abs",
      "1 : Int ⧖ { let x = 1 }",
    ],
  ),
  ("brackets around a gap", ["[ ]", "{ }", "[ # c # ]", "{\n}", "[]", "{}"]),
  (
    "derivation keywords",
    [
      "of_prop",
      "(of_prop = 1)",
      "x . of_prop",
      "type t = (of_alfa_exp = Int) in 1",
      "type t = A . of_alfa_typ in 1",
      "let (of_ctx = x) = 1 in x",
      "fun of_jdmt = x -> x",
      "case 1 | of_alfa_pat = x => x end",
      "f(of_alfa_tpat = 1)",
    ],
  ),
  (
    "multi-token type operand after a dot",
    [
      "type t = A . poly a -> a in 1",
      "type t = (A . poly a -> a) in 1",
      "x : A . poly a -> a",
      "type t = A . Unknown Internal in 1",
      "x : A . Unknown Internal",
    ],
  ),
  (
    "quoted label across a line break",
    [
      "(`a\nb` = 1)",
      "(`a\rb` = 1)",
      "`a\nb`",
      "x . `a\nb`",
      "type t = (`a\nb` = Int) in 1",
    ],
  ),
  ("a string with a quote in it", [{|"a\"b"|}]),
  (
    "a number as a label, by its spelling",
    [
      "(007 = 1)",
      "(1, 007 = 1)",
      "x . 007",
      "x . 1.00",
      "x . 1.",
      "x @< Int>. 1e3 ",
      "x @< Int> . 1e3",
      "M@<Int>.1e3",
      "x@<Int>.1",
      "x @< Int> . 1",
      "(x). 1e3",
      "x@<Int>.007",
      "x@<Int>. # c # 1.00",
      "x@<M@<Int>.T>.1e2",
      "x.007",
      "x . # c # 007",
      "x . (007)",
      "x . (1.)",
      "type t = (007 = Int) in 1",
      "type t = A . 007 in 1",
      "type t = + A(007 = Int) in 1",
      "let (007 = x) = 1 in x",
      "let A(007 = x) = 1 in x",
      "fun 007 = x -> x",
      "case 1 | 007 = x => x end",
      "f(007 = 1)",
    ],
  ),
];

/* These the editor reads as it reads any program, so Menhir must too. */
let agree = [
  (
    "a type definition owns its commas up to the next member",
    [
      "module M = {type T = Int, Bool} in 1",
      "module M : {type T = Int, Bool} = {} in 1",
      "{type T = a=Int, b=Bool -> Int; let x = 1}",
      "type S = {type T = a=Int, b=Bool -> Int; type U} in 1",
      "{let x = 1 : Int, true}",
    ],
  ),
  (
    "a sum type inside a trigger",
    ["let f : ^^statics(+ A + B) -> Int = ? in ^^probe(1+2)*3"],
  ),
  (
    "probe grouping with whitespace, nested and separate targets",
    [
      "^^statics(^^probe(x))",
      "^^probe(if true then 1 else 2) + 1",
      "^^probe( 1 + 2 ) * 3",
      "^^probe(^^probe(1+2)*3)",
      "^^probe(^^probe(1+2)) * 3",
      "^^statics(^^probe(1+2)) * 3",
      "^^probe(1+2)*^^probe(3+4)",
      "(^^probe(1 + 2) * 3, (1 + 2) * 3, ^^probe(fun x -> x)(1))",
    ],
  ),
  (
    "dropped nested triggers before subterm triggers, written parens and tuples",
    [
      "^^probe(^^probe(^^probe(x) + 1))",
      "^^probe(^^probe_table(^^probe(x) + 1))",
      "^^probe(^^probe((x)))",
      "^^statics(^^probe((x, y)))",
      "let a : ^^probe(^^statics((Int, Int))) = x in a",
      "let ^^probe(^^statics((a, b))) = x in a + b",
    ],
  ),
  (
    "a trigger groups its operand before a tighter operator",
    [
      "^^probe(1 + 2) * 3",
      "case 1 | ^^probe(A :: A) ( ^o^ ) => 1 end ",
      "let ^^probe(x :: x) : ? # c # -> ( a = Int )#c#⧖ ? = 1 in 2 ",
    ],
  ),
  (
    "a call in a type path can take a nested tuple of literals",
    ["x:F((1,2),3).T", "x:F(A,(a=1,b=B.x)).T"],
  ),
  (
    "a floating-point comparison keeps a numeric operand",
    ["x >. 1e3", "x@<Int> >. 1.00"],
  ),
  (
    "fact names and ordinary identifiers",
    [
      "theorem t = true in t",
      "theorem ? = false in ()",
      "theorem ^^probe(t) = true in t",
      "theorem ^^statics(t) = true in t",
      "theorem (^^fold(t)) = true in ()",
      "let proof_of = 1 in let proof_object = 2 in proof_of + proof_object",
    ],
  ),
  (
    "a separator after a broken abstract type still starts the next item",
    [
      "1:{type ^_^; type B}",
      "1:{type ^_^; ?}",
      "{ type y = { type#c#?_? ; type(o(z)) } }",
      "^o^ @< {type i; type ^_^; ?; ?} > @< Nat >",
    ],
  ),
  (
    "a saved trigger separates its argument from the preceding keyword",
    [
      "let x=1 in^^probe((x))",
      "type t = Int in^^fold(1)",
      "eval^^probe(x) in x",
      "if true then^^probe_table((1))else^^statics((2))",
    ],
  ),
  (
    "an invalid token before an argument or `-`",
    [
      "case 1 | y => ^o^(1) end",
      "case 1 | y => ^o^() end",
      "case 1 | y => 2 + ^o^(1) end",
      "case x . ^o^ (1) | y => 1 end",
      "case ^o^ - 1 end",
    ],
  ),
  (
    "names of other alphabets, of either case",
    ["let é = 1 in é", "Ćtr", "Été(1)", "let 日本 = 1 in 日本", "^é"],
  ),
  (
    "a `;` in parentheses among a module's members",
    ["{ (1; 2) }", "{ let x = (1; 2) }"],
  ),
  (
    "a hole that loading keeps",
    ["f(¿, 1)", "[¿]", "x ⧖ y", "^^probe(¿)", "x ⧖ ^^fold(¿)", "1 + ¿"],
  ),
  (
    "a string across a line break",
    [
      "\"a\nb\"",
      "\"a\rb\"",
      "let s = \"a\nb\" in test false end",
      "test true end; \"a; test false end\n\"; test true end",
      "case 1 | \"a\nb\" => 1 end",
    ],
  ),
  (
    "symbols that touch and that the editor keeps apart",
    ["let x=-1 in x", "[1,-2]", "1+-1", "a&&!b", "!!x", "a::-b"],
  ),
  (
    "A missing module binder",
    ["x : {module ? : Int}", "x : {module ¿ : Int}"],
  ),
  (
    "a string with a backslash, which is a character like any other",
    [{|"a\nb"|}, {|"a\"|}, {|"\\"|}, {|let s = "a\nb" in s ++ "\"|}],
  ),
  (
    "a number that is no label, or one spelled as it is printed",
    ["(7 = 1)", "x . 7", "x . 1.5", "1.00 + 1."],
  ),
  (
    "`...` after an ascription, and after an arrow",
    [
      "x : A ... B",
      "x : A -> B ... C",
      "type t = A -> B ... C in 1",
      "let x : A -> B ... C = 1 in x",
      "1 + x : A ... B",
    ],
  ),
  (
    "a body after `in` where nothing follows, or in parentheses",
    [
      "[1, let x = 1 in x]",
      "((let x = 1 in x), 2)",
      "{ let y = 1; (let x = 1 in 2) }",
      "{ let y = 1; (x : A) }",
    ],
  ),
  (
    "`Unknown` and `Internal` as variants",
    [
      "type t = Internal + String in 1",
      "type t = Unknown + B in 1",
      "type t = A + Internal in 1",
      "type t = + Internal + B in 1",
    ],
  ),
  (
    "tokens that need no gap",
    ["f(-1)", "x-1", "a::b", "f@<A>(x)", "[1,2]", "!x&&y", "a.b.c", "x: A"],
  ),
  (
    "a labeled entry in every sort, with every kind of label",
    [
      "(a=1, `a-b`=2, _=3, ?=4, 1=5)",
      "(a=1)",
      "(_=1)",
      "(?=1)",
      "(1=2)",
      "f(a=1)",
      "f(?=1, _=2)",
      "f(a=_)",
      "f(1, a=_)",
      "let x = a=1, 2 in x",
      "let (a=x, `a-b`=y, _=z, ?=w) = 1 in x",
      "let (1=x) = 1 in x",
      "fun a=x -> x",
      "fun _=x, ?=y -> x",
      "case 1 | a=x => x | _=x, y => x | A(?=x) => x end",
      "type t = (a=Int, `a-b`=Int, _=Int, ?=Int, 1=Int) in 1",
      "type t = [a=Int] in 1",
      "type t = + A(a=Int) + B(_=Int) in 1",
      "type t = A(?=Int) + B in 1",
      "x : (a=Int)",
      "fun x : (a=Int) -> x",
    ],
  ),
  (
    "a minus before a number in a pattern, which is part of the literal",
    [
      "fun -5 -> 1",
      "fun -5 : Int -> 1",
      "fun a= -5 -> 1",
      "let (a= -5, -1.5) = 1 in 2",
      "case 1 | -1 :: x => 1 | A(a= -2) => 2 end",
      "fun (-5)(x) -> 1",
    ],
  ),
  (
    "a projection, of every kind of label",
    [
      "x.a",
      "x.`a-b`",
      "x.A",
      "x.Int",
      "x.?",
      "x.1",
      "f(x).a",
      "x.a(y)",
      "x.^b",
      "x.()",
      "x.[]",
      "x.{}",
    ],
  ),
  (
    "a projection in a type, tighter than every other operator",
    [
      "type t = A.b in 1",
      "type t = A.b.c in 1",
      "type t = A.b -> C in 1",
      "type t = A -> B.c in 1",
      "type t = A ... B.c in 1",
      "type t = A + B.c in 1",
      "type t = A.b + C in 1",
      "type t = + A.b in 1",
      "type t = A.() in 1",
      "type t = A.{} in 1",
      "type t = + A + B.c + D in 1",
      "x : A.b",
      "x : A -> B.c",
    ],
  ),
];

/* The fast parser can give up. Check what the editor kept either way. */
let module_with_int_type = text => {
  let item =
    switch (
      MakeTerm.from_zip_for_sem(
        Option.value_exn(editor_zipper(text)),
        ~root=Exp,
      ).
        term.
        term
    ) {
    | Asc(_, { term: Sig(Open([item, ..._])), _ }) => item
    | _ => Alcotest.fail(text)
    };
  switch (item.term) {
  | SigModule({ term: Asc(name, { term: Atom(Int), _ }), _ }) => name.term
  | _ => Alcotest.fail(text)
  };
};

/* Every text obeys the agreement checks, and complete examples must load fast. */
let check_agreement = (~must_load, text) => {
  let { broken, speed, _ } = outcome(text);
  Alcotest.(check(list(string)))(text, [], broken);
  switch (speed) {
  | GivesUp when must_load => Alcotest.fail("the grammar gives up: " ++ text)
  | NotLanded when must_load => Alcotest.fail("FastParse gives up: " ++ text)
  | Loads
  | GivesUp
  | NotLanded => ()
  };
};

let table = (~must_load, rows) =>
  List.map(rows, ~f=((name, texts)) =>
    Alcotest.test_case(name, `Quick, () =>
      List.iter(texts, ~f=check_agreement(~must_load))
    )
  );

let tests = (
  "MenhirParser: reads as the editor or gives up",
  table(found, ~must_load=false)
  @ table(agree, ~must_load=true)
  @ [
    Alcotest.test_case(
      "A module keeps its type before a stray unit", `Quick, () =>
      List.iter(["x:{module M : Int ()}", "x:{module _ : Int ()}"], ~f=text =>
        ignore(module_with_int_type(text))
      )
    ),
    Alcotest.test_case(
      "An invalid module name keeps its annotation",
      `Quick,
      () => {
        let text = "x : { module $_$ : Int }";
        switch (module_with_int_type(text)) {
        | Invalid("$_$") => ()
        | _ => Alcotest.fail(text)
        };
      },
    ),
    Alcotest.test_case(
      "slow-parse parse_with_positions matches source on nested triggers",
      `Quick,
      () =>
      List.iter(
        [
          "^^probe(^^probe(^^probe(x) + 1)); y : (1, 2)",
          "^^probe(^^probe(^^probe(x) + 2) * 3); y : (1, 2)",
          "^^probe(^^probe(^^probe(x) :: xs) :: ys); z : (1, 2)",
          "^^probe(^^probe(1 + ^^probe(x)) * 2); y : (1, 2)",
          "(^^probe(^^probe(let a = 1 in ^^probe(x)) + 2)); y : (1, 2)",
          "^^statics(^^probe(1 + ^^statics(x)) * 2); y : (1, 2)",
          "^^probe(^^probe(^^probe(x) + 2) * 3); 1 + +",
          "let b = ^^probe(^^probe(^^probe(x) + 2) * 3)",
          "let b = ^^probe_table( ^^probe_table(1 + ^^probe_table(let a = 1 in ^^probe_table(1) )) + 2)",
          "(^^probe(^^probe(^^probe(x) + 2) * 3); y",
          "^^probe(1) 2",
          "^^probe(1); 1 2",
          "^^probe(1 2); y : (1, 2)",
          "^^probe(^^probe(^^probe(x) + 1)); ^^probe(^^probe); y : (1, 2)",
          "^^probe(^^probe(^^probe(x) + 1)); ^^fold(); y : (1, 2)",
          "^^probe(1 + 2) * 3; ^^fold(); y",
        ],
        ~f=text =>
        switch (
          PersistentZipper.parse_with_positions(
            ~source="test",
            ~root=Exp,
            text,
          )
        ) {
        | Some((zipper, measured)) =>
          switch (reported_tokens(measured, segment(zipper))) {
          | Some(reported) =>
            Alcotest.(check(bool))(
              text,
              true,
              token_positions_match(reported, source_tokens(text)),
            )
          | None => Alcotest.fail("lost tile: " ++ text)
          }
        | None => Alcotest.fail("parse failed: " ++ text)
        }
      )
    ),
  ]
  @ QuickAndSlow.law(
      ~quick=4,
      ~count=100,
      "agreement on complete probed expressions",
      QCheck.make(
        ~print=Fn.id,
        QCheck.Gen.map(String.concat(~sep=" "), gen_probed_expression),
      ),
      text => {
        check_agreement(~must_load=true, text);
        true;
      },
    )
  @ QuickAndSlow.law(
      ~quick=4,
      ~count=100,
      "slow-parse positions match source on nested triggers",
      QCheck.make(~print=Fn.id, gen_slow_probed_expression),
      slow_positions_match_source,
    )
  @ random_texts,
);
