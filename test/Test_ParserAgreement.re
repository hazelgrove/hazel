open Haz3lcore;
open Language;
open MenhirParser;

/* The fast parser reads a text as the editor does, or it gives up and the
   editor's own reader takes over. Never a third thing: a text it reads otherwise
   loads as another program than the one that was saved.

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

/* THE PROPERTIES */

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

/* Added grout is invisible only outside strings, labels and comments. */
let next_quote = (quote, c) =>
  switch (quote) {
  | Some(q) => String.equal(q, c) ? None : quote
  | None => Token.is_string_or_comment_delim(c) ? Some(c) : None
  };

/* The editor's reader keeps every character of the text, a tab as a space and
   each kind of line end as `\n`, and adds only holes. */
let keeps_characters = (text, printed) => {
  let is_hole = c =>
    Token.is_implicit_hole_marker(c) || Token.is_concave_hole_marker(c);
  let rec keeps = (quote, written, printed) =>
    switch (written, printed) {
    | ([w, ...written], [p, ...printed])
        when
          String.equal(w, p)
          || String.equal(w, "\t")
          && String.equal(p, Token.space) =>
      keeps(next_quote(quote, w), written, printed)
    | (_, [p, ...printed]) when Option.is_none(quote) && is_hole(p) =>
      keeps(quote, written, printed)
    | ([], []) => true
    | _ => false
    };
  keeps(
    None,
    Token.to_list(Util.StringUtil.unix_linebreaks(text)),
    Token.to_list(printed),
  );
};

let editor_keeps_the_text = (~text, ~editor) =>
  keeps_characters(text, MarkerParse.to_text(editor));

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

/* `parses_the_program`, at a `^^fold(...)` that is an entry of a sum, a label
   after `.`, `..` or the `>.` of `F@<A>.`, or beside a `⧖`: the projector
   makes another term of a bare name there, and the grammar drops the trigger.
   FastParse puts it back. The comparison `>.` is let through as well. */
let folded_entry_or_label = (text: string): bool => {
  /* What follows the trigger's parentheses, and those of its arguments */
  let rec after = (depth, tokens) =>
    switch (tokens) {
    | [_, ..._]
        when
          depth == 0
          && !
               List.mem(
                 ["(", "()"],
                 List.hd_exn(tokens),
                 ~equal=String.equal,
               ) => tokens
    | [")", ...rest] => after(depth - 1, rest)
    | ["(", ...rest] => after(depth + 1, rest)
    | [_, ...rest] => after(depth, rest)
    | [] => []
    };
  let rec go = (before, tokens) =>
    switch (tokens) {
    | [token, ...rest]
        when
          Token.is_projector_invoke(token)
          && !Triggers.is_refractor_trigger(token) =>
      List.mem([".", "..", ">.", "+", "⧖"], before, ~equal=String.equal)
      || (
        switch (after(0, rest)) {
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
let open_quote = text =>
  List.fold(Token.to_list(text), ~init=None, ~f=next_quote);

/* `parses_the_program` and `editor_keeps_the_text`, at a `^^probe(...)` around
   an infix operator that no parentheses hold together. KNOWN FAILURE, on dev too:
   `^^probe(x + 1) * 2` loads as `x + 1 * 2`, with the probe on all of it, as
   both readers take a saved probe for a mark on what is written, and not for
   parentheses. The editor writes
   `^^probe((x + 1)) * 2`. */
let probe_around_an_operator = (text: string): bool => {
  let rec holds_operator = (depth, tokens) =>
    switch (tokens) {
    | ["(" | "[" | "{", ...rest] => holds_operator(depth + 1, rest)
    | [")" | "]" | "}", ...rest] =>
      depth > 1 && holds_operator(depth - 1, rest)
    | [token, ...rest] =>
      depth == 1
      && Token.is_potential_operator(token)
      || holds_operator(depth, rest)
    | [] => false
    };
  let rec go = tokens =>
    switch (tokens) {
    | [token, ...rest] =>
      Option.is_some(Triggers.refractor_of_invoke_token(token))
      && holds_operator(0, rest)
      || go(rest)
    | [] => false
    };
  go(tokens_of(text));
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

/* MakeTerm.split_items records the separators after the brace ID.
   A grout separator split one member into two. Rejoin just that run,
   using its separator ID to mark the member for the word comparison. */
let rejoin = (grout, ids, items, ~hole) => {
  let rec go = (separators, items) =>
    switch (separators, items) {
    | ([id, ...rest], [_, _, ...tail]) when Id.Set.mem(grout, id) =>
      go(rest, [IdTagged.mk_internal([id], hole), ...tail])
    | ([_, ...rest], [item, ...tail]) => [item, ...go(rest, tail)]
    /* No separator or no following item, so nothing can split here. */
    | _ => items
    };
  go(List.drop(ids, 1), items);
};

let rejoin_members = (grout, typed) =>
  Exp.map_term(
    ~f_exp=
      (continue, e) =>
        switch (e.term) {
        | Module(items) =>
          let items =
            rejoin(grout, e.annotation.ids, items, ~hole=EmptyHole: Mod.term);
          continue({
            ...e,
            term: Module(items),
          });
        /* Only a module has expression-level member separators. */
        | _ => continue(e)
        },
    ~f_typ=
      (continue, t) =>
        switch (t.term) {
        | Sig(Open(items)) =>
          let items =
            rejoin(grout, t.annotation.ids, items, ~hole=EmptyHole: Sig.term);
          continue({
            ...t,
            term: Sig(Open(items)),
          });
        /* Only open signatures come from source member lists. */
        | _ => continue(t)
        },
    typed,
  );

/* The grammar drops projectors and has no nullary-ap flag, but retains
   ordinary parentheses in all three sorts that can have projectors. */
let parser_form = {
  let rec f_pat = (continue, p: Pat.t): Pat.t =>
    switch (p.term) {
    | Projector(_, x) => f_pat(continue, x)
    /* Only projector wrappers disappear. */
    | _ => continue(p)
    };
  let rec f_typ = (continue, t: Typ.t): Typ.t =>
    switch (t.term) {
    | Projector(_, x) => f_typ(continue, x)
    /* Only projector wrappers disappear. */
    | _ => continue(t)
    };
  let strip_nullary_ap = (ann: IdTagged.IdTag.t) =>
    Id.is_nullary_ap_flag(ann.ids)
      ? {
        ...ann,
        ids: [],
      }
      : ann;
  any =>
    Any.map_term(~f_exp=ReadBack.unfold_exp, ~f_pat, ~f_typ, any)
    |> Grammar.map_any_annotation(strip_nullary_ap);
};

/* A pattern ending in an unparenthesized ascription can absorb a following
   `⧖` piece into its type. `::` binds tighter than `⧖`, so `a :: x : A ⧖ B`
   wraps the ascription in Cons inside the multihole. */
let rec pat_ends_with_asc = (p: Pat.t) =>
  switch (p.term) {
  | Asc(_) => true
  | Cons(_, r) => pat_ends_with_asc(r)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | Wild
  | Atom(_)
  | ListLit(_)
  | Constructor(_, _)
  | Qualified(_, _)
  | Var(_)
  | Tuple(_)
  | LabelLit(_)
  | Parens(_)
  | Projector(_, _)
  | Ap(_, _)
  | TypeParams(_, _) => false
  };

/* A hole can also move across an ascription in a pattern. Compare
   every other member and the rest of the program structurally. */
let same_beside_hole = (seg, term, typed) => {
  let grout =
    Segment.holes(seg)
    |> List.filter_map(~f=(g: Grout.t) =>
         switch (g.shape) {
         | Concave => Some(g.id)
         | Convex => None
         }
       )
    |> Id.Set.of_list;
  let same =
    ReadBack.same_outside_excused(
      ~form=parser_form,
      ~excused_pat=
        p =>
          switch (p.term) {
          | MultiHole(pieces) =>
            /* Only an ascription with a following piece can take that
               piece into its type. Other holes still compare in full. */
            Option.exists(List.drop_last(pieces), ~f=before =>
              List.exists(before, ~f=piece =>
                switch (piece) {
                | Pat(p) => pat_ends_with_asc(p)
                /* Only a pattern ascription can move this boundary. */
                | _ => false
                }
              )
            )
          /* Other patterns have no sequence of pieces to regroup. */
          | _ => false
          },
      ~excused_mod=m => Id.Set.mem(grout, Mod.rep_id(m)),
      ~excused_sig=s => Id.Set.mem(grout, Sig.rep_id(s)),
    );
  same(rejoin_members(grout, typed), term) || same(term, typed);
};

/* Menhir gives each node one id, losing an optional leading plus on
   a sum. Print both with one id, keeping the tokens recorded on holes. */
let words = e =>
  Grammar.map_exp_annotation(
    (a: IdTagged.IdTag.t) =>
      {
        ...IdTagged.IdTag.fresh(),
        /* Let the printer choose whether a label needs quotes in its
           position. A label literal such as `()` must keep them. */
        lexeme: Option.filter(a.lexeme, ~f=t => !Token.is_quoted_label(t)),
      },
    e,
  )
  |> ReadBack.exp_to_segment
  |> Printer.of_segment(~holes="?", ~concave_holes=" ⧖ ", ~refractors=[])
  |> ReadBack.whole_symbols
  |> List.filter(~f=t =>
       !Token.is_projector_invoke(t)
       /* The lexer returns a unit as one token. Only grouping parentheses
          and the placement of holes may differ. */
       && !List.mem(["(", ")", "?", "¿"], t, ~equal=String.equal)
     )
  /* Menhir drops the spelling of numbers (007 becomes 7). */
  |> List.map(~f=t =>
       Token.is_int(t)
         ? Util.Bigint.(to_string(of_string(t)))
         : Token.is_float(t) ? Float.(to_string(of_string(t))) : t
     );

/* At the hole alone, the editor can start a new item or keep a sum's
   leading plus that the grammar took for part of the hole. */
let rec same_words = (parsed, edited) =>
  switch (parsed, edited) {
  | ([], []) => true
  | (["⧖", ...xs], [";" | "⧖", ...ys]) =>
    same_words(xs, ys)
    || (
      switch (ys) {
      | ["+", ...ys] => same_words(xs, ys)
      /* Only the leading plus may belong to the hole. Any other
         token must match in the ordinary comparison above. */
      | _ => false
      }
    )
  | ([x, ...xs], [y, ...ys]) => String.equal(x, y) && same_words(xs, ys)
  /* With just one list exhausted, a word would be lost or added. */
  | _ => false
  };

/* A trigger has its own pair of parentheses. Match just that pair,
   keeping parentheses in its argument and in neighbouring expressions. */
let probe_parts = (~mode, text) => {
  /* A trigger separates tokens even without a gap, as in in^^probe(x).
     Preserve that boundary when reparsing, but never invent spaces
     when comparing the characters the editor kept. */
  let (grouped, replacement) =
    switch (mode) {
    | `Grouped => (true, "^^fold")
    | `Bare => (false, Token.space)
    | `Characters => (false, "")
    };
  /* A gap leaves a written call in the editor, with its own parentheses. */
  let invokes = ((at, t), left) =>
    at + String.length(t) == left && Triggers.is_refractor_trigger(t);
  let rec scan = (stack, probes, omit, tokens) =>
    switch (tokens) {
    /* The lexer gives ^^probe() a single () token. Its empty argument
       prints as ¿, unlike the unit argument in ^^probe(()). For () the
       editor expands only plain names, leaving ^^probe_table() written. */
    | [(_, t) as trigger, (left, "()") as empty, ...rest]
        when
          Poly.equal(mode, `Characters)
          && Token.is_projector_invoke(t)
          && invokes(trigger, left) =>
      scan(stack, [t, ...probes], [empty, trigger, ...omit], rest)
    | [(_, t) as trigger, (at, "(") as left, ...rest]
        when invokes(trigger, at) =>
      let omit = grouped ? [trigger, ...omit] : [left, trigger, ...omit];
      scan([true, ...stack], [t, ...probes], omit, rest);
    | [(_, "("), ...rest] => scan([false, ...stack], probes, omit, rest)
    | [(_, ")") as right, ...rest] =>
      switch (stack) {
      | [probe, ...stack] =>
        scan(
          stack,
          probes,
          probe && !grouped ? [right, ...omit] : omit,
          rest,
        )
      | [] => scan([], probes, omit, rest)
      }
    | [_, ...rest] => scan(stack, probes, omit, rest)
    | [] => (probes, omit)
    };
  let (probes, omit) = scan([], [], [], EditingPrelude.tokens_at(text));
  let bare =
    List.fold(omit, ~init=text, ~f=(s, (at, token)) =>
      String.prefix(s, at)
      ++ replacement
      ++ String.drop_prefix(s, at + String.length(token))
    );
  (probes, bare);
};

/* A fold groups the operand as Menhir does and same_term ignores its
   wrapper, leaving ordinary parentheses visible. Typing expands the
   probe before its neighbours arrive, so check that reading bare. */
let only_probe_grouping = (text, typed, ~agrees) => {
  let reread = mode => editor_zipper(snd(probe_parts(~mode, text)));
  Option.exists(reread(`Bare), ~f=z => same_term(typed, read(segment(z))))
  && Option.exists(reread(`Grouped), ~f=agrees);
};

/* The grammar sees a bare token even for a malformed label such as
   x.^^fold(1). Reread just those tokens without their projectors. */
let same_with_bare_tokens = (editor, ~agrees) => {
  let unfold_token = (p: Base.projector) => {
    let body = Piece.unparenthesize(p.syntax);
    switch (List.filter(body, ~f=p => !Piece.is_secondary(p))) {
    | [Tile({ form: Tok(_), _ })] =>
      /* Removing the wrapper must not join the token to a neighbour,
         as in y.^^fold(a)in or in^^fold(y). */
      [SpaceNormalize.space(), ...body] @ [SpaceNormalize.space()]
    /* Dropping a compound operand's wrapper could change its grouping. */
    | _ => Triggers.projector_to_invoke(p)
    };
  };
  MarkerParse.to_text(~projector_to_segment=unfold_token, editor)
  |> editor_zipper
  |> Option.exists(~f=agrees);
};

let local_disagreement = (text, term, editor) => {
  let seg = segment(editor);
  let typed = read(seg);
  /* Compare the words in the same reading as the tree. In x.^^fold(`a`)
     the bare token is a projection label, but the fold's body on its
     own is a literal and must keep its quotes. */
  let keeps_words = e => same_words(words(term), words(e));
  let at_hole = (seg, e) =>
    hole_after_a_type_or_in_braces(text) && same_beside_hole(seg, term, e);
  let agrees = z => {
    let seg = segment(z);
    let e = read(seg);
    (same_term(term, e) || at_hole(seg, e)) && keeps_words(e);
  };
  let at_fold = z =>
    folded_entry_or_label(text) && same_with_bare_tokens(z, ~agrees);
  at_hole(seg, typed)
  && keeps_words(typed)
  || at_fold(editor)
  || probe_around_an_operator(text)
  && only_probe_grouping(text, typed, ~agrees=z => agrees(z) || at_fold(z));
};

/* Moving a probe can move its parentheses and its trigger. It must keep
   the same triggers and the same words, including quoted contents. */
let same_through_probe = (written, printed) => {
  let (before, text) = probe_parts(~mode=`Characters, written);
  let (after, output) = probe_parts(~mode=`Characters, printed);
  List.equal(String.equal, before, after) && keeps_characters(text, output);
};

let local_text_change = (text, editor) => {
  /* The editor can close a quote and move a probe in the same edit.
     Close it before lexing so its contents stay a single token. */
  let closed = text ++ Option.value(open_quote(text), ~default="");
  let printed = MarkerParse.to_text(editor);
  keeps_characters(closed, printed)
  || (probe_around_an_operator(closed) || probed_type_binder(closed))
  && same_through_probe(closed, printed);
};

type speed =
  | Loads
  /* The grammar reads the text, and FastParse or loading refuses it */
  | NotLanded
  /* The grammar refuses the text */
  | GivesUp;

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
  let editor =
    editor_zipper(text)
    |> Option.value_or_thunk(~default=() =>
         failwith("the editor does not read " ++ text)
       );
  let on_loading = holds =>
    Option.for_all(Result.ok(fast), ~f=((woven, loaded)) =>
      holds(woven, loaded)
    );
  let (excused, broken) =
    [
      ("editor_keeps_the_text", editor_keeps_the_text(~text, ~editor)),
      (
        "loads_the_program",
        on_loading((_, loaded) => loads_the_program(~loaded, ~editor)),
      ),
      (
        "loads_the_text",
        on_loading((_, loaded) => loads_the_text(~loaded, ~editor)),
      ),
      (
        "weaves_the_program",
        Option.is_none(term)
        || on_loading((woven, _) => weaves_the_program(~woven, ~editor)),
      ),
      (
        "parses_the_program",
        Option.for_all(term, ~f=term => parses_the_program(~term, ~editor)),
      ),
    ]
    |> List.filter_map(~f=((property, holds)) =>
         holds ? None : Some(property)
       )
    |> List.partition_tf(~f=property =>
         switch (property) {
         | "parses_the_program" =>
           Option.exists(term, ~f=term =>
             local_disagreement(text, term, editor)
           )
         | "editor_keeps_the_text" => local_text_change(text, editor)
         | _ => false
         }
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
    (typ, "( 5 , { type t =", "} )"),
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

/* All five properties, on random texts. Giving up on everything would satisfy
   the last four, so a share of the texts has to load. */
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

/* Each text of a table has all five properties, and loads fast if it must. */
let table = (~must_load, rows) =>
  List.map(rows, ~f=((name, texts)) =>
    Alcotest.test_case(name, `Quick, () =>
      List.iter(
        texts,
        ~f=text => {
          let { broken, speed, _ } = outcome(text);
          Alcotest.(check(list(string)))(text, [], broken);
          switch (speed) {
          | Loads => ()
          | GivesUp when must_load =>
            Alcotest.fail("the grammar gives up: " ++ text)
          | NotLanded when must_load =>
            Alcotest.fail("FastParse gives up: " ++ text)
          | GivesUp
          | NotLanded => ()
          };
        },
      )
    )
  );

let check_disagreement = (~allowed=false, text, changed) => {
  let editor = Option.value_exn(editor_zipper(text));
  let term = Option.value_exn(menhir_term(changed));
  Alcotest.(check(bool))(
    "the readings differ",
    false,
    parses_the_program(~term, ~editor),
  );
  Alcotest.(check(bool))(
    changed,
    allowed,
    local_disagreement(text, term, editor),
  );
};

let beside_hole =
  Alcotest.test_case(
    "a local disagreement cannot hide a changed neighbour",
    `Quick,
    () => {
      let good = "fun x : A ⧖ B -> 1";
      check_disagreement(~allowed=true, good, good);
      List.iter(
        [
          ("fun () : A ⧖ B -> 1", "fun ? : A ⧖ B -> 1"),
          ("fun () : A ⧖ B -> 1", "fun `()` : A ⧖ B -> 1"),
          ("fun 1 : A ⧖ B -> 1", "fun `1` : A ⧖ B -> 1"),
          ("fun x : A ⧖ () -> 1", "fun x : A ⧖ ? -> 1"),
          ("x : {let x : A ⧖ ()}", "x : {let x : A ⧖ ?}"),
        ],
        ~f=((text, changed)) => {
          check_disagreement(~allowed=true, text, text);
          check_disagreement(text, changed);
        },
      );
      Alcotest.(check(bool))(
        "a moved probe preserves neighbouring literals",
        false,
        same_through_probe(
          {|^^probe(x + 1) * "(a)"|},
          {|^^probe(x + 1 * "a")|},
        ),
      );
      List.iter(
        [
          "fun x : A ⧖ B -> (1)",
          "fun x : A ⧖ B -> f()",
          "fun a :: x : A ⧖ B -> 1",
          "fun `()` : A ⧖ B -> x.`a`",
          "fun x : A ⧖ B -> ^^fold(1)",
          "fun x : A ⧖ B -> fun ^^fold(y) -> y",
          "fun x : A ⧖ B -> 1 : ^^fold(A)",
        ],
        ~f=text =>
        check_disagreement(~allowed=true, text, text)
      );
      check_disagreement(
        "fun a :: x : A ⧖ B -> 1",
        "fun b :: x : A ⧖ B -> 1",
      );
      check_disagreement(
        "fun a :: x : A ⧖ B -> 1",
        "fun a :: x : A ⧖ B -> 2",
      );
      let nested_cons = "fun x : A ⧖ B -> fun a :: y ⧖ () -> 1";
      check_disagreement(~allowed=true, nested_cons, nested_cons);
      check_disagreement(nested_cons, "fun x : A ⧖ B -> fun a :: y ⧖ ? -> 1");
      let nested = "fun x : A ⧖ B -> fun y ⧖ () -> 1";
      check_disagreement(~allowed=true, nested, nested);
      check_disagreement(nested, "fun x : A ⧖ B -> fun y ⧖ ? -> 1");
      check_disagreement("fun x : A ⧖ B -> (1)", good);
      check_disagreement("fun x : A ⧖ B -> 1", "fun x : A ⧖ C -> 1");
      check_disagreement("(5, {let x = 1 ⧖ 2})", "(6, {let x = 1 ⧖ 2})");
      check_disagreement(
        {|("a b", {let x = 1 ⧖ 2})|},
        {|("ab", {let x = 1 ⧖ 2})|},
      );
      check_disagreement("fun x : A ⧖ B -> 1 + 2", "fun x : A ⧖ B -> 1 - 2");
      check_disagreement(
        "fun x : A ⧖ B -> 1 + 2 * 3",
        "fun x : A ⧖ B -> (1 + 2) * 3",
      );
    },
  );

let probe_neighbours =
  Alcotest.test_case(
    "moving a probe keeps adjacent operands and grouping",
    `Quick,
    () => {
      let grouped = "^^probe(x + 1) * (2)";
      check_disagreement(~allowed=true, grouped, grouped);
      List.iter(
        ["", " "],
        ~f=gap => {
          let text = "let x = 1 in" ++ gap ++ "^^probe(x + 1) * 2";
          check_disagreement(~allowed=true, text, text);
          Alcotest.(check(list(string)))(text, [], outcome(text).broken);
        },
      );
      List.iter(
        [
          "fun x : A ⧖ B -> ^^probe(x + 1) * 2",
          "fun x : A ⧖ B -> x.^^fold(a)",
          "(x.^^fold(a), ^^probe(x + 1) * 2)",
          "fun x : A ⧖ B -> (x.^^fold(a), ^^probe(x + 1) * (2))",
        ],
        ~f=text =>
        check_disagreement(~allowed=true, text, text)
      );
      check_disagreement(
        "fun x : A ⧖ B -> (x.^^fold(a), ^^probe(x + 1) * (2))",
        "fun x : A ⧖ B -> (x.^^fold(a), ^^probe(x + 1) * 2)",
      );
      check_disagreement(grouped, "^^probe(x + 1) * 2");
      check_disagreement("1 + ^^probe(x + 1) * ()", "1 + ^^probe(x + 1) * ?");
      check_disagreement("^^probe(x + 1) * ()", "^^probe(x + 1) * ?");
      check_disagreement(
        "^^probe(x + 1) * (2 + 3)",
        "^^probe(x + 1) * 2 + 3",
      );
    },
  );

let probe_text =
  Alcotest.test_case(
    "moving a probe preserves its trigger, quotes and other parentheses",
    `Quick,
    () => {
      List.iter(
        [
          {|^^probe(x + 1) * "a|},
          "^^probe(x + 1) * #a",
          "^^probe(x + 1) * `a",
          "^^probe(x + 1) * ^^probe()",
          "^^probe(x + 1) * ^^probe_table()",
        ],
        ~f=text =>
        Alcotest.(check(list(string)))(text, [], outcome(text).broken)
      );
      let open_string = {|^^probe(x + 1) * "a|};
      Alcotest.(check(bool))(
        "closing a quote preserves the literal",
        false,
        local_text_change(
          open_string,
          Option.value_exn(editor_zipper({|^^probe(x + 1) * "a¿"|})),
        ),
      );
      let changed = (text, other) =>
        Alcotest.(check(bool))(
          other,
          false,
          same_through_probe(text, other),
        );
      changed("^^probe(x + 1) * (2 + 3)", "^^probe(x + 1) * 2 + 3");
      changed({|^^probe(x + 1) * "a"|}, {|^^probe(x + 1 * "a¿")|});
      changed("^^probe(x + 1) * 2", "^^statics(x + 1 * 2)");
      let spaced = "^^probe(x + 1) * ^^probe (2)";
      Alcotest.(check(bool))(
        "the second call stays written when the first probe moves",
        true,
        local_text_change(spaced, Option.value_exn(editor_zipper(spaced))),
      );
      changed(spaced, "^^probe(x + 1 *  ^^probe(2))");
      let empty = "^^probe(x + 1) * ^^probe()";
      changed(empty, "^^probe(x + 1 * ^^probe(()))");
      changed(empty, "^^probe(x + 1 * ^^statics(¿))");
      changed(
        "^^probe(x + 1) * ^^probe_table()",
        "^^probe(x + 1 * ^^probe_table(¿))",
      );
    },
  );

let tests = (
  "MenhirParser: reads as the editor or gives up",
  table(found, ~must_load=false)
  @ table(agree, ~must_load=true)
  @ [
    Alcotest.test_case(
      "A module keeps its type before a stray unit", `Quick, () =>
      List.iter(
        ["x:{module M : Int ()}", "x:{module _ : Int ()}"],
        ~f=text => {
          ignore(module_with_int_type(text));
          let z = Option.value_exn(editor_zipper(text));
          /* The unit is a new operand, never a call on Int. Check the
             mold as well as the annotation that survives recovery. */
          let units =
            EditingPrelude.find_tiles(
              Tile.is_empty_tuple_shaped,
              segment(z),
            );
          Alcotest.(check(list(testable(Sort.pp, Sort.equal))))(
            text,
            [Sort.Exp],
            List.map(units, ~f=t => Tile.mold(t).out),
          );
        },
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
    beside_hole,
    probe_neighbours,
    Alcotest.test_case(
      "folds preserve grouping in neighbouring operands",
      `Quick,
      () => {
        let label = "(x.^^fold(a), 1 + 2 * 3)";
        let entry = "type t = A + ^^fold(B) in 1 + 2 * 3";
        check_disagreement(~allowed=true, label, label);
        check_disagreement(~allowed=true, "x.^^fold(1)", "x.^^fold(1)");
        check_disagreement("x.^^fold(`a`)", "x.^^fold(`b`)");
        check_disagreement("x : A..^^fold(a)", "x : A..^^fold(b)");
        check_disagreement("x : F@<A>.^^fold(a)", "x : F@<A>.^^fold(b)");
        check_disagreement(~allowed=true, entry, entry);
        List.iter(
          [
            "let x = y.^^fold(a)in x",
            "x.^^fold(`a`)",
            "x : A.^^fold(`a`)",
            "x : A..^^fold(a)",
            "x : A..^^fold(`a`)",
            "x : F@<A>.^^fold(a)",
            "x@<A>.^^fold(`a`)",
            "^^probe(x + 1) * x.^^fold(`a`)",
            "let x = y.^^fold(a) in x",
            "type t = A + ^^fold(B)in 1",
            "let x = 1 in^^fold(y) + z.^^fold(a)",
            "let x = y.^^fold(a)in^^probe(x + 1) * 2",
          ],
          ~f=text => {
            check_disagreement(~allowed=true, text, text);
            Alcotest.(check(list(string)))(text, [], outcome(text).broken);
          },
        );
        check_disagreement(label, "(x.^^fold(a), (1 + 2) * 3)");
        check_disagreement(entry, "type t = A + ^^fold(B) in (1 + 2) * 3");
        check_disagreement("(x.^^fold(a), ^^fold(1 + 2) * 3)", label);
      },
    ),
    Alcotest.test_case(
      "a hole preserves other module and signature members",
      `Quick,
      () => {
        check_disagreement(
          "(5, {let x = 1 ⧖ 2; let y = ()})",
          "(5, {let x = 1 ⧖ 2; let y = ?})",
        );
        check_disagreement(
          "{let x = 1 ⧖ 2; let y = 1 + 2 * 3}",
          "{let x = 1 ⧖ 2; let y = (1 + 2) * 3}",
        );
        check_disagreement(
          "{let x = 1 ⧖ 2; let y = (3)}",
          "{let x = 1 ⧖ 2; let y = 3}",
        );
        check_disagreement(
          "x : {let x : A ⧖ B; let y : (Int)}",
          "x : {let x : A ⧖ B; let y : Int}",
        );
        let split = "x : {let x : A ⧖ B; let y : ()}";
        check_disagreement(~allowed=true, split, split);
        check_disagreement(split, "x : {let x : A ⧖ B; let y : ?}");
        let nullary = "(f(), x : {let x : A ⧖ B})";
        check_disagreement(~allowed=true, nullary, nullary);
      },
    ),
    probe_text,
  ]
  @ random_texts,
);
