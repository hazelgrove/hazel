/* Mutate a print at token boundaries. The parser law also changes the
   gaps arbitrarily and tries unedited prints. The layout law needs real
   line breaks and at least one edit. */
open Haz3lcore;

let stray_tokens =
  List.concat_map(
    ~f=String.split(~on=' '),
    [
      "( ) () [ ] [] { } {} , ; : :: -> . ... + - * / ** ! = | => @ @< > |>",
      "< == +. -. && ++ ? ? ¿ ¿ ⧖ ⧖ ⧖ _ ^o^ $_$ ?_? x a' x1 A Ab1 Int Void",
      "Unknown Internal 1 007 1_0 1. 1.5 1e3 true \"s\" \"a\nb\" \"a\\\" `l` `a-b` ^x ^^fold(",
      "é Ćtr ^é ^Ć x\xc2\xa0y",
      "let in type module theorem use fun fix forall poly abs rec typfun if then",
      "else case end test hint eval proof_of proof_object undefined",
    ],
  );

let delimiters = [
  ")",
  "]",
  "}",
  "in",
  "then",
  "else",
  "=",
  "->",
  "=>",
  "end",
];
let quoted = [{|"s"|}, "`l`", "#c#"];
let strays = ["zz", "7", "true"] @ quoted;

let change = (~loose=false, seed, render): list(FastParse.tok) => {
  let st = Stdlib.Random.State.make([|seed|]);
  let int = n => Stdlib.Random.State.int(st, max(n, 1));
  let printed = render(int);
  switch (FastParse.lex_with_gaps(printed)) {
  | None => [
      {
        gap: "",
        text: printed,
      },
    ]
  | Some({ toks: tokens, trailing_gap: trailing, _ }) =>
    let tokens =
      List.map(tokens, ~f=(t: FastParse.tok) =>
        String.equal(t.gap, " ") && int(4) == 0
          ? {
            ...t,
            gap: "\n",
          }
          : t
      );
    let token = (text): FastParse.tok => {
      gap: " ",
      text,
    };
    let insert = (i, extra, tokens: list(FastParse.tok)) =>
      List.take(tokens, i) @ extra @ List.drop(tokens, i);
    let insert_at = (i, tok, tokens) => insert(i, [tok], tokens);
    let edit = (tokens: list(FastParse.tok)) => {
      let n = List.length(tokens);
      switch (int(loose ? 10 : 6)) {
      | 0 =>
        let at =
          List.filter_mapi(tokens, ~f=(i, t) =>
            List.mem(delimiters, t.text, ~equal=String.equal)
              ? Some(i) : None
          );
        switch (at) {
        | [] => tokens
        | _ =>
          let i = List.nth_exn(at, int(List.length(at)));
          List.filteri(tokens, ~f=(j, _) => j != i);
        };
      | 1 =>
        let stray = List.nth_exn(strays, int(List.length(strays)));
        let is_quoted = text =>
          List.exists(["\"", "`", "#"], ~f=prefix =>
            String.is_prefix(text, ~prefix)
          );
        let after_quoted =
          List.filter_mapi(tokens, ~f=(i, t) =>
            is_quoted(t.text) ? Some(i + 1) : None
          );
        /* A string, label or comment often comes right after another,
           `"a""s"`: seldom so by chance, and a quote there has to open it. */
        is_quoted(stray) && !List.is_empty(after_quoted) && int(2) == 0
          ? insert_at(
              List.nth_exn(after_quoted, int(List.length(after_quoted))),
              {
                gap: "",
                text: stray,
              },
              tokens,
            )
          : insert_at(int(n + 1), token(stray), tokens);
      | 2 => insert_at(int(n + 1), token("==="), tokens)
      | 3 =>
        /* A second rule started in a pattern, or a stray item before
           the end of a module. Neither needs a valid program of its own. */
        let at =
          List.filter_mapi(tokens, ~f=(i, t) =>
            switch (t.text) {
            | "=>"
            | "}" => Some((i, t.text))
            | _ => None
            }
          );
        switch (at) {
        | [_, ..._] when int(2) == 0 =>
          let (i, before) = List.nth_exn(at, int(List.length(at)));
          let extra =
            String.equal(before, "=>")
              ? ["|", "_", "=>", "w"] : [int(2) == 0 ? "?" : "^w^"];
          insert(i, List.map(extra, ~f=token), tokens);
        | _ => insert_at(int(n) + 1, token("w"), tokens)
        };
      | 4 => insert_at(int(n + 1), token(int(2) == 0 ? "(" : ")"), tokens)
      | _ =>
        let (before, after) = List.split_n(tokens, int(n + 1));
        let stray =
          token(
            List.nth_exn(stray_tokens, int(List.length(stray_tokens))),
          );
        let rest = List.drop(after, 1);
        switch (int(4)) {
        | 0 => before @ rest
        | 1 => before @ [stray, ...rest]
        | _ => before @ [stray, ...after]
        };
      };
    };
    let rec edits = (k, tokens) =>
      k == 0 ? tokens : edits(k - 1, edit(tokens));
    let count = loose && int(3) == 0 ? 0 : 1 + int(3);
    let tokens = edits(count, tokens);
    String.is_empty(trailing)
      ? tokens
      : tokens
        @ [
          {
            FastParse.gap: trailing,
            text: "",
          },
        ];
  };
};

let text_of = tokens =>
  String.concat(List.map(tokens, ~f=(t: FastParse.tok) => t.gap ++ t.text));

let text = (seed, exp) =>
  change(seed, int =>
    int(2) == 0
      ? Printer.of_segment(
          ~holes="?",
          PrettySegment.prettify(
            ~width=20 + int(60),
            ReadBack.exp_to_segment(exp),
          ),
        )
      : ReadBack.defensive_print(exp)
  )
  |> text_of;

/* Start another definition before the generated item. A stray word before
   its keyword can make it an expression among signature items. */
let interrupt_item = (seed, exp) => {
  let printed = ReadBack.defensive_print(exp);
  let keyword = List.nth_exn(["let", "module", "type"], seed mod 3);
  String.substr_replace_first(
    printed,
    ~pattern="{ ",
    ~with_="{ w " ++ keyword ++ "\n",
  );
};

let programs = (~size, ~fuel=?, ()) => {
  let changed = (~items, edit) =>
    QCheck.pair(
      QCheck_Util.arb_exp_full(~size, ~fuel?, ~items, ()),
      QCheck.nat_small,
    )
    |> QCheck.map(((exp, seed)) => edit(seed, exp));
  QCheck.oneof([
    changed(~items=false, text),
    changed(~items=true, interrupt_item),
  ])
  |> QCheck.set_print(Fn.id);
};
