open Haz3lcore;
open Reading;

/* The named exceptions to Reading.reads_alike. Each is about the dispute it
   covers and nothing else. Test_TypingOrder.misreadings has an example of each,
   which fails once the exception is no longer needed. */

let in_either = ({ fresh, got }: dispute, test) =>
  List.exists(fresh @ got, ~f=test);

let is_compound = (t: token) =>
  switch (t.form) {
  | Compound(_) => true
  | Tok(_)
  | TokInfix(_) => false
  };

/* A delimiter whose form is not finished, or which is of no form */
let is_loose = (t: token) =>
  List.length(t.shards) < List.length(Form.label_of(t.form))
  || !is_compound(t)
  && is_member(later_delimiters, t.word);

/* Two tokens of the one reading where the other has one */
let divides = (whole: token, parts: list(token)) =>
  List.count(parts, ~f=t => whole.at <= t.at && stop(t) <= stop(whole)) > 1
  || List.exists(parts, ~f=t =>
       t.at == whole.at
       && stop(t) < stop(whole)
       && String.is_prefix(whole.word, ~prefix=t.word)
     );

let is_symbol = word =>
  !String.exists(word, ~f=c => Char.is_alphanum(c) || Char.equal(c, '_'));

/* The `(` and `)` of `()`, with a hole between them that no text shows */
let empty_pair = {
  name: "an empty pair with a hole in it",
  covers: ({ fresh, got }) =>
    List.exists(
      fresh,
      ~f=t => {
        let part = i =>
          List.exists(got, ~f=t' =>
            t'.at == t.at + i && Char.equal(t'.word.[0], t.word.[i])
          );
        is_member(empty_pairs, t.word) && part(0) && part(1);
      },
    ),
};

/* The `.2` that is left of `1.2`, and `.2a` of `1.2a` */
let rest_of_a_decimal = {
  name: "the rest of a decimal",
  covers: ({ fresh, got }) =>
    List.exists(got, ~f=t =>
      String.length(t.word) > 1
      && Char.equal(t.word.[0], '.')
      && Char.is_digit(t.word.[1])
      && List.exists(fresh, ~f=t' =>
           t'.at == t.at && String.equal(t'.word, ".")
         )
    ),
};

/* `1fun`, typed into `1.2`: the `1f` stands alone, and is no word */
let letters_in_a_decimal = {
  name: "letters typed into a decimal",
  covers: ({ fresh, got }) =>
    List.exists(fresh, ~f=t => divides(t, got))
    && List.exists(got, ~f=t =>
         Char.is_digit(t.word.[0])
         && List.is_empty(Form.base_candidates([t.word]))
       ),
};

/* `endhint`, once `end` and `hint` */
let words_that_meet = {
  name: "two words that meet",
  covers: ({ fresh, got }) =>
    List.exists(fresh, ~f=t => !is_symbol(t.word) && divides(t, got)),
};

/* `=-`, once `=` and `-`: the subject of #2695 */
let symbols_that_meet = {
  name: "two symbols that meet (#2695)",
  covers: ({ fresh, got }) =>
    List.exists(fresh, ~f=t => is_symbol(t.word) && divides(t, got)),
};

/* The same word at one place, of another form in the other reading */
let is_of_two_forms = ({ fresh, got }: dispute, test) =>
  List.exists(fresh, ~f=t =>
    List.exists(got, ~f=t' =>
      t.at == t'.at
      && String.equal(t.word, t'.word)
      && !Poly.equal(t.form, t'.form)
      && (test(t) || test(t'))
    )
  );

/* `| b => c`, which only a `case` has */
let rule_of_a_case = {
  name: "a rule of a case (F18)",
  covers: __x =>
    is_of_two_forms(__x, t => Poly.equal(t.form, Form.Compound(Rule))),
};

/* `let x = 1` between braces, which are a module or a signature: so with the
   loose `}` before them of `case {x | 1 => end M :} a = {let y = 1}`, where
   the `case` has the `end` in the one reading and the braces in the other */
let item_of_a_module = {
  name: "an item of a module or a signature",
  covers: __x =>
    is_of_two_forms(__x, t =>
      is_member(["let", "module", "type"], t.word)
      && List.mem([Sort.Mod, Sig], t.sort, ~equal=Sort.equal)
    ),
};

/* `rec a -> a`, which only a type or a derivation has */
let word_of_a_type = {
  name: "a word of a type or a derivation (F18)",
  covers: __x =>
    is_of_two_forms(__x, t =>
      !is_symbol(t.word)
      && Form.Expansion.is_leading(t.word)
      && Option.is_none(Form.Expansion.try_get(Exp, t.word))
    ),
};

/* The `=` of a `let`, where there is another `=` of a label: a form has the one
   in the one reading and the other in the other, where each is else alone. So
   with the `->` of a function and of a type, and the `>` of `@<` and of an
   order. */
let delimiter_with_a_double = {
  name: "a delimiter with a double",
  covers: ({ fresh, got }) => {
    let is_later = (t: token) => t.shard > 0;
    let alone_in = (tokens, t: token) =>
      List.exists(tokens, ~f=(t': token) =>
        t'.at == t.at
        && String.equal(t'.word, t.word)
        && List.length(Form.label_of(t'.form)) == 1
      );
    List.exists(fresh, ~f=t =>
      List.exists(got, ~f=t' =>
        is_later(t)
        && is_later(t')
        && t.at != t'.at
        && String.equal(t.word, t'.word)
        && alone_in(got, t)
        && alone_in(fresh, t')
      )
    );
  },
};

/* `end` where two forms lack theirs, or one that no form lacks */
let loose_delimiter = {
  name: "a loose delimiter",
  covers: __x => in_either(__x, is_loose),
};

/* The first that covers a dispute is counted. */
let all = [
  empty_pair,
  rest_of_a_decimal,
  letters_in_a_decimal,
  words_that_meet,
  symbols_that_meet,
  rule_of_a_case,
  item_of_a_module,
  word_of_a_type,
  loose_delimiter,
  delimiter_with_a_double,
];
