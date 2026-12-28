open Haz3lcore;
open Reading;

/* The named exceptions to Reading.reads_alike. Each is about the dispute it
   covers and nothing else. Test_TypingOrder.misreadings has an example of each,
   which fails once the exception is no longer needed. */

let in_either = ({ fresh, got, _ }: dispute, test) =>
  List.exists(fresh @ got, ~f=test);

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
  covers: ({ fresh, got, _ }) =>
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

/* `endhint`, once `end` and `hint` */
let words_that_meet = {
  name: "two words that meet",
  covers: ({ fresh, got, _ }) =>
    List.exists(fresh, ~f=t => !is_symbol(t.word) && divides(t, got)),
};

/* The same word at one place, of another form in the other reading */
let is_of_two_forms = ({ fresh, got, _ }: dispute, test) =>
  List.exists(fresh, ~f=t =>
    List.exists(got, ~f=t' =>
      t.at == t'.at
      && String.equal(t.word, t'.word)
      && !Poly.equal(t.form, t'.form)
      && (test(t) || test(t'))
    )
  );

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

/* `end` where two forms lack theirs, or one that no form lacks. While a program
   is unfinished, a form that was finished keeps its delimiters, and what hangs on
   it, such as a probe. */
let loose_delimiter = {
  name: "a loose delimiter",
  covers: dispute => !dispute.finished && in_either(dispute, is_loose),
};

/* The first that covers a dispute is counted. */
let all = [empty_pair, words_that_meet, item_of_a_module, loose_delimiter];
