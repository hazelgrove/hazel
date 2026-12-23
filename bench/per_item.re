/* What an edit costs per-item statics (DefStatics): the time of the first
   check of a program and of the check after an edit to one item, and how
   many items the edit checks again.

   Usage: node per_item.bc.js [PROGRAM.hz], from the repository's root;
   the program is hazel-programs/mega/mega-1k.hz by default */

open Haz3lcore;
open Language;

let settings = CoreSettings.on;
let now = (): float => Unix.gettimeofday() *. 1000.;
let median = xs => {
  let xs = List.sort(compare, xs);
  List.nth(xs, List.length(xs) / 2);
};

/* [n] definitions, a type, a function or a use of both at a time, as
   programs mix them */
let line = (~aliases: bool, i: int): string => {
  let s = string_of_int;
  let row = "(a=Int, b=Bool)";
  let row_of = i => aliases ? "T" ++ s(i) : row;
  let prev = i < 5 ? "0" : "x" ++ s(i / 5 * 5 - 4);
  switch (i mod 5) {
  | 0 =>
    (aliases ? "type T" ++ s(i) ++ " = " ++ row : "let t" ++ s(i) ++ " = 0")
    ++ " in"
  | 1 => "let x" ++ s(i) ++ " = " ++ prev ++ " + " ++ s(i) ++ " in"
  | 2 =>
    "let r"
    ++ s(i)
    ++ " : "
    ++ row_of(i - 2)
    ++ " = (a=x"
    ++ s(i - 1)
    ++ ", b=true) in"
  | 3 =>
    "let f"
    ++ s(i)
    ++ " = fun (r : "
    ++ row_of(i - 3)
    ++ ") -> if r.b then r.a else x"
    ++ s(i - 2)
    ++ " in"
  | _ =>
    "let y" ++ s(i) ++ " = f" ++ s(i - 1) ++ "(r" ++ s(i - 2) ++ ") + 1 in"
  };
};
let program = (~aliases, n): string =>
  String.concat("\n", List.init(n, line(~aliases))) ++ "\n0";

/* the term of the edited program, its items the ones of [term] but for the
   edited one, as the editor's parse has them */
let term_of = (src: string): Exp.t =>
  switch (PersistentZipper.parse_text(~source="per_item", ~root=Exp, src)) {
  | Some(z) => MakeTerm.from_zip_for_sem(z, ~root=Exp).term
  | None => failwith("unparsed")
  };

let rebuild = (e: Exp.t, body: Exp.t): Exp.t => {
  ...e,
  term:
    switch (e.term) {
    | Let(p, d, _) => Let(p, d, body)
    | TyAlias(t, y, _) => TyAlias(t, y, body)
    | t => t
    },
};
let body = (e: Exp.t) =>
  switch (e.term) {
  | Let(_, _, b)
  | TyAlias(_, _, b) => Some(b)
  | _ => None
  };
/* [e]'s item [i], its first definition [def] swapped in */
let rec swap = (e: Exp.t, i: int, f: Exp.t => Exp.t): Exp.t =>
  i == 0
    ? f(e)
    : (
      switch (body(e)) {
      | Some(b) => rebuild(e, swap(b, i - 1, f))
      | None => e
      }
    );
let def_of = (src: string): Exp.t =>
  switch (term_of(src ++ " in 0").term) {
  | Let(_, d, _) => d
  | _ => failwith("no definition")
  };
let with_def = (src: string, e: Exp.t): Exp.t => {
  ...e,
  term:
    switch (e.term) {
    | Let(p, _, b) => Let(p, def_of(src), b)
    | t => t
    },
};

let report = (what, times, items) =>
  Printf.printf("%-52s %8.1f ms  items %s\n%!", what, median(times), items);

let run = (what, before: Exp.t, edits: list(Exp.t)) => {
  let times = ref([]);
  let items = ref(0);
  ignore(
    List.fold_left(
      (prev, term) => {
        let t0 = now();
        let t = DefStatics.calc(~settings, ~prev, term);
        times := [now() -. t0, ...times^];
        items := DefStatics.last_analyzed^;
        t;
      },
      DefStatics.calc(~settings, before),
      edits,
    ),
  );
  report(what, times^, string_of_int(items^));
};

let first_check = (term: Exp.t): unit => {
  let cold =
    List.init(
      3,
      _ => {
        let t0 = now();
        ignore(DefStatics.calc(~settings, term));
        now() -. t0;
      },
    );
  report("first check", cold, string_of_int(DefStatics.last_analyzed^));
};

/* [head] put above the program, taken away, and so on */
let on_top = (term: Exp.t, what, head) => {
  let over = rebuild(term_of(head ++ " in 0"), term);
  run(what, term, List.init(15, k => k mod 2 == 0 ? over : term));
};

/* [e] with [k] for its [at]th whole number, what is around the others the
   same objects, as the editor's parse has them; and how many there are */
let with_number = (~at: int, k: int, e: Exp.t): (Exp.t, int) => {
  let (seen, changed) = (ref(0), ref(0));
  let keep = (cont, x) => {
    let before = changed^;
    let x' = cont(x);
    changed^ == before ? x : x';
  };
  let e =
    Exp.map_term(
      ~f_exp=
        (cont, e: Exp.t) =>
          switch (e.term) {
          | Atom(Int(_)) =>
            incr(seen);
            seen^ == at
              ? {
                incr(changed);
                {
                  ...e,
                  term: Atom(Int(Util.Bigint.of_int(k))),
                };
              }
              : e;
          | _ => keep(cont, e)
          },
      ~f_mod=keep,
      e,
    );
  (e, seen^);
};

let real_program = (path: string): unit => {
  let src = In_channel.with_open_bin(path, In_channel.input_all);
  let term = term_of(src);
  print_endline(path);
  first_check(term);
  let (_, numbers) = with_number(~at=0, 0, term);
  run(
    "the whole number in the middle",
    term,
    List.init(15, k => fst(with_number(~at=numbers / 2, 100 + k, term))),
  );
  on_top(
    term,
    "a new type at the top, a name nobody uses",
    "type Fresh = Int",
  );
  on_top(term, "a new definition at the top", "let fresh = 1");
};

let mixed = (~aliases): unit => {
  let n = 1000;
  let term = term_of(program(~aliases, n));
  Printf.printf(
    "%d definitions, %s\n%!",
    n,
    aliases ? "one in five a type" : "no types",
  );
  first_check(term);
  let edits = (i, f) => List.init(9, k => swap(term, i, with_def(f(k))));
  /* item 501 is `let x501 = x496 + 501` */
  run(
    "a digit in the middle, same type",
    term,
    edits(501, k => "let x = x496 + " ++ string_of_int(k)),
  );
  run(
    "in the middle, another type each time",
    term,
    edits(501, k => k mod 2 == 0 ? "let x = true" : "let x = x496 + 1"),
  );
  run(
    "at the top, another type each time",
    term,
    edits(1, k => k mod 2 == 0 ? "let x = true" : "let x = 0 + 1"),
  );
  on_top(
    term,
    "a new type at the top, a name nobody uses",
    "type Fresh = Int",
  );
  on_top(
    term,
    "a new type at the top, the name of one below",
    "type T500 = Int",
  );
  on_top(
    term,
    "a new definition at the top, a name nobody uses",
    "let fresh = 1",
  );
};

let () = {
  real_program(
    Array.length(Sys.argv) > 1
      ? Sys.argv[1] : "hazel-programs/mega/mega-1k.hz",
  );
  mixed(~aliases=true);
  mixed(~aliases=false);
};
