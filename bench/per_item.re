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

/* [n] modules, each with a use of what it has. With [seal], a signature hides
   its type; without, the uses see it. One in five goes by another name too, and
   one in five has a type made of the module's before it */
let modules = (~seal: bool, n: int): string => {
  let one = i => {
    let s = string_of_int;
    let m = "M" ++ s(i);
    let name = i mod 5 == 1 ? "B" ++ s(i) : m;
    let signature = " : { type T; type F(a); let start : T; let next : T -> T; let both : F(T); let n : Int }";
    "module "
    ++ m
    ++ (seal ? signature : "")
    ++ " = {\n  type T = Int;\n  type F(a) = (a, "
    ++ (i mod 5 == 2 ? "M" ++ s(i - 1) ++ ".T" : "Bool")
    ++ ");\n  let start : T = ?;\n  let next = fun (z : T) -> z;\n  let both : F(T) = ?;\n  let n = "
    ++ s(i)
    ++ "\n} in\n"
    ++ (i mod 5 == 1 ? "module " ++ name ++ " = " ++ m ++ " in\n" : "")
    ++ "let v"
    ++ s(i)
    ++ " : "
    ++ m
    ++ ".T = "
    ++ name
    ++ ".next("
    ++ name
    ++ ".start) in\nlet w"
    ++ s(i)
    ++ " = "
    ++ name
    ++ ".n"
    ++ (i == 0 ? "" : " + w" ++ s(i - 1))
    ++ " in";
  };
  String.concat("\n", List.init(n, one)) ++ "\n0";
};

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
  let thrice = check =>
    List.init(
      3,
      _ => {
        let t0 = now();
        check();
        now() -. t0;
      },
    );
  let cold = thrice(() => ignore(DefStatics.calc(~settings, term)));
  report("first check", cold, string_of_int(DefStatics.last_analyzed^));
  let whole =
    thrice(() =>
      ignore(Statics.mk_unmemoized(settings, DefStatics.ctx0, term))
    );
  report("the whole program at once, not by items", whole, "all");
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

/* [e] with [ty] for what its [at]th type member is defined as */
let with_type_member = (~at: int, ty: Typ.t, e: Exp.t): Exp.t => {
  let (seen, changed) = (ref(0), ref(0));
  let keep = (cont, x) => {
    let before = changed^;
    let x' = cont(x);
    changed^ == before ? x : x';
  };
  Exp.map_term(
    ~f_exp=keep,
    ~f_mod=
      (cont, m: Mod.t) =>
        switch (m.term) {
        | ModType(name, _) =>
          incr(seen);
          seen^ == at
            ? {
              incr(changed);
              {
                ...m,
                term: ModType(name, ty),
              };
            }
            : m;
        | _ => keep(cont, m)
        },
    e,
  );
};

let of_modules = (~seal): unit => {
  let n = 200;
  let term = term_of(modules(~seal, n));
  Printf.printf(
    "%d modules, %s\n%!",
    n,
    seal ? "each with a signature that hides its types" : "without signatures",
  );
  first_check(term);
  /* a module has two type members, and one whole number */
  run(
    "a digit in the middle",
    term,
    List.init(9, k => fst(with_number(~at=n / 2 + 2, 100 + k, term))),
  );
  let type_ = (name: string) =>
    switch (term_of("type T = " ++ name ++ " in 0").term) {
    | TyAlias(_, ty, _) => ty
    | _ => failwith("no type")
    };
  run(
    "the type of a module in the middle",
    term,
    List.init(9, k =>
      with_type_member(
        ~at=2 * (n / 2 + 1) + 1,
        type_(k mod 2 == 0 ? "Bool" : "Int"),
        term,
      )
    ),
  );
  run(
    "the type of the first module",
    term,
    List.init(9, k =>
      with_type_member(~at=1, type_(k mod 2 == 0 ? "Bool" : "Int"), term)
    ),
  );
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
  of_modules(~seal=true);
  of_modules(~seal=false);
};
