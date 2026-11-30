/* (^ticket(915), trial/915-cells: ^report(73) section 6, prototyped) Arrays a page keeps, cells that name one of their
   elements, and actions that read and write cells, in order, when run. Steps 1 and 2 of the proposal, as builtins only:

   - Floats32, Bytes and Ints32 are builtin names the statics hold abstract, consistent with themselves and with ?;
     Cell(T) and Act(T) are builtin type constructors with a parameter (Typ.parameterized, the type Named), invariant
     in it, as List (trial/915-cells-types); the builtins' own types are gradual where an array's element type or an
     action's answer goes (an array's element type is not in its type yet);
   - here, in the interpreter, an array is a handle (the constructor %arr:N) to contents kept in [arrays]; a cell and
     each action are constructors (%Cell, %Get, %Set, %Pure, %Bind, %Each) built by the builtins, which do nothing;
     run_act does an action, a step at a time, in order;
   - hazel-jit (HazelJit.re) compiles an action written out to statements on the arrays themselves (action mode), and
     has the same builtins in its runtime for an action used as a value.

   then is a keyword, so the proposal's then is bind here. */
open BuiltinsUtil;
module Fresh = IdTagged.FreshGrammar;

open Fresh.Typ;

/* (^ticket(915), trial/915-cells-types) Cell(T) and Act(T) */
let cell_of = (t: Typ.t): Typ.t => named("Cell", [t]);
let act_of = (t: Typ.t): Typ.t => named("Act", [t]);
let q = (): Typ.t => unknown(Internal);

/* the arrays' kinds: a Float32Array, a Uint8Array, an Int32Array */
type kind =
  | F32
  | U8
  | I32;

/* the interpreter's arrays, by handle; a page's array crossing into interpreted code is copied in, and back out after
   the action that wrote it has run (HazelLibCore) */
let arrays: Stdlib.Hashtbl.t(int, (kind, array(float))) =
  Stdlib.Hashtbl.create(16);
let next = ref(0);

/* (^ticket(915), trial/915-cells-holes) The store, as an evaluation sees it.

   A run that stops leaves the store as it was. run_act writes the table in place as it steps an action, so a run that
   stops (at a hole, or an index out of bounds) would leave the writes it made before it stopped; the program evaluated
   again once the hole is filled, on the same arrays (a page's, or a program's own that a function the page holds closes
   over), would see them, and answer as no complete program does. So an evaluation (Evaluator.evaluate) and a page's
   call (HazelLibCore's PageArrays.call) are each a transaction: each write in it is noted with the element's old value;
   when it ends, if a run in it stopped, the elements it wrote are put back, newest first, and the transaction round it
   is told it stopped too; if none did, its notes go to the transaction round it, which may yet stop. Outside one (the
   stepper; the worker's sliced evaluation, whose arrays are its own and made afresh each time) nothing is noted.

   touches counts every use of the table (an array made, adopted, read, written, measured): the incremental evaluator
   keeps no result for a part of the program whose evaluation used it (Evaluator's eval_4_reuse), so the next evaluation
   makes its arrays afresh and runs its actions again, rather than reuse a handle to an array the last one wrote. */
let touches = ref(0);
type transaction = {
  mutable undo: list((array(float), int, float)),
  mutable stopped: bool,
};
let transactions: ref(list(transaction)) = ref([]);
let note_write = (xs: array(float), i: int): unit =>
  switch (transactions^) {
  | [t, ..._] => t.undo = [(xs, i, xs[i]), ...t.undo]
  | [] => ()
  };
let note_stop = (): unit =>
  switch (transactions^) {
  | [t, ..._] => t.stopped = true
  | [] => ()
  };
let undo = (t: transaction): unit => {
  List.iter(t.undo, ~f=((xs, i, x)) => xs[i] = x);
  t.undo = [];
};
/* the store as it was when the innermost transaction began, if a run in it stopped (before a page's arrays get the
   table's contents back) */
let undo_if_stopped = (): unit =>
  switch (transactions^) {
  | [t, ..._] when t.stopped => undo(t)
  | _ => ()
  };
let transaction = (f: unit => 'a): 'a => {
  let t = {
    undo: [],
    stopped: false,
  };
  transactions := [t, ...transactions^];
  let close = (~failed: bool) => {
    transactions :=
      (
        switch (transactions^) {
        | [_, ...rest] => rest
        | [] => []
        }
      );
    if (failed || t.stopped) {
      undo(t);
      note_stop();
    } else {
      switch (transactions^) {
      | [outer, ..._] => outer.undo = t.undo @ outer.undo
      | [] => ()
      };
    };
  };
  switch (f()) {
  | v =>
    close(~failed=false);
    v;
  | exception e =>
    close(~failed=true);
    raise(e);
  };
};

/* Cell and Act are not here: they take a parameter, so they are Named types (Typ.parameterized), not names */
let type_names = ["Floats32", "Bytes", "Ints32"];
let ctx_entries: list(Ctx.entry) =
  List.map(type_names, ~f=name =>
    Ctx.TVarEntry({
      name,
      id: Id.invalid,
      kind: Ctx.Abstract,
    })
  );

let handle_prefix = "%arr:";
let rec peel = (d: DHExp.t): DHExp.t =>
  switch (DHExp.term_of(d)) {
  | Asc(d, _)
  | Parens(d) => peel(d)
  | _ => d
  };
let handle_of = (d: DHExp.t): option(int) =>
  switch (DHExp.term_of(peel(d))) {
  | Constructor(name, _)
      when
        String.length(name) > String.length(handle_prefix)
        && String.equal(
             String.sub(name, ~pos=0, ~len=String.length(handle_prefix)),
             handle_prefix,
           ) =>
    Int.of_string_opt(
      String.sub(
        name,
        ~pos=String.length(handle_prefix),
        ~len=String.length(name) - String.length(handle_prefix),
      ),
    )
  | _ => None
  };
let new_array = (k: kind, n: int): DHExp.t => {
  incr(touches);
  let h = next^;
  next := h + 1;
  Stdlib.Hashtbl.replace(arrays, h, (k, Array.create(~len=max(n, 0), 0.)));
  Fresh.Exp.constructor(handle_prefix ++ string_of_int(h), None);
};
/* an existing array's contents under a new handle (the page boundary) */
let adopt = (k: kind, xs: array(float)): (int, DHExp.t) => {
  incr(touches);
  let h = next^;
  next := h + 1;
  Stdlib.Hashtbl.replace(arrays, h, (k, xs));
  (h, Fresh.Exp.constructor(handle_prefix ++ string_of_int(h), None));
};

/* a value as an array element stores it: rounded to 32 bits, or wrapped to a byte, or to 32 bits, as JS's own arrays */
let f32 = (x: float): float =>
  Stdlib.Int32.float_of_bits(Stdlib.Int32.bits_of_float(x));
let store = (k: kind, x: float): float =>
  switch (k) {
  | F32 => f32(x)
  | U8 => Float.of_int(Int.bit_and(Float.to_int(x), 255))
  | I32 =>
    Float.of_int(Stdlib.Int32.to_int(Stdlib.Int32.of_int(Float.to_int(x))))
  };
let elem = (k: kind, x: float): DHExp.t =>
  switch (k) {
  | F32 => Fresh.Exp.float(x)
  | U8
  | I32 => Fresh.Exp.int(Float.to_int(x))
  };
let num = (k: kind, d: DHExp.t): option(float) =>
  switch (k) {
  | F32 =>
    let-unbox x = (Atom(Float), d);
    Some(x);
  | U8
  | I32 =>
    let-unbox n = (Atom(Int), d);
    Some(Float.of_int(Bigint.to_int_exn(n)));
  };
let int_of = (d: DHExp.t): option(int) => {
  let-unbox n = (Atom(Int), d);
  Some(Bigint.to_int_exn(n));
};
let at = (a: DHExp.t, i: DHExp.t): option((kind, array(float), int)) => {
  incr(touches);
  switch (handle_of(a), int_of(i)) {
  | (Some(h), Some(i)) =>
    switch (Stdlib.Hashtbl.find_opt(arrays, h)) {
    | Some((k, xs)) when i >= 0 && i < Array.length(xs) => Some((k, xs, i))
    | _ => None
    }
  | _ => None
  };
};

let ctr = (name: string, arg: DHExp.t): DHExp.t =>
  Fresh.Exp.ap(Forward, Fresh.Exp.constructor(name, None), arg);
let sum_of = (d: DHExp.t): option((string, DHExp.t)) =>
  switch (DHExp.term_of(peel(d))) {
  | Ap(_, {term: Constructor(name, _), _}, arg) => Some((name, peel(arg)))
  | _ => None
  };
let parts = (d: DHExp.t): list(DHExp.t) =>
  switch (DHExp.term_of(peel(d))) {
  | Tuple(ds) => List.map(ds, ~f=peel)
  | _ => [d]
  };
let unit = (): DHExp.t => Fresh.Exp.tuple([]);
let run = (d: DHExp.t): DHExp.t =>
  Fresh.Exp.ap(Forward, Fresh.Exp.builtin_fun("run_act"), d);
let ap = (f: DHExp.t, x: DHExp.t): DHExp.t => Fresh.Exp.ap(Forward, f, x);

let read = (c: DHExp.t): option(DHExp.t) =>
  switch (sum_of(c)) {
  | Some(("%Cell", t)) =>
    switch (parts(t)) {
    | [a, i] =>
      switch (at(a, i)) {
      | Some((k, xs, i)) => Some(elem(k, xs[i]))
      | None => None
      }
    | _ => None
    }
  | _ => None
  };
let write = (c: DHExp.t, v: DHExp.t): bool =>
  switch (sum_of(c)) {
  | Some(("%Cell", t)) =>
    switch (parts(t)) {
    | [a, i] =>
      switch (at(a, i)) {
      | Some((k, xs, i)) =>
        switch (num(k, v)) {
        | Some(x) =>
          note_write(xs, i);
          xs[i] = store(k, x);
          true;
        | None => false
        }
      | None => false
      }
    | _ => false
    }
  | _ => false
  };

/* each(i, j, f), unrolled one turn: f(i), then each(i + 1, j, f) */
let each_turn = (i: int, j: DHExp.t, f: DHExp.t): DHExp.t =>
  ctr(
    "%Bind",
    Fresh.Exp.tuple([
      ap(f, Fresh.Exp.int(i)),
      Fresh.Exp.fn(
        Fresh.Pat.var("%u"),
        ctr("%Each", Fresh.Exp.tuple([Fresh.Exp.int(i + 1), j, f])),
        None,
        None,
      ),
    ]),
  );

/* run_act(m): m done, a step at a time: the next term is the answer, or run_act of what is left */
let rec run_step = (m: DHExp.t): option(DHExp.t) =>
  switch (sum_of(m)) {
  | Some(("%Pure", v)) => Some(v)
  | Some(("%Get", c)) => read(c)
  | Some(("%Set", t)) =>
    switch (parts(t)) {
    | [c, v] => write(c, v) ? Some(unit()) : None
    | _ => None
    }
  | Some(("%Each", t)) =>
    switch (parts(t)) {
    | [i, j, f] =>
      switch (int_of(i), int_of(j)) {
      | (Some(i'), Some(j')) =>
        i' >= j' ? Some(unit()) : Some(run(each_turn(i', j, f)))
      | _ => None
      }
    | _ => None
    }
  | Some(("%Bind", t)) =>
    switch (parts(t)) {
    | [m1, k] =>
      switch (sum_of(m1)) {
      | Some(("%Pure", v)) => Some(run(ap(k, v)))
      | Some(("%Get", c)) =>
        switch (read(c)) {
        | Some(v) => Some(run(ap(k, v)))
        | None => None
        }
      | Some(("%Set", _)) =>
        switch (run_step(m1)) {
        | Some(_) => Some(run(ap(k, unit())))
        | None => None
        }
      | Some(("%Bind", t2)) =>
        switch (parts(t2)) {
        | [m2, k2] =>
          /* (m2 >>= k2) >>= k, as m2 >>= (x -> k2(x) >>= k) */
          Some(
            run(
              ctr(
                "%Bind",
                Fresh.Exp.tuple([
                  m2,
                  Fresh.Exp.fn(
                    Fresh.Pat.var("%x"),
                    ctr(
                      "%Bind",
                      Fresh.Exp.tuple([ap(k2, Fresh.Exp.var("%x")), k]),
                    ),
                    None,
                    None,
                  ),
                ]),
              ),
            ),
          )
        | _ => None
        }
      | Some(("%Each", t2)) =>
        switch (parts(t2)) {
        | [i, j, f] =>
          switch (int_of(i), int_of(j)) {
          | (Some(i'), Some(j')) =>
            i' >= j'
              ? Some(run(ap(k, unit())))
              : Some(
                  run(
                    ctr("%Bind", Fresh.Exp.tuple([each_turn(i', j, f), k])),
                  ),
                )
          | _ => None
          }
        | _ => None
        }
      | _ => None
      }
    | _ => None
    }
  | _ => None
  };

let new_of = (k: kind, d: DHExp.t): option(DHExp.t) =>
  switch (int_of(d)) {
  | Some(n) => Some(new_array(k, n))
  | None => None
  };

let fns: list(fn) = [
  {
    name: "floats32",
    arg: Atom(Int),
    ret: Var("Floats32"),
    imp: new_of(F32),
    custom_statics: None,
  },
  {
    name: "bytes",
    arg: Atom(Int),
    ret: Var("Bytes"),
    imp: new_of(U8),
    custom_statics: None,
  },
  {
    name: "ints32",
    arg: Atom(Int),
    ret: Var("Ints32"),
    imp: new_of(I32),
    custom_statics: None,
  },
  {
    name: "size",
    arg: Unknown(Internal),
    ret: Atom(Int),
    imp: d =>
      switch (handle_of(d)) {
      | Some(h) =>
        incr(touches);
        switch (Stdlib.Hashtbl.find_opt(arrays, h)) {
        | Some((_, xs)) => Some(Fresh.Exp.int(Array.length(xs)))
        | None => None
        };
      | None => None
      },
    custom_statics: None,
  },
  {
    /* a pure read, for an array the page fills once and does not change while Hazel holds it (the grounds' tables) */

    name: "peek",
    arg: Prod([unknown(Internal), int()]),
    ret: Unknown(Internal),
    imp:
      binary((a, i) =>
        switch (at(a, i)) {
        | Some((k, xs, i)) => Some(elem(k, xs[i]))
        | None => None
        }
      ),
    custom_statics: None,
  },
  {
    name: "cell",
    arg: Prod([unknown(Internal), int()]),
    ret: Named("Cell", [q()]),
    imp: binary((a, i) => Some(ctr("%Cell", Fresh.Exp.tuple([a, i])))),
    custom_statics: None,
  },
  {
    name: "get",
    arg: Named("Cell", [q()]),
    ret: Named("Act", [q()]),
    imp: c => Some(ctr("%Get", c)),
    custom_statics: None,
  },
  {
    name: "set",
    arg: Prod([cell_of(q()), unknown(Internal)]),
    ret: Named("Act", [prod([])]),
    imp: binary((c, v) => Some(ctr("%Set", Fresh.Exp.tuple([c, v])))),
    custom_statics: None,
  },
  {
    name: "pure",
    arg: Unknown(Internal),
    ret: Named("Act", [q()]),
    imp: v => Some(ctr("%Pure", v)),
    custom_statics: None,
  },
  {
    name: "bind",
    arg: Prod([act_of(q()), arrow(unknown(Internal), act_of(q()))]),
    ret: Named("Act", [q()]),
    imp: binary((m, k) => Some(ctr("%Bind", Fresh.Exp.tuple([m, k])))),
    custom_statics: None,
  },
  {
    name: "each",
    arg: Prod([int(), int(), arrow(int(), act_of(q()))]),
    ret: Named("Act", [prod([])]),
    imp: d => {
      let-unbox ds = (Tuple(3), d);
      Some(ctr("%Each", Fresh.Exp.tuple(ds)));
    },
    custom_statics: None,
  },
  {
    name: "run_act",
    arg: Named("Act", [q()]),
    ret: Unknown(Internal),
    /* (trial/915-cells-holes) a run that cannot take its next step has stopped: the transaction it is in undoes its
       writes when it ends */
    imp: m =>
      switch (run_step(m)) {
      | None =>
        note_stop();
        None;
      | Some(_) as step => step
      },
    custom_statics: None,
  },
];
