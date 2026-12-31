/* Mutable arrays, cells and actions. An array (Floats32, Bytes, Ints32: 32-bit floats, bytes, 32-bit ints) is a place
   that holds numbers; a cell names one of its elements, or a field of a record that can be written; an action is a value
   that says which cells to read and write, in what order, and does it only when run. So a program can say a loop over an
   array as the loop itself, while its meaning stays pure: an action is a value like any other, and running one is a step
   of evaluation. As builtins:

   - Floats32, Bytes and Ints32 are builtin names the statics hold abstract, consistent with themselves and with ?;
     Cell(T) and JS(T) are builtin type constructors with a parameter (Typ.parameterized, the type Named), invariant
     in it, as List; the builtins' own types are gradual where an array's element type or an
     action's answer goes (an array's element type is not in its type yet);
   - here, in the interpreter, an array is a handle (the constructor %arr:N) to contents kept in [arrays]; a cell and
     each action are constructors (%Cell, %Get, %Set, %Pure, %Bind, %Each) built by the builtins, which do nothing;
     %run_js does an action, a step at a time, in order (only the livelit runner calls it: a JS(T) runs only in a
     livelit's init and update);
   - a host, a JavaScript program that embeds Hazel, can hand over its own arrays and records (adopt and adopt_obj,
     below): the interpreter holds them by handles, as it holds its own.

   (Sequencing is named bind: then is a keyword.)

   Two more:

   - a record that can be written, Obj(T): obj(r) copies the record r into the interpreter's table of objects, under a
     handle (%obj:N), as an array is held; field(o, "x") is the cell of its field x, read and written by get and set as
     an array's element is; fields(o) is the action that reads the whole record back (a copy). obj copies, so the
     record itself stays a value;
   - a run with a scope: run_in : forall a -> (forall s -> ST(s, a)) -> a, so an array made in the run (floats32_in, of
     type Floats32In(s)) cannot be its answer: the answer's type a is chosen outside the scope of s. The actions with a
     scope are the actions above (the same constructors; ST(s, T) is JS(T) with a scope), each builtin of them given a
     polymorphic type (poly_vars, quantify), its type applications erased when run (Transition's TypAp of a builtin). */
open BuiltinsUtil;
module Fresh = IdTagged.FreshGrammar;

open Fresh.Typ;

/* Cell(T) and JS(T) */
let cell_of = (t: Typ.t): Typ.t => named("Cell", [t]);
let js_of = (t: Typ.t): Typ.t => named("JS", [t]);
let q = (): Typ.t => unknown(Internal);
/* Obj(T); ST(s, T); Floats32In(s) */
let obj_of = (t: Typ.t): Typ.t => named("Obj", [t]);
let st_of = (s: Typ.t, t: Typ.t): Typ.t => named("ST", [s, t]);
let floats32_in_of = (s: Typ.t): Typ.t => named("Floats32In", [s]);
let cell_in_of = (s: Typ.t, t: Typ.t): Typ.t => named("CellIn", [s, t]);

/* the arrays' kinds: a Float32Array, a Uint8Array, an Int32Array */
type kind =
  | F32
  | U8
  | I32;

/* the interpreter's arrays, by handle; a host's array handed to the interpreter is copied in, and back out once the
   host's call has run */
let arrays: Stdlib.Hashtbl.t(int, (kind, array(float))) =
  Stdlib.Hashtbl.create(16);
let next = ref(0);
/* the interpreter's objects, by handle (one count with the arrays', so a handle names one or
   the other): a record's fields in order, each a label and its value, written in place by a field's cell */
let objects: Stdlib.Hashtbl.t(int, array((string, DHExp.t))) =
  Stdlib.Hashtbl.create(16);

/* A handle names the same array or object through every alias. Snapshot
   its base once on first write. Subsequent writes share the base and
   unchanged map paths with the versions saved by earlier steps. */
module Index = Stdlib.Map.Make(Stdlib.Int);
type private_values('a) = {
  base: array('a),
  changes: Index.t('a),
};
type scope = {
  local_arrays: Index.t(private_values(float)),
  local_objects: Index.t(private_values((string, DHExp.t))),
};
let empty_scope = {
  local_arrays: Index.empty,
  local_objects: Index.empty,
};
let scopes: Stdlib.Hashtbl.t(int, scope) = Stdlib.Hashtbl.create(4);

/* A stepper can keep any earlier read after the run returns. Its saved
   integer term owns the replay data weakly. A run with no saved step
   leaves no permanent root for the arrays or objects it copied. */
module Replays =
  Stdlib.Ephemeron.K1.Make({
    type t = DHExp.term;
    let equal = phys_equal;
    let hash = Stdlib.Hashtbl.hash;
  });
let replays: Replays.t(scope) = Replays.create(4);

/* A stepper may retain handles across clicks. Keep the store with its
   cached, substituted expression. A fresh elaboration gets a new store,
   and closing one stepper cannot clear a sibling or a host's handles. */
type store = {
  arrays: Stdlib.Hashtbl.t(int, (kind, array(float))),
  objects: Stdlib.Hashtbl.t(int, array((string, DHExp.t))),
  /* A linear evaluator retires its previous version on the next write
     or return. A stepper can abandon any continuation, so its token
     alone owns the version through replays. */
  scopes: option(Stdlib.Hashtbl.t(int, scope)),
  replays: Replays.t(scope),
};
let current_store =
  ref({
    arrays,
    objects,
    scopes: Some(scopes),
    replays,
  });
module Steppers =
  Stdlib.Ephemeron.K1.Make({
    type t = DHExp.t;
    let equal = phys_equal;
    let hash = Stdlib.Hashtbl.hash;
  });
let steppers: Steppers.t(store) = Steppers.create(4);
let with_stepper_store = (root, f) => {
  let previous = current_store^;
  let store =
    switch (Steppers.find_opt(steppers, root)) {
    | Some(store) => store
    | None =>
      let store = {
        arrays: Stdlib.Hashtbl.create(4),
        objects: Stdlib.Hashtbl.create(4),
        scopes: None,
        replays: Replays.create(4),
      };
      Steppers.replace(steppers, root, store);
      store;
    };
  current_store := store;
  Stdlib.Fun.protect(~finally=() => current_store := previous, f);
};

let suspended_scopes = () =>
  Option.value_map(
    current_store^.scopes,
    ~default=0,
    ~f=Stdlib.Hashtbl.length,
  );

/* The store, as an evaluation sees it.

   A run that stops leaves the store as it was. %run_js writes the table in place as it steps an action, so a run that
   stops (at a hole, or an index out of bounds) would leave the writes it made before it stopped; the program evaluated
   again once the hole is filled, on the same arrays (a host's, or a program's own that a function the host holds closes
   over), would see them, and answer as no complete program does. So an evaluation (Evaluator.evaluate) and a host's
   call into a program are each a transaction: each write in it is noted with the element's old value;
   when it ends, if a run in it stopped, the elements it wrote are put back, newest first, and the transaction round it
   is told it stopped too; if none did, its notes go to the transaction round it, which may yet stop. Outside one (the
   stepper; the worker's sliced evaluation, whose arrays are its own and made afresh each time) nothing is noted.

   touches counts every use of the table (an array made, adopted, read, written, measured): the incremental evaluator
   keeps no result for a part of the program whose evaluation used it (Evaluator's eval_4_reuse), so the next evaluation
   makes its arrays afresh and runs its actions again, rather than reuse a handle to an array the last one wrote. */
let touches = ref(0);
type transaction = {
  /* each write's undoing, newest first: an array's element or an object's field put back */
  mutable undo: list(unit => unit),
  mutable stopped: bool,
};
let transactions: ref(list(transaction)) = ref([]);
let note_write = (xs: array(float), i: int): unit =>
  switch (transactions^) {
  | [t, ..._] =>
    let x = xs[i];
    t.undo = [(() => xs[i] = x), ...t.undo];
  | [] => ()
  };
/* an object's field written: noted as an array's element is, and a use of the store */
let note_field = (fs: array((string, DHExp.t)), j: int): unit => {
  incr(touches);
  switch (transactions^) {
  | [t, ..._] =>
    let old = fs[j];
    t.undo = [(() => fs[j] = old), ...t.undo];
  | [] => ()
  };
};
let note_stop = (): unit =>
  switch (transactions^) {
  | [t, ..._] => t.stopped = true
  | [] => ()
  };
let undo = (t: transaction): unit => {
  List.iter(t.undo, ~f=f => f());
  t.undo = [];
};
/* the store as it was when the innermost transaction began, if a run in it stopped (before a host's arrays get the
   table's contents back). Unused here: for the host API (#2859) */
let undo_if_stopped = (): unit =>
  switch (transactions^) {
  | [t, ..._] when t.stopped => undo(t)
  | _ => ()
  };
/* (Cyrus's review of #2873, bug 3; Matthew: one store per evaluation, the stepper on a copy) f run with every write it
   makes put back when it ends, however it ends: what the stepper does to see the next steps (decompose runs an
   action's step to know what it is) leaves the store as it found it */
let dry_run = (f: unit => 'a): 'a => {
  let first = next^;
  let t = {
    undo: [],
    stopped: false,
  };
  transactions := [t, ...transactions^];
  let close = () => {
    transactions :=
      (
        switch (transactions^) {
        | [_, ...rest] => rest
        | [] => []
        }
      );
    undo(t);
    /* The stepper reruns the chosen step. Its preview owns every new
       handle since entry, including any created in a nested transaction.
       Leave the counter monotone so an old handle cannot be reused. */
    for (h in first to next^ - 1) {
      Stdlib.Hashtbl.remove(current_store^.arrays, h);
      Stdlib.Hashtbl.remove(current_store^.objects, h);
    };
  };
  switch (f()) {
  | r =>
    close();
    r;
  | exception e =>
    close();
    raise(e);
  };
};
/* (bug 7: nothing ever left the tables, so each evaluation in the editor, at every keystroke, kept its arrays for the
   life of the worker) a new evaluation's store: empty. The worker begins each evaluation of the program with it; a host
   (hazeljs) that holds a program's functions between calls does not, its handles kept. touches counted, so nothing
   kept from before is reused as if the old store were still there */
let reset = (): unit => {
  Stdlib.Hashtbl.reset(current_store^.arrays);
  Stdlib.Hashtbl.reset(current_store^.objects);
  Option.iter(current_store^.scopes, ~f=Stdlib.Hashtbl.reset);
  Replays.clear(current_store^.replays);
  incr(touches);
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

/* Cell and JS are not here: they take a parameter, so they are Named types (Typ.parameterized), not names */
let type_names = ["Floats32", "Bytes", "Ints32"];
let ctx_entries: list(Ctx.entry) =
  List.map(type_names, ~f=name =>
    Ctx.TVarEntry({
      name: TyVar.of_written(name),
      in_term: TyVar.of_written(name),
      id: Id.invalid,
      kind: Ctx.Abstract,
      typ_kind: TypKind.of_param_count(0),
    })
  );

let handle_prefix = "%arr:";
let obj_prefix = "%obj:";
let rec peel = (d: DHExp.t): DHExp.t =>
  switch (DHExp.term_of(d)) {
  | Asc(d, _)
  | Parens(d) => peel(d)
  | _ => d
  };
let handle_with = (prefix: string, d: DHExp.t): option(int) =>
  switch (DHExp.term_of(peel(d))) {
  | Constructor(name, _) =>
    Option.bind(String.chop_prefix(name, ~prefix), ~f=Int.of_string_opt)
  | _ => None
  };
let handle_of = (d: DHExp.t): option(int) => handle_with(handle_prefix, d);
/* an object's handle */
let obj_handle_of = (d: DHExp.t): option(int) => handle_with(obj_prefix, d);
let new_array = (k: kind, n: int): DHExp.t => {
  incr(touches);
  let h = next^;
  next := h + 1;
  Stdlib.Hashtbl.replace(
    current_store^.arrays,
    h,
    (k, Array.create(~len=max(n, 0), 0.)),
  );
  Fresh.Exp.constructor(handle_prefix ++ string_of_int(h), None);
};
/* an existing array's contents under a new handle: a host's array, handed over (the host API, #2859; here only
   tests use it) */
let adopt = (k: kind, xs: array(float)): (int, DHExp.t) => {
  incr(touches);
  let h = next^;
  next := h + 1;
  Stdlib.Hashtbl.replace(current_store^.arrays, h, (k, xs));
  (h, Fresh.Exp.constructor(handle_prefix ++ string_of_int(h), None));
};

/* a record's fields, every entry labeled: a tuple of them, or one alone */
let record_fields = (d: DHExp.t): option(list((string, DHExp.t))) =>
  switch (DHExp.term_of(peel(d))) {
  | Tuple([_, ..._] as es) =>
    Option.all(
      List.map(es, ~f=entry =>
        switch (entry) {
        | Grammar.Labeled(_, { term: Label(l), _ }, v) => Some((l, v))
        | Labeled(_)
        | Unlabeled(_) => None
        }
      ),
    )
  | _ => None
  };
/* a record's fields under a new handle: obj, and a host's record, handed over */
let adopt_obj = (fs: list((string, DHExp.t))): (int, DHExp.t) => {
  /* (Cyrus's review of #2873, bug 2: an object made was no use of the store, so the incremental evaluator kept a
     result holding its handle, and an edited program read the last run's object) */
  incr(touches);
  let h = next^;
  next := h + 1;
  Stdlib.Hashtbl.replace(current_store^.objects, h, Array.of_list(fs));
  (h, Fresh.Exp.constructor(obj_prefix ++ string_of_int(h), None));
};
/* A preview may take the first or last step of a suspended run.
   Roll back table changes in the same order as element writes. */
let on_undo = f =>
  switch (transactions^) {
  | [t, ..._] => t.undo = [f, ...t.undo]
  | [] => ()
  };
let value_at = (scope, local, h, xs, i) =>
  switch (Option.bind(scope, ~f=s => Index.find_opt(h, local(s^)))) {
  | None => xs[i]
  | Some({ base, changes }) =>
    Option.value(Index.find_opt(i, changes), ~default=base[i])
  };
let changed = (copies, h, xs, i, x) => {
  let values =
    Option.value_or_thunk(Index.find_opt(h, copies), ~default=() =>
      {
        base: Array.copy(xs),
        changes: Index.empty,
      }
    );
  Index.add(
    h,
    {
      ...values,
      changes: Index.add(i, x, values.changes),
    },
    copies,
  );
};
let array_value = (scope, h, xs, i) =>
  value_at(scope, s => s.local_arrays, h, xs, i);
let object_value = (scope, h, fs, i) =>
  value_at(scope, s => s.local_objects, h, fs, i);

/* the field k of the object o: its object's fields and its index there */
let field_at =
    (o: DHExp.t, k: DHExp.t): option((int, array((string, DHExp.t)), int)) =>
  switch (obj_handle_of(o)) {
  | Some(h) =>
    let-unbox k = (Atom(String), k);
    switch (Stdlib.Hashtbl.find_opt(current_store^.objects, h)) {
    | Some(fs) =>
      Option.map(
        Array.findi(fs, ~f=(_, (l, _)) => String.equal(l, k)), ~f=((i, _)) =>
        (h, fs, i)
      )
    | None => None
    };
  | None => None
  };

/* a value as an array element stores it: rounded to 32 bits, or wrapped to a byte, or to 32 bits, as JavaScript's
   Float32Array, Uint8Array and Int32Array do */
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
/* Reduce before converting to machine integers. A JS number can lose
   low bits even before the typed array sees a large Hazel integer. */
let word = Bigint.of_string("4294967296");
let half_word = Bigint.of_string("2147483648");
let signed_word = n => Bigint.((n + half_word) % word - half_word);
let num = (k: kind, d: DHExp.t): option(float) =>
  switch (k) {
  | F32 =>
    let-unbox x = (Atom(Float), d);
    Some(x);
  | U8
  | I32 =>
    let-unbox n = (Atom(Int), d);
    Some(Bigint.to_float(signed_word(n)));
  };
let int_of = (d: DHExp.t): option(int) => {
  let-unbox n = (Atom(Int), d);
  Bigint.to_int(n);
};
let at = (a: DHExp.t, i: DHExp.t): option((int, kind, array(float), int)) => {
  incr(touches);
  switch (handle_of(a), int_of(i)) {
  | (Some(h), Some(i)) =>
    switch (Stdlib.Hashtbl.find_opt(current_store^.arrays, h)) {
    | Some((k, xs)) when i >= 0 && i < Array.length(xs) =>
      Some((h, k, xs, i))
    | _ => None
    }
  | _ => None
  };
};

let ctr = (name: string, arg: DHExp.t): DHExp.t =>
  Fresh.Exp.ap(Forward, Fresh.Exp.constructor(name, None), arg);
let sum_of = (d: DHExp.t): option((string, DHExp.t)) =>
  switch (DHExp.term_of(peel(d))) {
  | Ap(_, { term: Constructor(name, _), _ }, arg) =>
    Some((name, peel(arg)))
  | _ => None
  };
let parts = (d: DHExp.t): list(DHExp.t) =>
  switch (DHExp.term_of(peel(d))) {
  | Tuple(ds) => List.map(ds, ~f=entry => peel(TupleEntry.value(entry)))
  | _ => [d]
  };
let unit = (): DHExp.t => Fresh.Exp.tuple([]);
/* (Matthew and Cyrus, 12-24) A JS(T) runs only in a livelit's mutation context, its init and update: the livelit
   runner (UserLivelitEval.walk) runs it by this builtin, which no program can name (`%` is not lexable), so a JS value
   anywhere else is just a value. run_in uses the private store in scoped_step below. */
let run_js_name = "%run_js";
let run = (d: DHExp.t): DHExp.t =>
  Fresh.Exp.ap(Forward, Fresh.Exp.builtin_fun(run_js_name), d);
let ap = (f: DHExp.t, x: DHExp.t): DHExp.t => Fresh.Exp.ap(Forward, f, x);

let read = (~scope, c: DHExp.t): option(DHExp.t) =>
  switch (sum_of(c)) {
  | Some(("%Cell", t)) =>
    switch (parts(t)) {
    | [a, i] =>
      switch (at(a, i)) {
      | Some((h, k, xs, i)) => Some(elem(k, array_value(scope, h, xs, i)))
      | None =>
        /* an object's field */
        switch (field_at(a, i)) {
        | Some((h, fs, j)) => Some(snd(object_value(scope, h, fs, j)))
        | None => None
        }
      }
    | _ => None
    }
  | _ => None
  };
let write = (~scope, c: DHExp.t, v: DHExp.t): bool =>
  switch (sum_of(c)) {
  | Some(("%Cell", t)) =>
    switch (parts(t)) {
    | [a, i] =>
      switch (at(a, i)) {
      | Some((h, k, xs, i)) =>
        switch (num(k, v)) {
        | Some(x) =>
          let x = store(k, x);
          switch (scope) {
          | None =>
            note_write(xs, i);
            xs[i] = x;
          | Some(s) =>
            s :=
              {
                ...s^,
                local_arrays: changed(s^.local_arrays, h, xs, i, x),
              }
          };
          true;
        | None => false
        }
      | None =>
        /* an object's field, any value */
        switch (field_at(a, i)) {
        | Some((h, fs, j)) =>
          let entry = (fst(fs[j]), v);
          switch (scope) {
          | None =>
            note_field(fs, j);
            fs[j] = entry;
          | Some(s) =>
            s :=
              {
                ...s^,
                local_objects: changed(s^.local_objects, h, fs, j, entry),
              }
          };
          true;
        | None => false
        }
      }
    | _ => false
    }
  | _ => false
  };

let new_of = (k: kind, d: DHExp.t): option(DHExp.t) =>
  switch (int_of(d)) {
  | Some(n) => Some(new_array(k, n))
  | None => None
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

/* Each step returns the answer or calls run with the remaining action.
   Both runners keep their own store policy through nested binds. */
let rec run_step = (~run, ~scope, m: DHExp.t): option(DHExp.t) =>
  switch (sum_of(m)) {
  | Some(("%Pure", v)) => Some(v)
  | Some(("%Get", c)) => read(~scope, c)
  /* an object's fields, read; an array made in a run with a scope */
  | Some(("%Fields", o)) =>
    incr(touches);
    switch (obj_handle_of(o)) {
    | Some(h) =>
      Option.map(Stdlib.Hashtbl.find_opt(current_store^.objects, h), ~f=fs =>
        Fresh.Exp.tuple_entries(
          List.init(
            Array.length(fs),
            ~f=i => {
              let (label, value) = object_value(scope, h, fs, i);
              Fresh.Exp.labeled(label, value);
            },
          ),
        )
      )
    | None => None
    };
  | Some(("%New", n)) => new_of(F32, n)
  | Some(("%Set", t)) =>
    switch (parts(t)) {
    | [c, v] => write(~scope, c, v) ? Some(unit()) : None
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
        switch (read(~scope, c)) {
        | Some(v) => Some(run(ap(k, v)))
        | None => None
        }
      | Some(("%Set", _)) =>
        switch (run_step(~run, ~scope, m1)) {
        | Some(_) => Some(run(ap(k, unit())))
        | None => None
        }
      | Some(("%Fields" | "%New", _)) =>
        switch (run_step(~run, ~scope, m1)) {
        | Some(v) => Some(run(ap(k, v)))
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

/* A write gives its continuation a fresh token. The active table
   holds the latest version, and a saved step owns its old version only
   as long as the stepper still retains the token. */
let scoped_name = "%run_scoped";
let scoped = (saved, m) =>
  Fresh.Exp.ap(
    Forward,
    Fresh.Exp.builtin_fun(scoped_name),
    Fresh.Exp.tuple([m, saved]),
  );
let scoped_step = d =>
  switch (parts(d)) {
  | [m, saved] =>
    Option.bind(
      int_of(saved),
      ~f=id => {
        incr(touches);
        let { scopes, replays, _ } = current_store^;
        let current =
          Option.bind(scopes, ~f=table => Stdlib.Hashtbl.find_opt(table, id));
        let token = DHExp.term_of(saved);
        let prior =
          switch (current) {
          | Some(_) => current
          | None => Replays.find_opt(replays, token)
          };
        let before = Option.value(prior, ~default=empty_scope);
        let scope = ref(before);
        let continuing = ref(false);
        let run = next_action => {
          continuing := true;
          if (phys_equal(before, scope^)) {
            scoped(saved, next_action);
          } else {
            let new_id = next^;
            incr(next);
            let state = Fresh.Exp.int(new_id);
            switch (scopes) {
            | Some(active) =>
              Stdlib.Hashtbl.replace(active, new_id, scope^);
              on_undo(() => Stdlib.Hashtbl.remove(active, new_id));
            | None =>
              let key = DHExp.term_of(state);
              Replays.replace(replays, key, scope^);
              on_undo(() => Replays.remove(replays, key));
            };
            scoped(state, next_action);
          };
        };
        let result = run_step(~run, ~scope=Some(scope), m);
        switch (scopes, current) {
        | (Some(active), Some(_)) =>
          if (Option.is_some(result)
              && (! continuing^ || !phys_equal(before, scope^))) {
            Stdlib.Hashtbl.remove(active, id);
            Replays.replace(replays, token, before);
            on_undo(() => {
              Replays.remove(replays, token);
              Stdlib.Hashtbl.replace(active, id, before);
            });
          }
        | (None, None | Some(_))
        | (Some(_), None) => ()
        };
        result;
      },
    )
  | _ => None
  };

let fns: list(fn) = [
  {
    name: "floats32",
    arg: Atom(Int),
    ret: Var(TyVar.of_written("Floats32")),
    imp: new_of(F32),
    custom_statics: None,
  },
  {
    name: "bytes",
    arg: Atom(Int),
    ret: Var(TyVar.of_written("Bytes")),
    imp: new_of(U8),
    custom_statics: None,
  },
  {
    name: "ints32",
    arg: Atom(Int),
    ret: Var(TyVar.of_written("Ints32")),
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
        switch (Stdlib.Hashtbl.find_opt(current_store^.arrays, h)) {
        | Some((_, xs)) => Some(Fresh.Exp.int(Array.length(xs)))
        | None => None
        };
      | None => None
      },
    custom_statics: None,
  },
  {
    /* a pure read, for an array filled once and not changed while Hazel holds it (a table of constants) */

    name: "peek",
    arg: prod([unknown(Internal), int()]).term,
    ret: Unknown(Internal),
    imp:
      binary((a, i) =>
        switch (at(a, i)) {
        | Some((_, k, xs, i)) => Some(elem(k, xs[i]))
        | None => None
        }
      ),
    custom_statics: None,
  },
  {
    name: "cell",
    arg: prod([unknown(Internal), int()]).term,
    ret: Named("Cell", [q()]),
    imp: binary((a, i) => Some(ctr("%Cell", Fresh.Exp.tuple([a, i])))),
    custom_statics: None,
  },
  {
    name: "get",
    arg: Named("Cell", [q()]),
    ret: Named("JS", [q()]),
    imp: c => Some(ctr("%Get", c)),
    custom_statics: None,
  },
  {
    name: "set",
    arg: prod([cell_of(q()), unknown(Internal)]).term,
    ret: Named("JS", [prod([])]),
    imp: binary((c, v) => Some(ctr("%Set", Fresh.Exp.tuple([c, v])))),
    custom_statics: None,
  },
  {
    name: "pure",
    arg: Unknown(Internal),
    ret: Named("JS", [q()]),
    imp: v => Some(ctr("%Pure", v)),
    custom_statics: None,
  },
  {
    name: "bind",
    arg: prod([js_of(q()), arrow(unknown(Internal), js_of(q()))]).term,
    ret: Named("JS", [q()]),
    imp: binary((m, k) => Some(ctr("%Bind", Fresh.Exp.tuple([m, k])))),
    custom_statics: None,
  },
  {
    name: "each",
    arg: prod([int(), int(), arrow(int(), js_of(q()))]).term,
    ret: Named("JS", [prod([])]),
    imp: d => {
      let-unbox ds = (Tuple(3), d);
      Some(ctr("%Each", Fresh.Exp.tuple(ds)));
    },
    custom_statics: None,
  },
  {
    name: scoped_name,
    arg: Unknown(Internal),
    ret: Unknown(Internal),
    imp: scoped_step,
    custom_statics: None,
  },
  {
    name: run_js_name,
    arg: Named("JS", [q()]),
    ret: Unknown(Internal),
    /* a run that cannot take its next step has stopped: the transaction it is in undoes its
       writes when it ends */
    imp: m =>
      switch (run_step(~run, ~scope=None, m)) {
      | None =>
        note_stop();
        None;
      | Some(_) as step => step
      },
    custom_statics: None,
  },
  {
    /* records that can be written */

    name: "obj",
    arg: Unknown(Internal),
    ret: Named("Obj", [q()]),
    imp: d => Option.map(record_fields(d), ~f=fs => snd(adopt_obj(fs))),
    custom_statics: None,
  },
  {
    name: "field",
    arg: prod([obj_of(q()), string()]).term,
    ret: Named("Cell", [q()]),
    imp: binary((o, k) => Some(ctr("%Cell", Fresh.Exp.tuple([o, k])))),
    custom_statics: None,
  },
  {
    name: "fields",
    arg: Named("Obj", [q()]),
    ret: Named("JS", [q()]),
    imp: o => Some(ctr("%Fields", o)),
    custom_statics: None,
  },
  {
    /* a host's method called, as an action: call(o, "m", args) does o.m(...args) when run, args a
       tuple (each part an argument), () (none) or one value; its answer the method's. A host's object only: here, in
       the interpreter, it has no host to call, and stays as it is */
    name: "call",
    arg: prod([q(), string(), q()]).term,
    ret: Named("JS", [q()]),
    imp: _ => None,
    custom_statics: None,
  },
  {
    /* a function a host can call: callback(f), f taking one value (several arguments come as a tuple, none
       as ()) to an action, is a host function that runs f's action each time it is called, and answers the action's answer
       (none for ()). So Hazel can hand a host what calls it back later: an event's handler, a frame's, a timer's, a promise's
       then. A host's function only: here, in the interpreter, it has no host to be called by, and stays as it is */
    name: "callback",
    arg: Arrow(q(), js_of(q())),
    ret: Unknown(Internal),
    imp: _ => None,
    custom_statics: None,
  },
  {
    /* The following operations require a JavaScript host. */

    /* try_act(m, d): run the action m; if a host's call in it throws (not one of hazel-jit's own invalid
       operations, which still propagate), answer d instead */
    name: "try_act",
    arg: prod([js_of(q()), q()]).term,
    ret: Named("JS", [q()]),
    imp: _ => None,
    custom_statics: None,
  },
  {
    /* try_catch(m, h): as try_act, but the handler h is given what was thrown, as a string (its message), and its
       action answers instead */
    name: "try_catch",
    arg: prod([js_of(q()), arrow(string(), js_of(q()))]).term,
    ret: Named("JS", [q()]),
    imp: _ => None,
    custom_statics: None,
  },
  {
    /* try_finally(m, f): run the action m, then the action f whether m answered or threw; m's answer, or
       what it threw, thrown on (JavaScript's try ... finally) */
    name: "try_finally",
    arg: prod([js_of(q()), js_of(prod([]))]).term,
    ret: Named("JS", [q()]),
    imp: _ => None,
    custom_statics: None,
  },
  {
    /* host(name): the host's global of that name (Array, Map, Proxy, ...), as an action */
    name: "host",
    arg: Atom(String),
    ret: Named("JS", [q()]),
    imp: _ => None,
    custom_statics: None,
  },
  {
    /* construct(c, args): JavaScript's new c(...args), args a tuple, () or one value, as an action */
    name: "construct",
    arg: prod([q(), q()]).term,
    ret: Named("JS", [q()]),
    imp: _ => None,
    custom_statics: None,
  },
  {
    /* defined(o, "f"): whether o has the field f, neither missing nor null */
    name: "defined",
    arg: prod([q(), string()]).term,
    ret: Named("JS", [bool()]),
    imp: _ => None,
    custom_statics: None,
  },
  {
    /* field_or(o, "f", d): o's field f, or d where it is missing or null */
    name: "field_or",
    arg: prod([q(), string(), q()]).term,
    ret: Named("JS", [q()]),
    imp: _ => None,
    custom_statics: None,
  },
  {
    /* obj_with(o, r): a new object, o's fields and r's over them ({...o, ...r}) */
    name: "obj_with",
    arg: prod([q(), q()]).term,
    ret: Named("JS", [q()]),
    imp: _ => None,
    custom_statics: None,
  },
  {
    /* JavaScript's conversions, for a host's code (no interpreter
       implementation: stuck outside a host): js_string(x), a Float x as
       String(x) writes it; js_number(s), Number(s) (hex with 0x) */
    name: "js_string",
    arg: Atom(Float),
    ret: Atom(String),
    imp: _ => None,
    custom_statics: None,
  },
  {
    name: "js_number",
    arg: Atom(String),
    ret: Atom(Float),
    imp: _ => None,
    custom_statics: None,
  },
  {
    /* a run with a scope: the types here have the type variables poly_vars quantifies */

    name: "run_in",
    arg: Poly(Fresh.TPat.var("s"), st_of(var("s"), var("a"))),
    ret: Var(TyVar.of_written("a")),
    /* the action for some scope (types are erased when run), run */
    imp: m => {
      let id = next^;
      incr(next);
      incr(touches);
      Some(scoped(Fresh.Exp.int(id), Fresh.Exp.typ_ap(m, q())));
    },
    custom_statics: None,
  },
  {
    name: "floats32_in",
    arg: Atom(Int),
    ret: Named("ST", [var("s"), floats32_in_of(var("s"))]),
    imp: n => Some(ctr("%New", n)),
    custom_statics: None,
  },
  {
    name: "pure_in",
    arg: Var(TyVar.of_written("a")),
    ret: Named("ST", [var("s"), var("a")]),
    imp: v => Some(ctr("%Pure", v)),
    custom_statics: None,
  },
  {
    name: "bind_in",
    arg:
      prod([
        st_of(var("s"), var("a")),
        arrow(var("a"), st_of(var("s"), var("b"))),
      ]).
        term,
    ret: Named("ST", [var("s"), var("b")]),
    imp: binary((m, k) => Some(ctr("%Bind", Fresh.Exp.tuple([m, k])))),
    custom_statics: None,
  },
  {
    /* Lift store actions into scope s. UpdateCmd is consistent with JS, so an editor command such as foreign_new can type-check here. It stays stuck because the private runner has no editor. */

    name: "lift_in",
    arg: Named("JS", [var("a")]),
    ret: Named("ST", [var("s"), var("a")]),
    imp: m => Some(m),
    custom_statics: None,
  },
  {
    /* a cell of an array of the scope s, and its read and write: the cell's type keeps the scope, so it cannot be the
       run's answer either (a cell made by cell, of no scope, can: cell's array is ?) */

    name: "cell_in",
    arg: prod([floats32_in_of(var("s")), int()]).term,
    ret: Named("CellIn", [var("s"), float()]),
    imp: binary((a, i) => Some(ctr("%Cell", Fresh.Exp.tuple([a, i])))),
    custom_statics: None,
  },
  {
    name: "get_in",
    arg: Named("CellIn", [var("s"), float()]),
    ret: Named("ST", [var("s"), float()]),
    imp: c => Some(ctr("%Get", c)),
    custom_statics: None,
  },
  {
    name: "set_in",
    arg: prod([cell_in_of(var("s"), float()), float()]).term,
    ret: Named("ST", [var("s"), prod([])]),
    imp: binary((c, v) => Some(ctr("%Set", Fresh.Exp.tuple([c, v])))),
    custom_statics: None,
  },
];

/* the builtins above whose types have type variables, each quantified over them in this order
   (forall s -> forall a -> ...): bind_in@<s>@<A>@<B>(m, k) */
let poly_vars: list((string, list(string))) = [
  ("run_in", ["a"]),
  ("floats32_in", ["s"]),
  ("pure_in", ["s", "a"]),
  ("bind_in", ["s", "a", "b"]),
  ("lift_in", ["s", "a"]),
  ("cell_in", ["s"]),
  ("get_in", ["s"]),
  ("set_in", ["s"]),
];
let quantify = (entry: Ctx.entry): Ctx.entry =>
  switch (entry) {
  | Ctx.VarEntry({ name, typ, _ } as e) =>
    switch (
      List.Assoc.find(poly_vars, TyVar.written(name), ~equal=String.equal)
    ) {
    | Some(xs) =>
      Ctx.VarEntry({
        ...e,
        typ:
          List.fold_right(xs, ~init=typ, ~f=(x, t) =>
            poly(Fresh.TPat.var(x), t)
          ),
      })
    | None => entry
    }
  | _ => entry
  };
