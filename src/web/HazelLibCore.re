/* Hazel as a JavaScript library (a draft), its working part (HazelLib.re
   puts it on the page as window.Hazel): analyze and run a Hazel program
   from any page, its values as plain JS values, and a function in the
   result as a JS function, so a page can analyze a program once and call
   it many times.

   First use: Messed Up Dress Up's Scripting panel, whose rules for a room
   are Hazel functions from a game event to the commands to run. Built as
   www/hazel-lib.js, beside the app's hazel.js, so every branch build serves
   it: <script src=".../hazel-lib.js"> defines window.Hazel.

     Hazel.analyze(text)   -> { errors: [string] }
     Hazel.run(text)       -> { errors: [string], value }
     Hazel.version         -> string
     Hazel.build           -> the commit it was built from ("local" off
                              GitHub), as embed mode's ready message has it

   A program of named modules (ModuleProgram), each module's body its own
   text, as a page with an editor per module holds it:

     Hazel.analyzeProgram(spec) -> { ok, errors, holes, programHoles,
                                     incomplete, programIncomplete, ms }
     Hazel.runProgram(spec)     -> the same, and value

     spec = { preamble: "type Cmd = ... in",  (definitions every module
                                                sees, ending in `in`)
              modules: [{ name: "Common", text: "let flip2 = ..." }, ...],
              tail: "(trap_room = TrapRoom.on_event, rooms = 1)" }

   Each module sees the preamble and the modules before it, and the tail
   sees them all. errors: [{ module, message, id }], module the module's
   name, or null for the preamble and the tail (but an error on a use of
   a module's member there, TrapRoom.on_event, is that module's). holes:
   { Common: 0, TrapRoom: 1 }, each module's holes; programHoles, the
   preamble's and the tail's. incomplete and programIncomplete: the same
   for brackets and keywords left open, or closed with no opener. ok: none
   of these. ms: the time it took. Only the parts whose text changed
   since the last call are read again.

   A program's errors do not stop it running (Hazel evaluates around its
   holes and marks), so `value` is there either way; a page decides what
   errors it accepts.

   Values, both ways: Int, Float and the other numbers <-> number; Bool <->
   boolean; String <-> string; a list <-> an array; () <-> null; a labeled
   tuple <-> an object, its labels the keys; another tuple <-> an array; a
   constructor <-> {tag: "Name"}, applied <-> {tag: "Name", value}; a
   function -> a JS function, whose arguments (one, or a tuple of several)
   go back to Hazel. Anything else comes back as {hazel: <its printing>}.
   A JS value going into a function is read by the type the function
   declares for its parameter, where it has one: an array is a tuple where
   a tuple is expected and a list where a list is, a constructor's value by
   its own type in the sum, a number as the number type expected (of_js_at).
   With no type to go by, an array is a list and a whole number an Int. */
open Js_of_ocaml;
open Util;
open Haz3lcore;
open Language;

let version = "0.1 (draft, js-library)";

let build = BuildStamp.commit;

let ctx = () => Builtins.ctx_init(Some(Operators.default_mode));

/* The program's term, or None if it does not parse */
let term_of = (text: string): option(Exp.t) =>
  switch (
    FastParse.of_text(
      ~materialize=Triggers.invoked_projector,
      ~collect_refractors=true,
      ~root=Exp,
      text,
    )
  ) {
  | None => None
  | Some(seg) => Some(MakeTerm.go(seg).term)
  };

/* (^report(54)) a program's type, as the statics give it: what its value is read back at, so a compiled function in it
   has its parameter's and its result's types for the converters */
let program_type = (map: Statics.Map.t, term: Exp.t): option(Typ.t) =>
  Statics.Map.lookup_exp(Exp.rep_id(term), map)
  |> Option.map(~f=Info.exp_ty);

let analyze_term = (term: Exp.t): (list(string), Exp.t) => {
  let (map, elab) = Statics.mk(CoreSettings.on, ctx(), term);
  (ErrorPrint.all(map), elab);
};

let evaluate = (e: Exp.t): Exp.t =>
  fst(Evaluator.evaluate(~env=Builtins.env_init, e));

let js_string = (s: string): Js.Unsafe.any =>
  Js.Unsafe.inject(Js.string(s));

let js_array = (xs: list(Js.Unsafe.any)): Js.Unsafe.any =>
  Js.Unsafe.inject(Js.array(Array.of_list(xs)));

let js_object = (fields: list((string, Js.Unsafe.any))): Js.Unsafe.any =>
  Js.Unsafe.inject(Js.Unsafe.obj(Array.of_list(fields)));

/* (^ticket(792)) an Int or a Nat as compiled code holds it (HazelJitValue):
   a number while it is a safe integer, a BigInt past that, so a big one
   goes out whole and comes back in whole */
let number_of_bigint = (b: Bigint.t): Js.Unsafe.any =>
  HazelJit.safe_int(b)
    ? Js.Unsafe.inject(
        Js.number_of_float(float_of_string(Bigint.to_string(b))),
      )
    : Js.Unsafe.fun_call(
        Js.Unsafe.js_expr("BigInt"),
        [|Js.Unsafe.inject(Js.string(Bigint.to_string(b)))|],
      );

/* (^ticket(792)) a JS BigInt's digits */
let bigint_of_js = (j: Js.Unsafe.any): Bigint.t =>
  Bigint.of_string(
    Js.to_string(Js.Unsafe.fun_call(Js.Unsafe.js_expr("String"), [|j|])),
  );

/* (^ticket(792)) a JS number that is a whole number and a safe integer
   (|n| < 2^53), which a Hazel Int holds exactly. Not through int_of_float:
   an int is 32 bits under js_of_ocaml, so 4293918720 came in as -1048576. */
let safe_whole = (f: float): bool =>
  Float.is_integer(f) && Float.(abs(f) <= 9007199254740991.);

let js_is_array = (j: Js.Unsafe.any): bool =>
  Js.to_bool(
    Js.Unsafe.fun_call(Js.Unsafe.js_expr("Array.isArray"), [|j|]),
  );

let js_elements = (j: Js.Unsafe.any): list(Js.Unsafe.any) =>
  Array.to_list(Js.to_array(Js.Unsafe.coerce(j)));

let js_kind = (j: Js.Unsafe.any): string =>
  Js.to_string(Js.typeof(Js.Unsafe.coerce(j)));

/* (^ticket(736)) The type a function declares for its parameter, as its
   value has it after elaboration (a type's name already its definition):
   fun s : S -> ..., fun (m, t) : (Int, Bool) -> ..., or none. */
let rec pat_type = (p: Pat.t): option(Typ.t) =>
  switch (p.term) {
  | Asc(_, t) => Some(t)
  | Parens(p) => pat_type(p)
  | _ => None
  };

let rec param_type = (f: Exp.t): option(Typ.t) =>
  switch (f.term) {
  | Fun(p, _, t, _) =>
    switch (pat_type(p), t) {
    | (Some(t), _) => Some(t)
    /* (^ticket(896)) the elaborated Fun's type is its parameter's
       (Statics: Fun(p, e, Some(p.ty), n)), not the function's: so a
       function typed on its let (let f : (x = Float) -> Float = fun r ->
       ...) has its parameter's type here. Read as an arrow, it gave none,
       and a whole number came in as an Int where a Float is declared,
       which the interpreter's arithmetic then stopped on */
    | (None, Some(t)) => Some(t)
    | (None, None) => None
    }
  | Closure(_, e)
  | Parens(e) => param_type(e)
  /* (let f : A -> B = fun x -> ...: the type is the binding's, not the
     parameter's) */
  | FixF(p, e, _) =>
    switch (param_type(e)) {
    | Some(t) => Some(t)
    | None => Option.bind(pat_type(p), ~f=arrow_domain)
    }
  | _ => None
  }
and arrow_domain = (t: Typ.t): option(Typ.t) =>
  switch (Typ.term_of(t)) {
  | Parens(t) => arrow_domain(t)
  | Arrow(a, _) => Some(a)
  | _ => None
  };

/* (^ticket(912)) The program's type aliases (type Game = ... in, a module's type members), by name, as the program being run
   defines them. A function typed on its let by an alias's name (let robot : Game -> Float = fun g -> ...) has that name as
   its parameter's type; of_js_at reads through these as through a recursive type's own name. Without them the argument
   came in untyped, each whole number an Int where a Float is declared, and the interpreter stopped on it (Snake's robot
   in Floats: Int 1 == 1., stuck). Collected from the program as written: elaboration drops a type alias, keeping its body
   (Statics' TyAlias), while a parameter's type still names it. Set when a program is run (run, run_program, jit_value)
   and kept by each function made from its value (function_of), so a later program's do not replace them. */
let program_aliases: ref(list((string, Typ.t))) = ref([]);
let collect_aliases = (e: Exp.t): list((string, Typ.t)) => {
  let found = ref([]);
  let _ =
    Exp.map_term(
      ~f_exp=
        (cont, e: Exp.t) => {
          switch (e.term) {
          | TyAlias({term: Var(x), _}, ty, _) =>
            found := [(TyVar.written(x), ty), ...found^]
          | _ => ()
          };
          cont(e);
        },
      e,
    );
  List.rev(found^);
};

/* (^ticket(915)) a type seen through its parentheses and the program's aliases (each name once, so a cycle ends) */
let rec seen = (~aliases: list((string, Typ.t)), t: Typ.t): Typ.t =>
  switch (Typ.term_of(t)) {
  | Parens(t) => seen(~aliases, t)
  | Var(v)
      when List.Assoc.mem(aliases, ~equal=String.equal, TyVar.written(v)) =>
    let name = TyVar.written(v);
    seen(
      ~aliases=List.filter(aliases, ~f=((n, _)) => !String.equal(n, name)),
      List.Assoc.find_exn(aliases, ~equal=String.equal, name),
    );
  | _ => t
  };
/* (^ticket(915)) an action's type, the builtin Act */
let is_act = (~aliases: list((string, Typ.t)), t: Typ.t): bool =>
  switch (Typ.term_of(seen(~aliases, t))) {
  | Named("Act", _) => true
  | Var(v) => String.equal(TyVar.written(v), "Act")
  | _ => false
  };
/* (trial/915-cells-fields) a record type's field, by its label; the record type T of Obj(T) */
let field_type =
    (~aliases: list((string, Typ.t)), t: Typ.t, l: string): option(Typ.t) => {
  let ts =
    switch (Typ.term_of(seen(~aliases, t))) {
    | Prod(ts) => ts
    | _ => [t]
    };
  List.find_map(ts, ~f=t =>
    switch (Typ.match_tup_label(t)) {
    | Some((l', t)) when String.equal(l, l') => Some(t)
    | _ => None
    }
  );
};
let obj_type = (~aliases: list((string, Typ.t)), t: Typ.t): option(Typ.t) =>
  switch (Typ.term_of(seen(~aliases, t))) {
  | Named("Obj", [t]) => Some(t)
  | _ => None
  };
/* a function type's parameter and result */
let arrow_parts =
    (~aliases: list((string, Typ.t)), t: Typ.t): option((Typ.t, Typ.t)) =>
  switch (Typ.term_of(seen(~aliases, t))) {
  | Arrow(a, b) => Some((a, b))
  | _ => None
  };

/* (^ticket(915), trial/915-cells-interp) A page's typed arrays in interpreted code, with the meaning compiled code gives
   them (where a page's Float32Array, Uint8Array or Int32Array crosses as itself, HazelLibCore.Direct's $TA). For one call
   from a page (call): each array where the declared type has Floats32, Bytes or Ints32 is copied into the interpreter's
   table (BuiltinsAct.arrays) and its handle (%arr:N) passed, one handle for an array passed twice; after the
   interpreter has run (an action to its end, answer_of), each array gets the table's contents back, element by element
   (a Float32Array's rounding is the table's already); then the handles are let go. */
module PageArrays = {
  /* (trial/915-cells-fields) and a page's object declared Obj(T) the same way, its fields copied into the table of
     objects (BuiltinsAct.objects) and back: back, what copies the table's contents back into js */
  type held = {
    js: Js.Unsafe.any,
    handle: int,
    back: unit => unit,
  };
  /* the arrays the call in progress has taken, if one is */
  let current: ref(option(ref(list(held)))) = ref(None);
  let class_of = (k: BuiltinsAct.kind): string =>
    switch (k) {
    | BuiltinsAct.F32 => "Float32Array"
    | BuiltinsAct.U8 => "Uint8Array"
    | BuiltinsAct.I32 => "Int32Array"
    };
  let kind_of = (type_name: string): option(BuiltinsAct.kind) =>
    switch (type_name) {
    | "Floats32" => Some(BuiltinsAct.F32)
    | "Bytes" => Some(BuiltinsAct.U8)
    | "Ints32" => Some(BuiltinsAct.I32)
    | _ => None
    };
  let instance = (j: Js.Unsafe.any, cls: string): bool =>
    Js.to_bool(
      Js.Unsafe.fun_call(
        Js.Unsafe.js_expr(
          "(function (v, c) { return v instanceof globalThis[c]; })",
        ),
        [|j, Js.Unsafe.inject(Js.string(cls))|],
      ),
    );
  /* j a typed array of the kind the type names */
  let fits = (type_name: string, j: Js.Unsafe.any): bool =>
    switch (kind_of(type_name)) {
    | Some(k) => instance(j, class_of(k))
    | None => false
    };
  /* a typed array of one of the three kinds, as compiled code gives one back */
  let is_typed = (j: Js.Unsafe.any): bool =>
    List.exists([BuiltinsAct.F32, BuiltinsAct.U8, BuiltinsAct.I32], ~f=k =>
      instance(j, class_of(k))
    );
  let length = (j: Js.Unsafe.any): int =>
    int_of_float(Js.float_of_number(Js.Unsafe.get(j, "length")));
  let handle_term = (h: int): Exp.t =>
    /* the unknown type, as a page's constructor has (of_js): an ascription to Floats32 is then consistent and goes */
    Exp.fresh(
      Constructor(
        BuiltinsAct.handle_prefix ++ string_of_int(h),
        Some(Some(Typ.temp(Unknown(Internal)))),
      ),
    );
  /* the page's array j, of the type named, as the interpreter's handle: a copy of it in the table, or the handle it has
     already in this call */
  let adopt = (type_name: string, j: Js.Unsafe.any): Exp.t => {
    let held =
      switch (current^) {
      | Some(held) => held
      /* (outside a call: in the table, and kept there) */
      | None => ref([])
      };
    switch (List.find(held^, ~f=x => Js.Unsafe.equals(x.js, j))) {
    | Some(x) => handle_term(x.handle)
    | None =>
      let k = Option.value_exn(kind_of(type_name));
      let xs =
        Array.init(length(j), ~f=i =>
          Js.float_of_number(Js.Unsafe.get(j, i))
        );
      let (h, _) = BuiltinsAct.adopt(k, xs);
      let back = () =>
        switch (Stdlib.Hashtbl.find_opt(BuiltinsAct.arrays, h)) {
        | Some((_, xs)) =>
          let n = min(Array.length(xs), length(j));
          for (i in 0 to n - 1) {
            Js.Unsafe.set(j, i, Js.number_of_float(xs[i]));
          };
        | None => ()
        };
      held :=
        [
          {
            js: j,
            handle: h,
            back,
          },
          ...held^,
        ];
      handle_term(h);
    };
  };
  /* (trial/915-cells-fields) j a page's plain object: not null, an array, a typed array */
  let plain_object = (j: Js.Unsafe.any): bool =>
    Js.to_bool(
      Js.Unsafe.fun_call(
        Js.Unsafe.js_expr(
          "(function (v) { return v !== null && typeof v === \"object\" && !Array.isArray(v) && !ArrayBuffer.isView(v); })",
        ),
        [|j|],
      ),
    );
  let obj_handle_term = (h: int): Exp.t =>
    Exp.fresh(
      Constructor(
        BuiltinsAct.obj_prefix ++ string_of_int(h),
        Some(Some(Typ.temp(Unknown(Internal)))),
      ),
    );
  /* (trial/915-cells-fields) the page's object j, declared Obj(T), as the interpreter's handle: its fields (read, j as a
     record of type T) copied into the table, or the handle it has already in this call; back(h) writes the table's
     fields back into j. Not a record as read: as read. */
  let adopt_obj =
      (j: Js.Unsafe.any, ~read: unit => Exp.t, ~back: (int, unit) => unit)
      : Exp.t => {
    let held =
      switch (current^) {
      | Some(held) => held
      | None => ref([])
      };
    switch (List.find(held^, ~f=x => Js.Unsafe.equals(x.js, j))) {
    | Some(x) => obj_handle_term(x.handle)
    | None =>
      let r = read();
      switch (BuiltinsAct.record_fields(r)) {
      | Some(fs) =>
        let (h, _) = BuiltinsAct.adopt_obj(fs);
        held :=
          [
            {
              js: j,
              handle: h,
              back: back(h),
            },
            ...held^,
          ];
        obj_handle_term(h);
      | None => r
      };
    };
  };
  let handle_of_name = (name: string): option(int) =>
    List.find_map(
      [BuiltinsAct.handle_prefix, BuiltinsAct.obj_prefix], ~f=prefix =>
      Option.bind(String.chop_prefix(name, ~prefix), ~f=Int.of_string_opt)
    );
  let held_js = (h: int): option(Js.Unsafe.any) =>
    Option.bind(current^, ~f=held => List.find(held^, ~f=x => x.handle == h))
    |> Option.map(~f=x => x.js);
  /* a handle as a page's array: in a call, one the page gave is its own (after copy_back); any other a new typed array
     with the table's contents */
  let out = (h: int): option(Js.Unsafe.any) =>
    switch (held_js(h)) {
    | Some(js) => Some(js)
    | None =>
      switch (Stdlib.Hashtbl.find_opt(BuiltinsAct.arrays, h)) {
      | Some((k, xs)) =>
        let a =
          Js.Unsafe.new_obj(
            Js.Unsafe.get(Js.Unsafe.global, class_of(k)),
            [|
              Js.Unsafe.inject(
                Js.number_of_float(float_of_int(Array.length(xs))),
              ),
            |],
          );
        Array.iteri(xs, ~f=(i, x) =>
          Js.Unsafe.set(a, i, Js.number_of_float(x))
        );
        Some(a);
      | None => None
      }
    };
  /* the interpreter's contents back into the page's arrays (and objects) */
  let copy_back = (): unit =>
    switch (current^) {
    | Some(held) => List.iter(held^, ~f=x => x.back())
    | None => ()
    };
  /* f(), one call from a page: the arrays it takes are let go after. (^ticket(915), trial/915-cells-holes) The call is
     one transaction (BuiltinsAct.transaction): if a run of an action in it stops (at a hole), every element it wrote is
     put back, the page's arrays get back what they had (answer_of), and the arrays the program keeps are as they were,
     so the program run again with the hole filled, on the same page state, answers as the complete program does */
  let call = (f: unit => 'a): 'a => {
    let outer = current^;
    let held = ref([]);
    current := Some(held);
    let finish = () => {
      List.iter(
        held^,
        ~f=x => {
          Stdlib.Hashtbl.remove(BuiltinsAct.arrays, x.handle);
          Stdlib.Hashtbl.remove(BuiltinsAct.objects, x.handle);
        },
      );
      current := outer;
    };
    switch (BuiltinsAct.transaction(f)) {
    | v =>
      finish();
      v;
    | exception e =>
      finish();
      raise(e);
    };
  };
  /* a call's argument as compiled code's value (the old way, jit_function's slow): a handle the page's own array
     (HazelJitValue.page_array), so compiled code writes it in place */
  let to_compiled = (arg: Exp.t): Js.Unsafe.any => {
    let outer = HazelJitValue.page_array^;
    HazelJitValue.page_array :=
      Some(name => Option.bind(handle_of_name(name), ~f=held_js));
    switch (HazelJitValue.to_js(arg)) {
    | v =>
      HazelJitValue.page_array := outer;
      v;
    | exception e =>
      HazelJitValue.page_array := outer;
      raise(e);
    };
  };
};

/* (^ticket(932), 2026-12-05) the arrays and objects of_js is inside: one met again (the page's world S refers to itself) is read
   as an empty hole, not read again, which overflowed the stack (OCaml's Stack_overflow, thrown to the page as an array) */
let of_js_path: ref(list(Js.Unsafe.any)) = ref([]);
let of_js_within = (j: Js.Unsafe.any, f: unit => Exp.t): Exp.t => {
  let outer = of_js_path^;
  of_js_path := [j, ...outer];
  switch (f()) {
  | v =>
    of_js_path := outer;
    v;
  | exception e =>
    of_js_path := outer;
    raise(e);
  };
};

/* A Hazel value as a JS value. ty: its type, where the statics give one (a program's value), so that a function in it
   has its declared parameter and result (function_of). */
let rec to_js = (~ty: option(Typ.t)=?, v: Exp.t): Js.Unsafe.any => {
  let aliases = program_aliases^;
  /* (^ticket(915)) a component's type, by its label, where ty is a labeled tuple's */
  let field_ty = (l: string): option(Typ.t) =>
    switch (Option.map(ty, ~f=seen(~aliases))) {
    | None => None
    | Some(t) =>
      let ts =
        switch (Typ.term_of(t)) {
        | Prod(ts) => ts
        | _ => [t]
        };
      List.find_map(ts, ~f=t =>
        switch (Typ.match_tup_label(t)) {
        | Some((l', t)) when String.equal(l, l') => Some(t)
        | _ => None
        }
      );
    };
  switch (v.term) {
  | Atom(Int(b))
  | Atom(Nat(b)) => number_of_bigint(b)
  | Atom(SInt(i)) => Js.Unsafe.inject(Js.number_of_float(float_of_int(i)))
  | Atom(Float(f)) => Js.Unsafe.inject(Js.number_of_float(f))
  | Atom(Bool(b)) => Js.Unsafe.inject(Js.bool(b))
  | Atom(String(s)) => js_string(s)
  | ListLit(xs) =>
    let el =
      Option.bind(ty, ~f=t =>
        switch (Typ.term_of(seen(~aliases, t))) {
        | List(t) => Some(t)
        | _ => None
        }
      );
    js_array(List.map(xs, ~f=x => to_js(~ty=?el, x)));
  | Tuple([]) => Js.Unsafe.inject(Js.null)
  | Tuple(xs) =>
    let labeled =
      List.filter_map(xs, ~f=(x: Exp.t) =>
        switch (x.term) {
        | TupLabel({term: Label(l), _}, v) =>
          Some((l, to_js(~ty=?field_ty(l), v)))
        | _ => None
        }
      );
    List.length(labeled) == List.length(xs)
      ? js_object(labeled)
      : js_array(
          switch (Option.bind(ty, ~f=prod_components(~aliases))) {
          | Some(ts) when List.length(ts) == List.length(xs) =>
            List.map2_exn(ts, xs, ~f=(t, x) => to_js(~ty=t, x))
          | _ => List.map(xs, ~f=x => to_js(x))
          },
        );
  /* a labeled tuple of one field */
  | TupLabel({term: Label(l), _}, x) =>
    js_object([(l, to_js(~ty=?field_ty(l), x))])
  /* (^ticket(915)) an array the interpreter holds by a handle: a page's own, in the call that gave it; any other, a
     new typed array with its contents */
  | Constructor(_)
  | Asc(_) when Option.is_some(BuiltinsAct.handle_of(v)) =>
    switch (Option.bind(BuiltinsAct.handle_of(v), ~f=PageArrays.out)) {
    | Some(a) => a
    | None => js_object([("hazel", js_string(DHExp.show(v)))])
    }
  /* (trial/915-cells-fields) an object the interpreter holds by a handle: a page's own, in the call that gave it; any
     other, a new object with its fields, each by its type in Obj(T) */
  | Constructor(_)
  | Asc(_) when Option.is_some(BuiltinsAct.obj_handle_of(v)) =>
    let h = Option.value_exn(BuiltinsAct.obj_handle_of(v));
    switch (
      PageArrays.held_js(h),
      Stdlib.Hashtbl.find_opt(BuiltinsAct.objects, h),
    ) {
    | (Some(js), _) => js
    | (None, Some(fs)) =>
      let rt = Option.bind(ty, ~f=obj_type(~aliases));
      js_object(
        List.map(Array.to_list(fs), ~f=((l, x)) =>
          (
            l,
            to_js(
              ~ty=?Option.bind(rt, ~f=t => field_type(~aliases, t, l)),
              x,
            ),
          )
        ),
      );
    | (None, None) => js_object([("hazel", js_string(DHExp.show(v)))])
    };
  | Constructor(name, _) => js_object([("tag", js_string(name))])
  | Ap(_, {term: Constructor(name, _), _}, arg) =>
    js_object([("tag", js_string(name)), ("value", to_js(arg))])
  | Parens(e) => to_js(~ty?, e)
  | Fun(_)
  | FixF(_)
  | Closure(_)
  | BuiltinFun(_) => function_of(~ty?, v)
  | _ => js_object([("hazel", js_string(DHExp.show(v)))])
  };
}
/* A Hazel function as a JS function: its arguments, one or a tuple of
   several, go to Hazel, and its result comes back as a JS value. ty: its
   declared type, if known, for its parameter where the function's own
   term has none, and for its result (answer_of) */
and function_of = (~ty: option(Typ.t)=?, f: Exp.t): Js.Unsafe.any => {
  let aliases = program_aliases^;
  let declared = Option.bind(ty, ~f=arrow_parts(~aliases));
  let param =
    switch (param_type(f)) {
    | Some(t) => Some(t)
    | None => Option.map(declared, ~f=fst)
    };
  let result = Option.map(declared, ~f=snd);
  Js.Unsafe.inject(
    Js.Unsafe.callback_with_arguments(args =>
      PageArrays.call(() =>
        answer_of(
          ~aliases,
          ~result,
          evaluate(
            Exp.fresh(
              Ap(Operators.Forward, f, arg_of_js(~aliases, param, args)),
            ),
          ),
        )
      )
    ),
  );
}
/* (^ticket(915)) an interpreted call's value as a page's answer: an action (the declared result Act) run to its end
   first, by run_act, as compiled code's converters run one ($ACT); then the page's arrays the call took get the
   interpreter's contents back (PageArrays.copy_back), whatever the result's type, as compiled code writes them in
   place; (trial/915-cells-holes) what they had before the call, if a run in it stopped */
and answer_of =
    (~aliases: list((string, Typ.t)), ~result: option(Typ.t), v: Exp.t)
    : Js.Unsafe.any => {
  let act = Option.exists(result, ~f=is_act(~aliases));
  let v = act ? evaluate(BuiltinsAct.run(v)) : v;
  /* (^ticket(915), trial/915-cells-holes) a run stopped in this call: the call's writes put back first, so the page's
     arrays get what they had */
  BuiltinsAct.undo_if_stopped();
  PageArrays.copy_back();
  act ? to_js(v) : to_js(~ty=?result, v);
}
/* (^ticket(736)) A JS call's arguments as one Hazel argument, read by the
   type the function declares, if any: one argument by the whole type,
   several by the tuple's components */
and arg_of_js =
    (
      ~aliases: list((string, Typ.t)),
      param: option(Typ.t),
      args: Js.Unsafe.any_js_array,
    )
    : Exp.t => {
  let args = Array.to_list(Js.to_array(Js.Unsafe.coerce(args)));
  switch (args, param) {
  | ([], _) => Exp.fresh(Tuple([]))
  | ([a], Some(t)) => of_js_at(~recs=aliases, t, a)
  | ([a], None) => of_js(a)
  | (many, Some(t)) =>
    switch (prod_components(~aliases, t)) {
    | Some(ts) when List.length(ts) == List.length(many) =>
      Exp.fresh(
        Tuple(
          List.map2_exn(ts, many, ~f=(t, x) =>
            of_js_at(~recs=aliases, t, x)
          ),
        ),
      )
    | _ => Exp.fresh(Tuple(List.map(many, ~f=of_js)))
    }
  | (many, None) => Exp.fresh(Tuple(List.map(many, ~f=of_js)))
  };
}
/* a product type's components, under its parentheses */
and prod_components =
    (~aliases: list((string, Typ.t)), t: Typ.t): option(list(Typ.t)) =>
  switch (Typ.term_of(t)) {
  | Parens(t) => prod_components(~aliases, t)
  | Prod(ts) => Some(ts)
  /* (^ticket(912)) an alias's name, seen through */
  | Var(v)
      when List.Assoc.mem(aliases, ~equal=String.equal, TyVar.written(v)) =>
    let name = TyVar.written(v);
    prod_components(
      ~aliases=List.filter(aliases, ~f=((n, _)) => !String.equal(n, name)),
      List.Assoc.find_exn(aliases, ~equal=String.equal, name),
    );
  | _ => None
  }
/* A JS value as a Hazel value. */
and of_js = (j: Js.Unsafe.any): Exp.t => {
  let kind = Js.to_string(Js.typeof(Js.Unsafe.coerce(j)));
  switch (kind) {
  | "number" =>
    let f: float = Js.float_of_number(Js.Unsafe.coerce(j));
    safe_whole(f)
      ? Exp.fresh(Atom(Int(HazelJitValue.whole(f))))
      : Exp.fresh(Atom(Float(f)));
  | "bigint" => Exp.fresh(Atom(Int(bigint_of_js(j))))
  | "boolean" => Exp.fresh(Atom(Bool(Js.to_bool(Js.Unsafe.coerce(j)))))
  | "string" => Exp.fresh(Atom(String(Js.to_string(Js.Unsafe.coerce(j)))))
  | "undefined" => Exp.fresh(Tuple([]))
  | "object" when Js.Unsafe.equals(j, Js.null) => Exp.fresh(Tuple([]))
  | _ when List.exists(of_js_path^, ~f=x => Js.Unsafe.equals(x, j)) =>
    Exp.fresh(EmptyHole)
  | _
      when
        Js.to_bool(
          Js.Unsafe.fun_call(Js.Unsafe.js_expr("Array.isArray"), [|j|]),
        ) =>
    of_js_within(j, () =>
      Exp.fresh(
        ListLit(
          Array.to_list(Js.to_array(Js.Unsafe.coerce(j)))
          |> List.map(~f=of_js),
        ),
      )
    )
  | _ =>
    of_js_within(
      j,
      () => {
        let tag = Js.Unsafe.get(j, "tag");
        if (String.equal(
              Js.to_string(Js.typeof(Js.Unsafe.coerce(tag))),
              "string",
            )) {
          /* A constructor carries its type once elaborated, and a JS one has
             none to give, so it gets the unknown type: ?, or ? -> ? when
             applied. Not None, the unelaborated form: an ascription to a sum
             type (a parameter `e : Event`) can only be pushed through a
             constructor with a type to check against the sum, so around an
             untyped one it stays, and a case on the value is stuck. Applied
             (? -> ?), the ascription checks its tag and its payload against
             the sum. With no value (?), it is only consistent with the sum,
             so a tag the sum does not have is not caught there: a case then
             finds no rule for it (or a wildcard's). */
          let name = Js.to_string(Js.Unsafe.coerce(tag));
          let value = Js.Unsafe.get(j, "value");
          String.equal(js_kind(value), "undefined")
            ? constructor_of(name, None)
            : constructor_of(name, Some(of_js(value)));
        } else {
          let keys =
            Array.to_list(Js.to_array(Js.object_keys(Js.Unsafe.coerce(j))))
            |> List.map(~f=Js.to_string);
          Exp.fresh(
            Tuple(
              List.map(keys, ~f=k =>
                Exp.fresh(
                  TupLabel(
                    Exp.fresh(Label(k)),
                    of_js(Js.Unsafe.get(j, k)),
                  ),
                )
              ),
            ),
          );
        };
      },
    )
  };
}

/* (^ticket(736)) A JS value as a Hazel value of type ty. A JS array cannot
   say whether it is a tuple or a list ([3, 4] is either), and a list met
   with a product type is stuck: {tag: "Two", value: [3, true]} never
   matched Two(m, t). So the type decides, all the way down: an array is a
   tuple for a product of its length, a list for a list type; an object a
   labeled tuple in the type's order, by its labels; a constructor's value
   by its own type in the sum; a number as the number type asks (a whole
   number for a Float is a Float). Where the type gives nothing to go by
   (?, a type variable, a recursive type's own name), of_js as before. */
and of_js_at =
    (~recs: list((string, Typ.t)), ty: Typ.t, j: Js.Unsafe.any): Exp.t => {
  /* (a recursive type's own name, Cmd in Flip(Int, Cmd), is read as the
     whole recursive type again: recs, the names bound around here) */
  let at = (t: Typ.t, x: Js.Unsafe.any): Exp.t => of_js_at(~recs, t, x);
  let kind = js_kind(j);
  let number = () => Js.float_of_number(Js.Unsafe.coerce(j));
  let whole = () =>
    String.equal(kind, "number") && Float.is_integer(number());
  switch (Typ.term_of(ty)) {
  | Parens(t) => at(t, j)
  | Rec(tp, t) =>
    switch (tp.term) {
    | Var(name) =>
      of_js_at(~recs=[(TyVar.written(name), ty), ...recs], t, j)
    | _ => at(t, j)
    }
  | Var(v) when List.Assoc.mem(recs, ~equal=String.equal, TyVar.written(v)) =>
    at(List.Assoc.find_exn(recs, ~equal=String.equal, TyVar.written(v)), j)
  /* (^ticket(915)) a page's typed array of the kind declared: copied into the interpreter's table, its handle the value
     (PageArrays); of another kind, or not one, read as before */
  | Var(v)
      when
        List.mem(
          ["Floats32", "Bytes", "Ints32"],
          TyVar.written(v),
          ~equal=String.equal,
        )
        && PageArrays.fits(TyVar.written(v), j) =>
    PageArrays.adopt(TyVar.written(v), j)
  /* (trial/915-cells-fields) a page's object declared Obj(T): read as a record of T, copied into the interpreter's
     table of objects, its handle the value; after the call, each field written back to it by its type (PageArrays) */
  | Named("Obj", [t]) when PageArrays.plain_object(j) =>
    let aliases = program_aliases^;
    PageArrays.adopt_obj(
      j,
      ~read=() => at(t, j),
      ~back=
        (h, ()) =>
          switch (Stdlib.Hashtbl.find_opt(BuiltinsAct.objects, h)) {
          | Some(fs) =>
            Array.iter(fs, ~f=((l, x)) =>
              Js.Unsafe.set(
                j,
                Js.string(l),
                to_js(~ty=?field_type(~aliases, t, l), x),
              )
            )
          | None => ()
          },
    );
  | Atom(Float) when String.equal(kind, "number") =>
    Exp.fresh(Atom(Float(number())))
  | Atom(Int) when whole() =>
    Exp.fresh(Atom(Int(HazelJitValue.whole(number()))))
  | Atom(Nat) when whole() && Float.(number() >= 0.) =>
    Exp.fresh(Atom(Nat(HazelJitValue.whole(number()))))
  /* (^ticket(792)) a JS BigInt, as compiled code gives one past 2^53 */
  | Atom(Int) when String.equal(kind, "bigint") =>
    Exp.fresh(Atom(Int(bigint_of_js(j))))
  | Atom(Nat)
      when
        String.equal(kind, "bigint")
        && Bigint.compare(bigint_of_js(j), Bigint.zero) >= 0 =>
    Exp.fresh(Atom(Nat(bigint_of_js(j))))
  | Atom(SInt) when whole() =>
    Exp.fresh(Atom(SInt(int_of_float(number()))))
  | List(t) when js_is_array(j) =>
    Exp.fresh(ListLit(List.map(js_elements(j), ~f=x => at(t, x))))
  | Prod(ts)
      when js_is_array(j) && List.length(js_elements(j)) == List.length(ts) =>
    Exp.fresh(Tuple(List.map2_exn(ts, js_elements(j), ~f=at)))
  | Prod(ts)
      when String.equal(kind, "object") && !Js.Unsafe.equals(j, Js.null) =>
    /* a labeled tuple, every field there: in the type's order */
    let fields =
      List.map(ts, ~f=(t: Typ.t) =>
        switch (Typ.term_of(t)) {
        | TupLabel(l, t) =>
          switch (Typ.term_of(l)) {
          | Label(name)
              when
                !String.equal(js_kind(Js.Unsafe.get(j, name)), "undefined") =>
            Some(
              Exp.fresh(
                TupLabel(
                  Exp.fresh(Label(name)),
                  at(t, Js.Unsafe.get(j, name)),
                ),
              ),
            )
          | _ => None
          }
        | _ => None
        }
      );
    List.for_all(fields, ~f=Option.is_some)
      ? Exp.fresh(Tuple(List.filter_map(fields, ~f=x => x))) : of_js(j);
  | Sum(variants)
      when
        String.equal(kind, "object")
        && !Js.Unsafe.equals(j, Js.null)
        && String.equal(js_kind(Js.Unsafe.get(j, "tag")), "string") =>
    let name = Js.to_string(Js.Unsafe.coerce(Js.Unsafe.get(j, "tag")));
    let value = Js.Unsafe.get(j, "value");
    let arg =
      List.find_map(variants, ~f=v =>
        switch (v) {
        | ConstructorMap.Variant(c, _, Some(t)) when String.equal(c, name) =>
          Some(t)
        | _ => None
        }
      );
    switch (arg) {
    | Some(t) when !String.equal(js_kind(value), "undefined") =>
      constructor_of(name, Some(at(t, value)))
    | _ => of_js(j)
    };
  | _ => of_js(j)
  };
}
/* A constructor from JS, applied to its value or not. A constructor carries
   its type once elaborated, and a JS one has none to give, so it gets the
   unknown type: ?, or ? -> ? when applied (see of_js). */
and constructor_of = (name: string, value: option(Exp.t)): Exp.t => {
  let unknown = Typ.temp(Unknown(Internal));
  switch (value) {
  | None => Exp.fresh(Constructor(name, Some(Some(unknown))))
  | Some(v) =>
    Exp.fresh(
      Ap(
        Operators.Forward,
        Exp.fresh(
          Constructor(
            name,
            Some(Some(Typ.temp(Arrow(unknown, unknown)))),
          ),
        ),
        v,
      ),
    )
  };
};

let errors_js = (errs: list(string)): Js.Unsafe.any =>
  js_array(List.map(errs, ~f=js_string));

let analyze = (text: string): Js.Unsafe.any =>
  switch (term_of(text)) {
  | None =>
    js_object([("errors", errors_js(["the program does not parse"]))])
  | Some(term) =>
    let (errs, _) = analyze_term(term);
    js_object([("errors", errors_js(errs))]);
  };

let run = (text: string): Js.Unsafe.any =>
  switch (term_of(text)) {
  | None =>
    js_object([
      ("errors", errors_js(["the program does not parse"])),
      ("value", Js.Unsafe.inject(Js.undefined)),
    ])
  | Some(term) =>
    let (map, elab) = Statics.mk(CoreSettings.on, ctx(), term);
    program_aliases := collect_aliases(term);
    js_object([
      ("errors", errors_js(ErrorPrint.all(map))),
      /* (^ticket(915)) by the program's type: a function's declared result, an action run (answer_of) */
      ("value", to_js(~ty=?program_type(map, term), evaluate(elab))),
    ]);
  };

/* A program of named modules, from a page's spec */
type program_spec = {
  preamble: string,
  modules: list((string, string)),
  tail: string,
};

let js_is_object = (j: Js.Unsafe.any): bool =>
  String.equal(Js.to_string(Js.typeof(Js.Unsafe.coerce(j))), "object")
  && !Js.Unsafe.equals(j, Js.null);

/* j[key] when j is an object and that is a string, else default */
let js_field_string = (j: Js.Unsafe.any, key: string, ~default: string) =>
  if (js_is_object(j)) {
    let v = Js.Unsafe.get(j, key);
    String.equal(Js.to_string(Js.typeof(Js.Unsafe.coerce(v))), "string")
      ? Js.to_string(Js.Unsafe.coerce(v)) : default;
  } else {
    default;
  };

/* What is missing is empty: no preamble, no modules, and () for the
   tail */
let program_spec_of_js = (j: Js.Unsafe.any): program_spec => {
  let modules =
    js_is_object(j)
      ? Js.Unsafe.get(j, "modules") : Js.Unsafe.inject(Js.undefined);
  let modules =
    Js.to_bool(
      Js.Unsafe.fun_call(Js.Unsafe.js_expr("Array.isArray"), [|modules|]),
    )
      ? Array.to_list(Js.to_array(Js.Unsafe.coerce(modules)))
        |> List.map(~f=m =>
             (
               js_field_string(m, "name", ~default=""),
               js_field_string(m, "text", ~default=""),
             )
           )
      : [];
  {
    preamble: js_field_string(j, "preamble", ~default=""),
    modules,
    tail: js_field_string(j, "tail", ~default="()"),
  };
};

type program_analysis = {
  errors: list(ModuleProgram.error),
  holes: list((string, int)),
  program_holes: int,
  incomplete: list((string, int)),
  program_incomplete: int,
  elab: Exp.t,
  /* the program's type, from the statics */
  ty: option(Typ.t),
  /* (^ticket(912)) its type aliases, from the program as written */
  aliases: list((string, Typ.t)),
};

/* The parts the last program was read from, so a page that calls again
   as one module is edited has only that module read again */
let parts_read = ModuleProgram.cache();

let analyze_program_spec = (spec: program_spec): program_analysis => {
  let program =
    ModuleProgram.of_texts_cached(
      parts_read,
      ~preamble=spec.preamble,
      ~modules=spec.modules,
      ~tail=spec.tail,
    );
  let (map, elab) = Statics.mk(CoreSettings.on, ctx(), program.term);
  let (holes, program_holes) = ModuleProgram.holes(program);
  let (incomplete, program_incomplete) = ModuleProgram.incomplete(program);
  {
    errors: ModuleProgram.errors(program, map),
    holes,
    program_holes,
    incomplete,
    program_incomplete,
    elab,
    ty: program_type(map, program.term),
    aliases: collect_aliases(program.term),
  };
};

/* milliseconds, for timing. A method call (Util.JsUtil.precise_timestamp),
   which js_of_ocaml keeps where it is written. The inlined JS expression
   this was before was taken for pure and moved to where its value is used,
   after the call, so the build's `ms` was the difference of two clock
   readings in a row: 0, or a little below. */
let now = (): float => Util.JsUtil.precise_timestamp();

let counts_js = (counts: list((string, int))): Js.Unsafe.any =>
  js_object(
    List.map(counts, ~f=((name, n)) =>
      (name, Js.Unsafe.inject(Js.number_of_float(float_of_int(n))))
    ),
  );

let int_js = (n: int): Js.Unsafe.any =>
  Js.Unsafe.inject(Js.number_of_float(float_of_int(n)));

/* A program's errors, holes and incomplete tiles, as analyzeProgram gives
   them (and embed mode's status message): { ok, errors, holes,
   programHoles, incomplete, programIncomplete } */
let analysis_fields =
    (
      ~errors: list(ModuleProgram.error),
      ~holes: list((string, int)),
      ~program_holes: int,
      ~incomplete: list((string, int)),
      ~program_incomplete: int,
    )
    : list((string, Js.Unsafe.any)) => {
  let none = List.for_all(~f=((_, n)) => n == 0);
  let ok =
    List.is_empty(errors)
    && program_holes == 0
    && none(holes)
    && program_incomplete == 0
    && none(incomplete);
  [
    ("ok", Js.Unsafe.inject(Js.bool(ok))),
    (
      "errors",
      js_array(
        List.map(errors, ~f=(e: ModuleProgram.error) =>
          js_object([
            (
              "module",
              switch (e.module_) {
              | Some(name) => js_string(name)
              | None => Js.Unsafe.inject(Js.null)
              },
            ),
            ("message", js_string(e.message)),
            ("id", js_string(Id.to_string(e.id))),
          ])
        ),
      ),
    ),
    ("holes", counts_js(holes)),
    ("programHoles", int_js(program_holes)),
    ("incomplete", counts_js(incomplete)),
    ("programIncomplete", int_js(program_incomplete)),
  ];
};

let program_fields =
    (a: program_analysis, ~ms: float): list((string, Js.Unsafe.any)) =>
  analysis_fields(
    ~errors=a.errors,
    ~holes=a.holes,
    ~program_holes=a.program_holes,
    ~incomplete=a.incomplete,
    ~program_incomplete=a.program_incomplete,
  )
  @ [("ms", Js.Unsafe.inject(Js.number_of_float(ms)))];

let analyze_program = (spec: Js.Unsafe.any): Js.Unsafe.any => {
  let t0 = now();
  let a = analyze_program_spec(program_spec_of_js(spec));
  js_object(program_fields(a, ~ms=now() -. t0));
};

/* Run whatever the errors and holes, as run does: ok says whether to
   trust the value */
let run_program = (spec: Js.Unsafe.any): Js.Unsafe.any => {
  let t0 = now();
  let a = analyze_program_spec(program_spec_of_js(spec));
  program_aliases := a.aliases;
  /* (^ticket(915)) by the program's type: a function's declared result, an action run (answer_of) */
  let value = to_js(~ty=?a.ty, evaluate(a.elab));
  js_object(program_fields(a, ~ms=now() -. t0) @ [("value", value)]);
};

/* ---- hazel-jit: a program compiled to JavaScript (Matthew, 2026-11-23:
   "so that hazel code can be parsed and jitted from the npm package API as
   well")

     Hazel.compile(text)         -> { errors, compiled, js, runtime, reason,
                                      ms }
     Hazel.compileProgram(spec)  -> analyzeProgram's fields, and the same
     Hazel.jit(text)             -> { errors, compiled, reason, value, ms }
     Hazel.jitProgram(spec)      -> analyzeProgram's fields, and the same

   compile gives hazel-jit's JavaScript for the program: js, the body of a
   function of one argument, $R, and runtime, the source of the object to
   pass as $R. new Function("$R", js)(eval("(" + runtime + ")")) is then
   the program's value in hazel-jit's shapes (HazelJit.re says them: a list
   is null, a cell {$h, $n} or a segment {$h, $n, $a, $i} of an array (^ticket(909)),
   a constructor {$c, $v}, a tuple whose every entry is
   labeled a plain object by its labels, any other tuple an array with its
   labels as keys too). A page can keep the two strings in a file and skip
   Hazel altogether, as hazeljs-examples' compiled.js files do.

   jit compiles the program and runs it compiled, and gives its value in
   this library's shapes, as run does. A function the compiled code made
   stays compiled: calling it reads its arguments as a function from run
   does, by the type it declares, and runs the compiled code. A call the
   compiled code does not finish (an invalid operation, something
   indeterminate, a form it does not compile) is run again by the
   interpreter, whose answer it is.

   compiled: whether the value runs compiled; when not, reason says why
   (the first form hazel-jit does not compile: a hole, a test, ...) and
   jit's value is the interpreter's, as run gives it.

   The rule for a page (^ticket(847), decision 4 of ^report(54); Matthew,
   2026-11-24: "Yes, take the leans"): what a page gives a compiled
   function, and what it gets back, it does not change afterwards, as React
   has it for its state. Hazel's values never change, and the converters keep
   a record of plain values as the page's own object and remember what they
   converted, so a page that changes one would change a Hazel value under
   compiled code. Make a changed copy instead ({...r, x: 2}, [...xs, 5]).

     Hazel.development(on)       -> on, a boolean: while on, what a page gives
                                    a compiled function (one with converters,
                                    from a declared type) and what it gets
                                    back are frozen, all the way down, so a
                                    page that breaks the rule throws where it
                                    does (in strict code; elsewhere the change
                                    is ignored) rather than giving a wrong
                                    answer later. For development: freezing
                                    costs a walk of every value that crosses. */

let development = (on: bool): bool => {
  Js.Unsafe.set(
    Js.Unsafe.global,
    "$hazelJitDevelopment",
    Js.Unsafe.inject(Js.bool(on)),
  );
  on;
};

let js_keys = (v: Js.Unsafe.any): list(string) =>
  Js.to_array(
    Js.Unsafe.meth_call(
      Js.Unsafe.get(Js.Unsafe.global, "Object"),
      "keys",
      [|v|],
    ),
  )
  |> Array.to_list
  |> List.map(~f=k => Js.to_string(k));

let is_index = (k: string): bool =>
  !String.is_empty(k) && String.for_all(k, ~f=Char.is_digit);

let rec arrow_codomain = (t: Typ.t): option(Typ.t) =>
  switch (Typ.term_of(t)) {
  | Parens(t) => arrow_codomain(t)
  | Arrow(_, b) => Some(b)
  | _ => None
  };

/* the type a function declares for its result, if any */
let result_type = (f: Exp.t): option(Typ.t) =>
  switch (f.term) {
  | Fun(_, _, Some(t), _) => arrow_codomain(t)
  | _ => None
  };

let compile_elab = (elab: Exp.t): result(HazelJit.compiled, string) =>
  switch (HazelJit.compile_full(~env=Builtins.env_init, elab)) {
  | c => Ok(c)
  | exception (HazelJit.Unsupported(why)) => Error(why)
  };

/* (^report(54): converters by declared type) A compiled function's arguments and answer converted straight between a
   page's values and compiled code's shapes, by the function's declared types, in JavaScript made once for the
   function: no Hazel value made on the way (the old way, through Hazel's values, cost most of the jit's time on 34 of
   report 063's 45 operations, and about seventy times cells for a large list). The shapes are the old way's, exactly:
   a page's number, boolean and string are compiled code's; a list an array one way and cells the other; a labeled
   tuple an object one way and an array carrying its labels the other; an unlabeled tuple an array both ways; a
   constructor {tag, value} one way and {c, v} the other; the empty tuple null and []. Where a type gives nothing to go
   by (?, a function type, a type variable, a tuple both labeled and not), there are no converters, and every call goes
   the old way; where a value does not fit its type at run time (a number that is not whole for an Int, a tag the sum
   does not have), or the compiled code stops (an invalid operation, something indeterminate), that call goes the old
   way, which falls back to the interpreter as before. */
module Direct = {
  exception No;
  type st = {
    ts: HazelJitValue.types,
    mutable defs: list(string),
    mutable named: list((string, string)),
    mutable n: int,
    /* the types met, each with its pair of memos (K[i]) */
    mutable keys: list(string),
  };
  let fresh = (st: st, base: string): string => {
    st.n = st.n + 1;
    base ++ string_of_int(st.n);
  };
  let q = HazelJit.js_string;
  /* a named converter, made once: recursive types and type aliases call it by name, so it is registered before its
     body is made */
  let named = (st: st, key: string, x: string, body: string => string): string => {
    switch (List.Assoc.find(st.named, ~equal=String.equal, key)) {
    | Some(f) => f ++ "(" ++ x ++ ")"
    | None =>
      let f = fresh(st, "c");
      st.named = [(key, f), ...st.named];
      let b = body("v");
      st.defs = [
        "function " ++ f ++ "(v) { return " ++ b ++ "; }",
        ...st.defs,
      ];
      f ++ "(" ++ x ++ ")";
    };
  };
  let labeled = (ts: list(Typ.t)): option(list((string, Typ.t))) => {
    let ls =
      List.map(ts, ~f=(t: Typ.t) =>
        switch (Typ.term_of(t)) {
        | TupLabel(l, t) =>
          switch (Typ.term_of(l)) {
          | Label(name) => Some((name, t))
          | _ => None
          }
        | _ => None
        }
      );
    if (List.for_all(ls, ~f=Option.is_some)) {
      Some(List.filter_opt(ls));
    } else if (List.for_all(ls, ~f=Option.is_none)) {
      None;
    } else {
      raise(No);
    };
  };
  let variants =
      (vs: ConstructorMap.t(Typ.t)): list((string, option(Typ.t))) =>
    List.map(vs, ~f=v =>
      switch (v) {
      | ConstructorMap.Variant(c, _, t) => (c, t)
      | ConstructorMap.BadEntry(_) => raise(No)
      }
    );
  /* (Matthew, 2026-11-23: "notice that we've arrived at a node in the value tree where all subnodes are converted")
     The converted-closed invariant: a value in a type's memo was converted together with everything below it, so a
     converter that meets it returns its other side at once and does not descend. A node goes into the memo only after
     its whole subtree is converted, both ways at once (page to compiled and compiled to page), so a value handed back
     (the state a page got from one call, given to the next) or a part shared with one converted before costs one
     lookup. Hazel's values are never changed, so a memo stays right as long as a page does not change an object it
     gave or got (the rule for a page). The memos are by type, kept as links on the objects (so they go when the objects go), and shared by every compiled function on the page.
     A node with no converted form (a hole, a mark: not yet) would be a leaf here, held whole, converted-closed by
     itself. */
  let rec tkey = (recs: list((string, string)), t: Typ.t): string =>
    switch (Typ.term_of(t)) {
    | Parens(t) => tkey(recs, t)
    | Atom(Int) => "I"
    | Atom(Nat) => "N"
    | Atom(SInt) => "S"
    | Atom(Float) => "F"
    | Atom(Bool) => "B"
    | Atom(String) => "T"
    | List(t) => "[" ++ tkey(recs, t) ++ "]"
    | Prod(ts) =>
      "("
      ++ String.concat(
           ~sep=",",
           List.map(ts, ~f=(t: Typ.t) =>
             switch (Typ.term_of(t)) {
             | TupLabel({term: Label(l), _}, t) => l ++ "=" ++ tkey(recs, t)
             | _ => tkey(recs, t)
             }
           ),
         )
      ++ ")"
    | Sum(vs) =>
      "<"
      ++ String.concat(
           ~sep="|",
           List.map(variants(vs), ~f=((c, t)) =>
             switch (t) {
             | None => c
             | Some(t) => c ++ ":" ++ tkey(recs, t)
             }
           ),
         )
      ++ ">"
    | Rec(tp, body) =>
      switch (tp.term) {
      | Var(name) =>
        let name = TyVar.written(name);
        "rec " ++ name ++ "." ++ tkey([(name, name), ...recs], body);
      | _ => raise(No)
      }
    /* (^ticket(915)) a page's typed array */
    | Var(v)
        when
          List.mem(
            ["Floats32", "Bytes", "Ints32"],
            TyVar.written(v),
            ~equal=String.equal,
          )
          && !List.Assoc.mem(recs, ~equal=String.equal, TyVar.written(v)) =>
      "%" ++ TyVar.written(v)
    /* (^ticket(915), trial/915-cells-types) Cell(T), Act(T): a ? parameter keyed as ? */
    | Named(name, ts) =>
      "%"
      ++ name
      ++ "("
      ++ String.concat(
           ~sep=",",
           List.map(ts, ~f=(t: Typ.t) =>
             switch (Typ.term_of(t)) {
             | Unknown(_) => "?"
             | _ => tkey(recs, t)
             }
           ),
         )
      ++ ")"
    | Var(name) =>
      let name = TyVar.written(name);
      List.Assoc.mem(recs, ~equal=String.equal, name)
        ? "'" ++ name : "alias " ++ name;
    | _ => raise(No)
    };
  /* the type's memo pair, K[i] in the JavaScript */
  let memo = (st: st, recs: list((string, string)), t: Typ.t): string => {
    let k = tkey(recs, t);
    let ks = List.rev(st.keys);
    let i =
      switch (List.findi(ks, ~f=(_, x) => String.equal(x, k))) {
      | Some((i, _)) => i
      | None =>
        st.keys = [k, ...st.keys];
        List.length(ks);
      };
    "K[" ++ string_of_int(i) ++ "]";
  };
  /* a compound node through its memo: way "$mi" (in) or "$mo" (out); build makes the node from v, its own name */
  let through =
      (
        st: st,
        recs,
        t: Typ.t,
        way: string,
        x: string,
        build: string => string,
      )
      : string => {
    let v = fresh(st, "v");
    way
    ++ "("
    ++ memo(st, recs, t)
    ++ ", "
    ++ x
    ++ ", "
    ++ v
    ++ " => "
    ++ build(v)
    ++ ")";
  };
  /* a page's value x (a JS expression) as compiled code's, of type t; recs: the recursive types' names in scope, each
     with its converter's key */
  /* (^ticket(847)) a field's type a plain value's, and its label a key compiled code keeps as it is */
  let rec atom_type = (t: Typ.t): bool =>
    switch (Typ.term_of(t)) {
    | Parens(t) => atom_type(t)
    | Atom(Int | Nat | SInt | Float | Bool | String) => true
    /* (^ticket(915)) a page's typed array crosses as itself; (trial/915-cells-fields) and an object, Obj(T) */
    | Named("Obj", _) => true
    | Var(v) =>
      List.mem(
        ["Floats32", "Bytes", "Ints32"],
        TyVar.written(v),
        ~equal=String.equal,
      )
    | _ => false
    };
  /* (^ticket(915)) the JS class of a page's typed array, by its Hazel type's name */
  let typed_array = (name: string): option(string) =>
    switch (name) {
    | "Floats32" => Some("Float32Array")
    | "Bytes" => Some("Uint8Array")
    | "Ints32" => Some("Int32Array")
    | _ => None
    };
  let rec int_type = (t: Typ.t): bool =>
    switch (Typ.term_of(t)) {
    | Parens(t) => int_type(t)
    | Atom(Int | Nat) => true
    | _ => false
    };
  let plain_fields = (fields: list((string, Typ.t))): bool =>
    List.for_all(fields, ~f=((l, t)) =>
      atom_type(t) && String.equal(HazelJit.label_key(l), l)
    );
  let rec inn =
          (st: st, recs: list((string, string)), t: Typ.t, x: string)
          : string =>
    switch (Typ.term_of(t)) {
    | Parens(t) => inn(st, recs, t, x)
    | Atom(Int) => "$I(" ++ x ++ ")"
    | Atom(Nat) => "$N(" ++ x ++ ")"
    | Atom(SInt) => "$S(" ++ x ++ ")"
    | Atom(Float) => "$F(" ++ x ++ ")"
    | Atom(Bool) => "$B(" ++ x ++ ")"
    | Atom(String) => "$T(" ++ x ++ ")"
    | List(el) =>
      through(
        st,
        recs,
        t,
        "$mi",
        x,
        v => {
          let e = fresh(st, "e");
          "$Lin(" ++ v ++ ", " ++ e ++ " => " ++ inn(st, recs, el, e) ++ ")";
        },
      )
    | Prod([]) => "$Uin(" ++ x ++ ")"
    | Prod(ts) =>
      switch (labeled(ts)) {
      | Some(fields) =>
        /* (^ticket(847), idea A, trial) a record is a plain object in compiled code too: one whose fields are all plain
           values (numbers, booleans, strings) under keys compiled code keeps as they are crosses as the page's own
           object, its fields checked, no copy and nothing to remember; any other, a new object, through the memo */
        if (plain_fields(fields)) {
          let v = fresh(st, "r");
          "$id("
          ++ x
          ++ ", "
          ++ v
          ++ " => ("
          ++ v
          ++ " === null || typeof "
          ++ v
          ++ " !== \"object\" || Array.isArray("
          ++ v
          ++ ") ? fail() : 0, "
          ++ String.concat(
               List.map(fields, ~f=((l, t)) =>
                 inn(st, recs, t, v ++ "[" ++ q(l) ++ "]") ++ ", "
               ),
             )
          ++ v
          ++ "))";
        } else {
          through(st, recs, t, "$mi", x, v =>
            "{ if ("
            ++ v
            ++ " === null || typeof "
            ++ v
            ++ " !== \"object\" || Array.isArray("
            ++ v
            ++ ")) fail(); return {"
            ++ String.concat(
                 ~sep=", ",
                 List.map(fields, ~f=((l, t)) =>
                   q(HazelJit.label_key(l))
                   ++ ": "
                   ++ inn(st, recs, t, v ++ "[" ++ q(l) ++ "]")
                 ),
               )
            ++ "}; }"
          );
        }
      | None =>
        through(
          st,
          recs,
          t,
          "$mi",
          x,
          v => {
            let vals =
              List.mapi(ts, ~f=(i, t) =>
                inn(st, recs, t, v ++ "[" ++ string_of_int(i) ++ "]")
              );
            "Array.isArray("
            ++ v
            ++ ") && "
            ++ v
            ++ ".length === "
            ++ string_of_int(List.length(ts))
            ++ " ? ["
            ++ String.concat(~sep=", ", vals)
            ++ "] : fail()";
          },
        )
      }
    | Sum(vs) =>
      through(
        st,
        recs,
        t,
        "$mi",
        x,
        v => {
          let arms =
            List.map(variants(vs), ~f=((c, t)) =>
              "case "
              ++ q(c)
              ++ ": return "
              ++ (
                switch (t) {
                | None => "{$c: " ++ q(c) ++ "}"
                | Some(t) =>
                  "{$c: "
                  ++ q(c)
                  ++ ", $v: "
                  ++ inn(st, recs, t, v ++ ".value")
                  ++ "}"
                }
              )
              ++ "; "
            );
          "{ if ("
          ++ v
          ++ " === null || typeof "
          ++ v
          ++ " !== \"object\") fail(); switch ("
          ++ v
          ++ ".tag) { "
          ++ String.concat(arms)
          ++ "default: fail(); } }";
        },
      )
    | Rec(tp, body) =>
      switch (tp.term) {
      | Var(name) =>
        let name = TyVar.written(name);
        let key =
          "in rec " ++ name ++ " " ++ string_of_int(List.length(recs));
        named(st, key, x, v => inn(st, [(name, key), ...recs], body, v));
      | _ => raise(No)
      }
    | Var(name) =>
      let name = TyVar.written(name);
      switch (List.Assoc.find(recs, ~equal=String.equal, name)) {
      | Some(key) => named(st, key, x, _ => raise(No))
      | None =>
        switch (Stdlib.Hashtbl.find_opt(st.ts.aliases, name)) {
        | Some(t) =>
          named(st, "in alias " ++ name, x, v => inn(st, recs, t, v))
        /* (^ticket(915)) a page's typed array, as itself, its class checked */
        | None =>
          switch (typed_array(name)) {
          | Some(cls) => "$TA(" ++ x ++ ", " ++ cls ++ ")"
          | None => raise(No)
          }
        }
      };
    /* (trial/915-cells-fields) a page's object declared Obj(T), as itself: compiled code writes its fields in place */
    | Named("Obj", _) => "$OBJ(" ++ x ++ ")"
    | _ => raise(No)
    };
  /* compiled code's value y as a page's, of type t */
  let rec out =
          (st: st, recs: list((string, string)), t: Typ.t, y: string)
          : string =>
    switch (Typ.term_of(t)) {
    | Parens(t) => out(st, recs, t, y)
    | Atom(Int | Nat) => "$oI(" ++ y ++ ")"
    | Atom(SInt | Float) => "$F(" ++ y ++ ")"
    | Atom(Bool) => "$B(" ++ y ++ ")"
    | Atom(String) => "$T(" ++ y ++ ")"
    | List(el) =>
      through(
        st,
        recs,
        t,
        "$mo",
        y,
        v => {
          let e = fresh(st, "e");
          "$Lout(" ++ v ++ ", " ++ e ++ " => " ++ out(st, recs, el, e) ++ ")";
        },
      )
    | Prod([]) => "$Uout(" ++ y ++ ")"
    | Prod(ts) =>
      let n = string_of_int(List.length(ts));
      switch (labeled(ts)) {
      | Some(fields) =>
        /* (^ticket(847), idea A) compiled code's record, an object: one of plain values goes to the page as it is (an
           Int past 2^53, a BigInt, makes a copy, as a number); any other, a new object through the memo */
        if (plain_fields(fields)) {
          let v = fresh(st, "r");
          let at = l => v ++ "[" ++ q(l) ++ "]";
          let ints =
            List.filter_map(fields, ~f=((l, t)) =>
              int_type(t)
                ? Some("typeof " ++ at(l) ++ " === \"number\"") : None
            );
          let others =
            List.filter_map(fields, ~f=((l, t)) =>
              int_type(t) ? None : Some(out(st, recs, t, at(l)) ++ ", ")
            );
          let copy =
            "({"
            ++ String.concat(
                 ~sep=", ",
                 List.map(fields, ~f=((l, t)) =>
                   q(l) ++ ": " ++ out(st, recs, t, at(l))
                 ),
               )
            ++ "})";
          "$id("
          ++ y
          ++ ", "
          ++ v
          ++ " => "
          ++ v
          ++ " === null || typeof "
          ++ v
          ++ " !== \"object\" || Array.isArray("
          ++ v
          ++ ") ? fail() : ("
          ++ (
            List.is_empty(ints) ? "true" : String.concat(~sep=" && ", ints)
          )
          ++ ") ? ("
          ++ String.concat(others)
          ++ v
          ++ ") : "
          ++ copy
          ++ ")";
        } else {
          through(st, recs, t, "$mo", y, v =>
            "{ if ("
            ++ v
            ++ " === null || typeof "
            ++ v
            ++ " !== \"object\" || Array.isArray("
            ++ v
            ++ ")) fail(); return {"
            ++ String.concat(
                 ~sep=", ",
                 List.map(fields, ~f=((l, t)) =>
                   q(l)
                   ++ ": "
                   ++ out(
                        st,
                        recs,
                        t,
                        v ++ "[" ++ q(HazelJit.label_key(l)) ++ "]",
                      )
                 ),
               )
            ++ "}; }"
          );
        }
      | None =>
        through(
          st,
          recs,
          t,
          "$mo",
          y,
          v => {
            let vals =
              List.mapi(ts, ~f=(i, t) =>
                out(st, recs, t, v ++ "[" ++ string_of_int(i) ++ "]")
              );
            "Array.isArray("
            ++ v
            ++ ") && "
            ++ v
            ++ ".length === "
            ++ n
            ++ " ? ["
            ++ String.concat(~sep=", ", vals)
            ++ "] : fail()";
          },
        )
      };
    | Sum(vs) =>
      through(
        st,
        recs,
        t,
        "$mo",
        y,
        v => {
          let arms =
            List.map(variants(vs), ~f=((c, t)) =>
              "case "
              ++ q(c)
              ++ ": return "
              ++ (
                switch (t) {
                | None => "{tag: " ++ q(c) ++ "}"
                | Some(t) =>
                  "{tag: "
                  ++ q(c)
                  ++ ", value: "
                  ++ out(st, recs, t, v ++ ".$v")
                  ++ "}"
                }
              )
              ++ "; "
            );
          "{ if ("
          ++ v
          ++ " === null || typeof "
          ++ v
          ++ " !== \"object\" || typeof "
          ++ v
          ++ ".$c !== \"string\") fail(); switch ("
          ++ v
          ++ ".$c) { "
          ++ String.concat(arms)
          ++ "default: fail(); } }";
        },
      )
    | Rec(tp, body) =>
      switch (tp.term) {
      | Var(name) =>
        let name = TyVar.written(name);
        let key =
          "out rec " ++ name ++ " " ++ string_of_int(List.length(recs));
        named(st, key, y, v => out(st, [(name, key), ...recs], body, v));
      | _ => raise(No)
      }
    | Var(name) =>
      let name = TyVar.written(name);
      switch (List.Assoc.find(recs, ~equal=String.equal, name)) {
      | Some(key) => named(st, key, y, _ => raise(No))
      | None =>
        switch (Stdlib.Hashtbl.find_opt(st.ts.aliases, name)) {
        | Some(t) =>
          named(st, "out alias " ++ name, y, v => out(st, recs, t, v))
        /* (^ticket(915)) a typed array as itself */
        | None =>
          switch (typed_array(name)) {
          | Some(cls) => "$TA(" ++ y ++ ", " ++ cls ++ ")"
          | None => raise(No)
          }
        }
      };
    /* (^ticket(915), trial/915-cells-types) an action, done: its answer converted by T, or as it is for Act(?) */
    | Named("Act", [a]) =>
      switch (Typ.term_of(a)) {
      | Unknown(_) => "$ACT(" ++ y ++ ")"
      | _ => out(st, recs, a, "$ACT(" ++ y ++ ")")
      }
    /* (trial/915-cells-fields) an object, as itself */
    | Named("Obj", _) => "$OBJ(" ++ y ++ ")"
    | _ => raise(No)
    };
  let helpers = {|
  const FAIL = {}; const fail = () => { throw FAIL; };
  const $I = v => Number.isSafeInteger(v) ? v : fail();
  const $N = v => Number.isSafeInteger(v) && v >= 0 ? v : fail();
  const $S = v => typeof v === "number" && (v | 0) === v ? v : fail();
  const $F = v => typeof v === "number" ? v : fail();
  const $B = v => typeof v === "boolean" ? v : fail();
  const $T = v => typeof v === "string" ? v : fail();
  const $oI = v => typeof v === "number" ? v : typeof v === "bigint" ? Number(v) : fail();
  const $Uin = v => v == null || (Array.isArray(v) && v.length === 0) ? [] : fail();
  const $Uout = v => Array.isArray(v) && v.length === 0 ? null : fail();
  /* (^ticket(915)) a page's typed array crosses as itself; an action coming out is done, its answer given as it is */
  const $TA = (v, C) => v instanceof C ? v : fail();
  const $ACT = v => typeof v === "function" ? v() : fail();
  /* (trial/915-cells-fields) a page's object, Obj(T), crosses as itself. (^ticket(985), 2026-12-05) an array too: a page's array
     declared Obj(T) (read and written through Reflect) was refused, so every call answering one ran again by the interpreter, and an
     empty one came out of it as null (Gnome world's level runs: their targets, once all were taken) */
  /* (^ticket(932), 2026-12-05) and null or undefined as itself: a page that hands null for "none" (Gnome world's draw/Canvas.hz
     drop(d, null)) was sent the old way, which read its other arguments deeply; code that reads a field of it throws, and goes
     the old way as before */
  const $OBJ = v => v === null || v === undefined || (typeof v === "object" && !ArrayBuffer.isView(v)) ? v : fail();
  /* (^ticket(681), from Gnome world's port, ^report(64) #fresh) the elements the lists crossing have held so far, so that the
     memo below links a page's object only for a conversion big enough to be worth it: a page that makes its data fresh each
     call (a game's step) paid more to link small lists than to convert them (a bunny's step: 1.8 us to cross, 0.23 us of it
     for an empty list), and never passed them again */
  let $work = 0;
  const MEMO_MIN = 16;
  /* (^ticket(909)) A page's array goes in as a segment {$a, $i} of an array, never as cells: of the page's own array when
     every element crosses as itself (a number, a string, a boolean, a record of plain values: checked, not copied), so
     nothing is made but the segment; else of one array of the converted elements. A list comes out as an array: a
     segment from 0 whose elements cross as themselves is its own array, given as it is (the rule for a page: neither
     side changes it); cells, or cells ending in a segment, are read into a new one. Only a conversion that copied counts
     toward the memo below, so a page that makes its arrays fresh each call does not pay to link them. */
  const $Lin = (v, f) => { if (!Array.isArray(v)) fail(); const n = v.length; if (n === 0) return null;
    let a = null; for (let i = 0; i < n; i++) { const x = v[i], y = f(x); if (a !== null) a.push(y); else if (y !== x) { a = v.slice(0, i); a.push(y); } }
    if (a !== null) $work += n; const arr = a === null ? v : a; return { $h: arr[0], $n: undefined, $a: arr, $i: 0 }; };
  const $Lout = (v, f) => { if (v === null) return [];
    if (typeof v !== "object") fail();
    if (v.$a !== undefined && v.$i === 0) { const s = v.$a, n = s.length; let a = null;
      for (let i = 0; i < n; i++) { const x = s[i], y = f(x); if (a !== null) a.push(y); else if (y !== x) { a = s.slice(0, i); a.push(y); } }
      if (a !== null) $work += n; return a === null ? s : a; }
    const a = []; for (let p = v; p !== null;) { if (typeof p !== "object") fail();
      if (p.$a !== undefined) { for (let i = p.$i; i < p.$a.length; i++) a.push(f(p.$a[i])); break; }
      if (!("$h" in p)) fail(); a.push(f(p.$h)); p = p.$n; }
    $work += a.length; return a; };
  /* (^ticket(795), ^report(63) #runs) a type's memo as links on the objects themselves, not two WeakMaps: on the games'
     own runs the WeakMaps' lookups and inserts, and the collector's work for them, were most of the jit's crossing
     (Mahjong solitaire's run: 15.4 ms through the jit with WeakMaps, 6.1 ms with links, 6.4 ms ahead of time). A page's
     object gets a hidden link, not enumerable, so {...x} and Object.assign do not copy it into a copy the page then
     changes; an object that cannot take one (frozen) gets a WeakMap entry; a compiled value, which no page sees, a plain
     property. (The registry is the page's, shared by every compiled function and every copy of the library on it.) */
  const $L = Symbol.for("hazel-jit.labels");
  const $id = (x, f) => f(x);   // (^ticket(847): a record of plain values, checked and passed as it is)
  /* (^ticket(847), decision 4) under Hazel.development(true), what crosses is frozen all the way down; an object frozen
     already (and what it holds) is left, and so is a typed array, which cannot be frozen */
  const $freeze = x => { if (x !== null && typeof x === "object" && !Object.isFrozen(x) && !ArrayBuffer.isView(x)) { Object.freeze(x); for (const k of Object.keys(x)) $freeze(x[k]); } return x; };
  const REG = globalThis.$hazelJitMemo || (globalThis.$hazelJitMemo = new Map());
  const $wm = k => { let m = REG.get(k); if (!m) REG.set(k, m = { s: Symbol("hazel-jit.converted"), f: null }); else if (!m.s) { m.s = Symbol("hazel-jit.converted"); m.f = null; } return m; };
  const $plink = (m, a, b) => { if (Object.isExtensible(a)) Object.defineProperty(a, m.s, { value: b }); else (m.f || (m.f = new WeakMap())).set(a, b); };
  const $pseen = (m, a) => { const c = a[m.s]; return c !== undefined ? c : m.f ? m.f.get(a) : undefined; };
  /* (^ticket(681)) The link on the page's object (defineProperty, about 0.19 us on an object it has not seen) only when the
     conversion held MEMO_MIN list elements or more: a smaller one is converted again if the page passes it again, which costs
     less. The link on the compiled value (a plain property on an object just made, a few ns) always, so a value handed back is
     still the page's own object (Matthew, 2026-11-23: "converted-closed") */
  const $mi = (m, x, build) => { if (x === null || typeof x !== "object") return build(x); const c = $pseen(m, x); if (c !== undefined) return c;
    const w = $work, r = build(x); if ($work - w >= MEMO_MIN) $plink(m, x, r); if (r !== null && typeof r === "object") r[m.s] = x; return r; };
  const $mo = (m, y, build) => { if (y === null || typeof y !== "object") return build(y); const p = y[m.s]; if (p !== undefined) return p;
    const w = $work, r = build(y); y[m.s] = r; if ($work - w >= MEMO_MIN && r !== null && typeof r === "object") $plink(m, r, y); return r; };
|};
  /* the factory: given the compiled function and the old way (slow), the function a page calls; None when the types
     give nothing to go by */
  let source =
      (ts: HazelJitValue.types, param: option(Typ.t), result: option(Typ.t))
      : option(string) =>
    switch (param, result) {
    | (Some(param), Some(result)) =>
      let st = {
        ts,
        defs: [],
        named: [],
        n: 0,
        keys: [],
      };
      switch (
        {
          let one = inn(st, [], param, "args[0]");
          let many =
            /* (^ticket(847)) the parameter seen through parentheses and aliases, as the arrow is: a declared
               (Int, [Int]) -> Int has Parens around its domain, and f(1, xs) went the old way on every call */
            switch (
              Option.map(HazelJitValue.shape(ts, 0, param), ~f=Typ.term_of)
            ) {
            | Some(Prod(ts))
                when List.length(ts) > 1 && Option.is_none(labeled(ts)) =>
              "args.length === "
              ++ string_of_int(List.length(ts))
              ++ " ? ["
              ++ String.concat(
                   ~sep=", ",
                   List.mapi(ts, ~f=(i, t) =>
                     inn(st, [], t, "args[" ++ string_of_int(i) ++ "]")
                   ),
                 )
              ++ "] : fail()"
            | _ => "fail()"
            };
          let back = out(st, [], result, "r");
          (one, many, back);
        }
      ) {
      | exception No => None
      | (one, many, back) =>
        Some(
          "(function (f, slow) { \"use strict\";"
          ++ helpers
          ++ "\n  const K = ["
          ++ String.concat(
               ~sep=", ",
               List.map(List.rev(st.keys), ~f=k => "$wm(" ++ q(k) ++ ")"),
             )
          ++ "];\n"
          ++ String.concat(~sep="\n", List.rev(st.defs))
          ++ "\n  const IN = args => args.length === 0 ? [] : args.length === 1 ? "
          ++ one
          ++ " : "
          ++ many
          ++ ";"
          ++ "\n  const OUT = r => "
          ++ back
          ++ ";"
          ++ "\n  return function (...args) { let a, r, o; const dev = globalThis.$hazelJitDevelopment === true; if (dev) $freeze(args);"
          ++ "\n    try { a = IN(args); } catch (e) { if (e === FAIL) return slow(...args); throw e; }"
          ++ "\n    try { r = f(a); } catch (e) { return slow(...args); }"
          ++ "\n    try { o = OUT(r); } catch (e) { if (e === FAIL) return slow(...args); throw e; } return dev ? $freeze(o) : o; }; })",
        )
      };
    | _ => None
    };
};

/* A compiled value as this library's JS value. interp: the interpreter's value of the same program, for a function's
   fallback (jit_function) */
let rec of_jit =
        (
          ~interp: option(Lazy.t(Exp.t))=?,
          ts: HazelJitValue.types,
          ty: option(Typ.t),
          v: Js.Unsafe.any,
        )
        : Js.Unsafe.any =>
  if (String.equal(HazelJitValue.typeof(v), "function")
      && HazelJitValue.has(v, "$k")) {
    jit_function(~ty?, ~interp?, ts, v);
  } else if (HazelJitValue.is_array(v) && holds_function(v)) {
    jit_tuple(ts, ty, v);
  } else if (String.equal(HazelJitValue.typeof(v), "object")
             && !HazelJitValue.is_null(v)
             && HazelJitValue.is_record(ty, v)
             && record_holds_function(v)) {
    /* (^ticket(847), idea A) a record holding a function (a program's tail, a module): each field by its own type, so
       its functions are compiled ones with their converters, as jit_tuple makes them from an array */
    jit_record(
      ts,
      ty,
      v,
    );
  } else if (PageArrays.is_typed(v)) {
    /* (^ticket(915)) a typed array as itself, as the converters give one ($TA) */
    v;
  } else if (Option.is_some(
               Option.bind(ty, ~f=obj_type(~aliases=program_aliases^)),
             )) {
    /* (trial/915-cells-fields) an object as itself, as the converters give one ($OBJ) */
    v;
  } else {
    to_js(HazelJitValue.of_js(ts, ty, v));
  }
and holds_function = (v: Js.Unsafe.any): bool => {
  let n = Js.Unsafe.get(v, "length");
  List.exists(List.init(n, ~f=i => i), ~f=i =>
    String.equal(HazelJitValue.typeof(Js.Unsafe.get(v, i)), "function")
  );
}
and record_holds_function = (v: Js.Unsafe.any): bool =>
  List.exists(js_keys(v), ~f=k =>
    String.equal(HazelJitValue.typeof(Js.Unsafe.get(v, k)), "function")
  )
and jit_record =
    (ts: HazelJitValue.types, ty: option(Typ.t), v: Js.Unsafe.any)
    : Js.Unsafe.any => {
  let typed: list((string, Typ.t)) =
    switch (
      Option.map(
        Option.bind(ty, ~f=HazelJitValue.shape(ts, 0)), ~f=(t: Typ.t) =>
        t.term
      )
    ) {
    | Some(Prod(tys)) =>
      List.filter_map(tys, ~f=(t: Typ.t) => Typ.match_tup_label(t))
    | _ => []
    };
  js_object(
    List.map(
      js_keys(v),
      ~f=k => {
        let l = HazelJit.label_of_key(k);
        (
          l,
          of_jit(
            ts,
            List.Assoc.find(typed, ~equal=String.equal, l),
            Js.Unsafe.get(v, k),
          ),
        );
      },
    ),
  );
}
/* a tuple holding a function: each component by its own type, the labels
   by the expected product type, or else by the array's keys (a key whose
   value is the very value at an index is that index's label) */
and jit_tuple =
    (ts: HazelJitValue.types, ty: option(Typ.t), v: Js.Unsafe.any)
    : Js.Unsafe.any => {
  let n: int = Js.Unsafe.get(v, "length");
  let at = i => Js.Unsafe.get(v, i);
  let fields: list((option(string), option(Typ.t))) =
    switch (
      Option.map(
        Option.bind(ty, ~f=HazelJitValue.shape(ts, 0)), ~f=(t: Typ.t) =>
        t.term
      )
    ) {
    | Some(Prod(tys)) when List.length(tys) == n =>
      List.map(tys, ~f=(t: Typ.t) =>
        switch (Typ.match_tup_label(t)) {
        | Some((l, t)) => (Some(l), Some(t))
        | None => (None, Some(t))
        }
      )
    | _ =>
      let keys = List.filter(js_keys(v), ~f=k => !is_index(k));
      let used = ref([]);
      /* in index order, since each match uses its key up (Core's List.init
         calls f from the last index down) */
      List.map(List.range(0, n), ~f=i =>
        switch (
          List.find(keys, ~f=k =>
            !List.mem(used^, k, ~equal=String.equal)
            && Js.Unsafe.equals(Js.Unsafe.get(v, k), at(i))
          )
        ) {
        | Some(k) =>
          used := [k, ...used^];
          (Some(HazelJit.label_of_key(k)), None);
        | None => (None, None)
        }
      );
    };
  let values = List.mapi(fields, ~f=(i, (_, t)) => of_jit(ts, t, at(i)));
  List.for_all(fields, ~f=((l, _)) => Option.is_some(l))
    ? js_object(
        List.map2_exn(fields, values, ~f=((l, _), v) =>
          (Option.value(l, ~default=""), v)
        ),
      )
    : js_array(values);
}
/* a function the compiled code made, as a JS function that runs it. interp, when this is the program's own value: the
   interpreter's value of the program, which a call the compiled code cannot finish is applied to, so the answer is
   run's exactly. (A function rebuilt from the compiled one loses the ascription the interpreter keeps on a function
   bound by an annotated let, `let area : Shape -> Float = ...`, and with it the Asc that applying it puts on its
   argument, which a stuck answer shows.) */
and jit_function =
    (
      ~ty: option(Typ.t)=?,
      ~interp: option(Lazy.t(Exp.t))=?,
      ts: HazelJitValue.types,
      f: Js.Unsafe.any,
    )
    : Js.Unsafe.any => {
  let k: int =
    int_of_float(
      Js.float_of_number(Js.Unsafe.coerce(Js.Unsafe.get(f, "$k"))),
    );
  let term =
    Option.map(Stdlib.Hashtbl.find_opt(ts.HazelJitValue.funs, k), ~f=fst);
  /* (^report(54)) the types it is read at, an arrow (seen through aliases), else its own term's: dev's elaborated Fun
     keeps only its parameter's type, and a recursive function's declared type is its binding's, not its term's */
  let declared =
    switch (
      Option.bind(ty, ~f=HazelJitValue.shape(ts, 0))
      |> Option.map(~f=(t: Typ.t) => Typ.term_of(t))
    ) {
    | Some(Arrow(a, b)) => Some((a, b))
    | _ => None
    };
  let param =
    switch (declared) {
    | Some((a, _)) => Some(a)
    | None => Option.bind(term, ~f=param_type)
    };
  let result =
    switch (declared) {
    | Some((_, b)) => Some(b)
    | None => Option.bind(term, ~f=result_type)
    };
  /* the old way: through Hazel's values, and to the interpreter if the compiled code stops. (^ticket(915)) A page's
     typed arrays the call takes are held by handles for the interpreter (PageArrays), while compiled code is given the
     page's own; an action the call answers (a declared result Act) is run, compiled code's as $ACT runs it, the
     interpreter's by run_act (answer_of) */
  let aliases = program_aliases^;
  let act = Option.exists(result, ~f=is_act(~aliases));
  let slow =
    Js.Unsafe.callback_with_arguments(args =>
      PageArrays.call(() => {
        let arg = arg_of_js(~aliases, param, args);
        let interpreted = (g: Exp.t) =>
          answer_of(
            ~aliases,
            ~result,
            evaluate(Exp.fresh(Ap(Operators.Forward, g, arg))),
          );
        switch (
          {
            let r = Js.Unsafe.fun_call(f, [|PageArrays.to_compiled(arg)|]);
            act
              ? of_jit(
                  ts,
                  None,
                  String.equal(HazelJitValue.typeof(r), "function")
                    ? Js.Unsafe.fun_call(r, [||])
                    : failwith("hazel-jit: an action that is not one"),
                )
              : of_jit(ts, result, r);
          }
        ) {
        | v => v
        | exception _ when Option.is_some(interp) =>
          interpreted(Lazy.force(Option.value_exn(interp)))
        | exception stopped =>
          switch (HazelJitValue.of_js(ts, None, f)) {
          | g => interpreted(g)
          | exception not_made =>
            failwith(
              "hazel-jit: the compiled call stopped ("
              ++ HazelJitValue.message(stopped)
              ++ "), and the interpreter could not be given its function ("
              ++ HazelJitValue.message(not_made)
              ++ ")",
            )
          }
        };
      })
    );
  /* (^report(54)) the converters by type, where the types say enough; the old way for any call they cannot take */
  switch (Direct.source(ts, param, result)) {
  | Some(src) =>
    Js.Unsafe.fun_call(
      Js.Unsafe.eval_string(src),
      [|f, Js.Unsafe.inject(slow)|],
    )
  | None => Js.Unsafe.inject(slow)
  };
};

let compiled_fields =
    (c: result(HazelJit.compiled, string)): list((string, Js.Unsafe.any)) =>
  switch (c) {
  | Ok(c) => [
      ("compiled", Js.Unsafe.inject(Js.bool(true))),
      ("js", js_string(c.HazelJit.src)),
      ("runtime", js_string(HazelJit.Runtime.source)),
    ]
  | Error(why) => [
      ("compiled", Js.Unsafe.inject(Js.bool(false))),
      ("reason", js_string(why)),
    ]
  };

/* the value of a program compiled, or the interpreter's with why not */
let jit_value =
    (
      ~ty: option(Typ.t)=?,
      ~aliases: list((string, Typ.t)),
      elab: Exp.t,
      c: result(HazelJit.compiled, string),
    )
    : list((string, Js.Unsafe.any)) => {
  /* the interpreter's value of the program, made once, when first needed */
  program_aliases := aliases;
  let interp = lazy(evaluate(elab));
  let interpreted = why => [
    ("compiled", Js.Unsafe.inject(Js.bool(false))),
    ("reason", js_string(why)),
    ("value", to_js(~ty?, Lazy.force(interp))),
  ];
  switch (c) {
  | Error(why) => interpreted(why)
  | Ok(c) =>
    switch (
      of_jit(
        ~interp,
        HazelJitValue.types_of(c),
        ty,
        HazelJitValue.instantiate(c.HazelJit.src),
      )
    ) {
    | value => [
        ("compiled", Js.Unsafe.inject(Js.bool(true))),
        ("value", value),
      ]
    | exception e => interpreted(HazelJitValue.message(e))
    }
  };
};

let ms_field = (t0: float): (string, Js.Unsafe.any) => (
  "ms",
  Js.Unsafe.inject(Js.number_of_float(now() -. t0)),
);

let not_parsed = (~value: bool, t0: float): Js.Unsafe.any =>
  js_object(
    [
      ("errors", errors_js(["the program does not parse"])),
      ("compiled", Js.Unsafe.inject(Js.bool(false))),
      ("reason", js_string("the program does not parse")),
    ]
    @ (value ? [("value", Js.Unsafe.inject(Js.undefined))] : [])
    @ [ms_field(t0)],
  );

let compile = (text: string): Js.Unsafe.any => {
  let t0 = now();
  switch (term_of(text)) {
  | None => not_parsed(~value=false, t0)
  | Some(term) =>
    let (errs, elab) = analyze_term(term);
    js_object(
      [("errors", errors_js(errs))]
      @ compiled_fields(compile_elab(elab))
      @ [ms_field(t0)],
    );
  };
};

let jit = (text: string): Js.Unsafe.any => {
  let t0 = now();
  switch (term_of(text)) {
  | None => not_parsed(~value=true, t0)
  | Some(term) =>
    let (map, elab) = Statics.mk(CoreSettings.on, ctx(), term);
    js_object(
      [("errors", errors_js(ErrorPrint.all(map)))]
      @ jit_value(
          ~ty=?program_type(map, term),
          ~aliases=collect_aliases(term),
          elab,
          compile_elab(elab),
        )
      @ [ms_field(t0)],
    );
  };
};

let compile_program = (spec: Js.Unsafe.any): Js.Unsafe.any => {
  let t0 = now();
  let a = analyze_program_spec(program_spec_of_js(spec));
  let c = compile_elab(a.elab);
  js_object(program_fields(a, ~ms=now() -. t0) @ compiled_fields(c));
};

let jit_program = (spec: Js.Unsafe.any): Js.Unsafe.any => {
  let t0 = now();
  let a = analyze_program_spec(program_spec_of_js(spec));
  let fields =
    jit_value(~ty=?a.ty, ~aliases=a.aliases, a.elab, compile_elab(a.elab));
  js_object(program_fields(a, ~ms=now() -. t0) @ fields);
};

/* (^ticket(890)) Hazel.jitProgramSaved(spec): jitProgram's answer, and with it, as saved, the program as text a page can keep
   and run on its next load without Hazel's statics, which are nearly all of a build (Gnome world's rules: 6.4 s to build
   cold in Node, 7 ms to run again from the text): hazel-jit's JavaScript and its runtime (compileProgram's js and runtime),
   and for each field of the program's value that is a function, the source of the converters jitProgram wraps round it,
   a factory (f, slow) => the function a page calls. A page makes the value again as
     const R = eval("(" + saved.runtime + ")"), v = new Function("$R", saved.js)(R);
     value[k] = (0, eval)(saved.wrap[k])(v[k], slow)
   where slow(...args) is the call the old way, which needs the whole build (the page builds then, if it is ever called:
   when the converters meet a value they cannot take, or the compiled code stops). wrap leaves out a field that is not a
   function or whose types do not say enough for converters; saved is left out when the program did not compile. */
let saved_wrappers =
    (ty: option(Typ.t), c: HazelJit.compiled)
    : list((string, Js.Unsafe.any)) => {
  let ts = HazelJitValue.types_of(c);
  switch (
    Option.bind(ty, ~f=HazelJitValue.shape(ts, 0))
    |> Option.map(~f=(t: Typ.t) => Typ.term_of(t))
  ) {
  | Some(Prod(fields)) =>
    List.filter_map(fields, ~f=(t: Typ.t) =>
      switch (Typ.term_of(t)) {
      | TupLabel(l, ft) =>
        switch (
          Typ.term_of(l),
          Option.map(HazelJitValue.shape(ts, 0, ft), ~f=(t: Typ.t) =>
            Typ.term_of(t)
          ),
        ) {
        | (Label(name), Some(Arrow(p, r))) =>
          Option.map(Direct.source(ts, Some(p), Some(r)), ~f=src =>
            (name, js_string(src))
          )
        | _ => None
        }
      | _ => None
      }
    )
  | _ => []
  };
};

let jit_program_saved = (spec: Js.Unsafe.any): Js.Unsafe.any => {
  let t0 = now();
  let a = analyze_program_spec(program_spec_of_js(spec));
  let c = compile_elab(a.elab);
  let fields = jit_value(~ty=?a.ty, ~aliases=a.aliases, a.elab, c);
  let saved =
    switch (c) {
    | Ok(cc) => [
        (
          "saved",
          js_object([
            ("js", js_string(cc.HazelJit.src)),
            ("runtime", js_string(HazelJit.Runtime.source)),
            ("wrap", js_object(saved_wrappers(a.ty, cc))),
          ]),
        ),
      ]
    | Error(_) => []
    };
  js_object(program_fields(a, ~ms=now() -. t0) @ fields @ saved);
};
