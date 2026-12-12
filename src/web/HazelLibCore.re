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

let analyze_term = (term: Exp.t): (list(string), Exp.t) => {
  let (map, elab) = Statics.mk(CoreSettings.on, ctx(), term);
  (ErrorPrint.all(map), elab);
};

/* Unfinished (^ticket(547)): a function handed to JS stays a closure over
   its environment, so a value it holds is held by reference. Finished, the
   environment would be written into its body, and every call would
   evaluate each captured value again, part by part (^report(29)). */
let evaluate = (e: Exp.t): Exp.t =>
  Evaluator.evaluate_unfinished(~env=Builtins.env_init, e);

/* Whether a term is a function, under any closures and parentheses: the
   one place the library says what reaches JS as a function (to_js). Every
   form is listed, so a new one has to say whether it is. */
let rec is_function = (e: Exp.t): bool =>
  switch (e.term) {
  | Fun(_)
  | FixF(_)
  | BuiltinFun(_) => true
  | Parens(e)
  | Closure(_, e) => is_function(e)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | DynamicErrorHole(_)
  | Deferral(_)
  | Undefined
  | Atom(_)
  | DrvQuote(_)
  | ListLit(_)
  | Constructor(_)
  | TypFun(_)
  | Tuple(_)
  | Label(_)
  | ExplicitNonlabel
  | TupLabel(_)
  | Dot(_)
  | LivelitName(_)
  | Var(_)
  | Let(_)
  | Theorem(_)
  | ProofObject(_)
  | Forall(_)
  | TyAlias(_)
  | Use(_)
  | Ap(_)
  | TypAp(_)
  | DeferredAp(_)
  | If(_)
  | Seq(_)
  | Test(_)
  | HintedTest(_)
  | Filter(_)
  | Projector(_)
  | Cons(_)
  | ListConcat(_)
  | UnOp(_)
  | BinOp(_)
  | Match(_)
  | TupleExtension(_)
  | Asc(_)
  | Module(_)
  | ModuleExp(_) => false
  };

/* The name a JS call's argument is bound to (function_of): not one a
   program can write, so it shadows nothing. */
let js_arg = "%js_arg";

/* A function applied to an argument, as a call from JS applies it
   (function_of), with the evaluator's state (its step_count is what a test
   reads). The argument is bound in the environment and the function applied
   to its name, not written into the application: an environment's binding
   is taken as the value it is, where an argument written inline is stepped
   back into that value node by node, a cost that grows with the argument
   (^report(25)'s floor). Unfinished, as evaluate: a function the call
   returns holds what it captured by reference (^ticket(547)). */
let apply_arg = (f: Exp.t, arg: Exp.t): (Exp.t, EvaluatorState.t) => {
  let env = Environment.extend(Builtins.env_init, (js_arg, arg));
  Evaluator.evaluate_unfinished_with_state(
    ~env,
    Exp.fresh(Ap(Operators.Forward, f, Exp.fresh(Var(js_arg)))),
  );
};

/* A handle (^ticket(551)): a JS object standing for a Hazel value,
   made by Hazel.value (handle_of). Given to a call, the value it
   carries is bound as it is, with no conversion: a world that changes
   rarely is converted once, not at every call, and is the same object at
   every call, so what Hazel remembers about it by identity (#2681's
   has_type) holds across calls. */
let handles: Js.Unsafe.any = Js.Unsafe.js_expr("new WeakMap()");

/* What makes an object a handle is its membership in this private
   WeakMap, which maps it to the value it carries: the handle itself has
   no properties, so JSON.stringify and spreading show nothing of the Hazel
   term, and nothing a user can copy makes another object a handle. An
   object a user wrote with a __hazelValue key of its own is not one, and
   is converted as the object it is. */
let is_handle = (j: Js.Unsafe.any): bool =>
  Js.to_bool(Js.Unsafe.meth_call(handles, "has", [|j|]));

let handle_value = (j: Js.Unsafe.any): Exp.t =>
  Js.Unsafe.meth_call(handles, "get", [|j|]);

let apply = (f: Exp.t, arg: Exp.t): Exp.t => fst(apply_arg(f, arg));

let js_string = (s: string): Js.Unsafe.any =>
  Js.Unsafe.inject(Js.string(s));

let js_array = (xs: list(Js.Unsafe.any)): Js.Unsafe.any =>
  Js.Unsafe.inject(Js.array(Array.of_list(xs)));

let js_object = (fields: list((string, Js.Unsafe.any))): Js.Unsafe.any =>
  Js.Unsafe.inject(Js.Unsafe.obj(Array.of_list(fields)));

let number_of_bigint = (b: Bigint.t): Js.Unsafe.any =>
  Js.Unsafe.inject(
    Js.number_of_float(float_of_string(Bigint.to_string(b))),
  );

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
    | (None, Some(t)) => arrow_domain(t)
    | (None, None) => None
    }
  | Closure(_, e)
  | Parens(e) => param_type(e)
  /* (let f : A -> B = fun x -> ...: the type is the binding's, not the
     parameter's) */
  | FixF(p, e, _) =>
    switch (param_type(e)) {
    | Some(t) => Some(t)
    | None => Option.bind(pat_type(p), arrow_domain)
    }
  | _ => None
  }
and arrow_domain = (t: Typ.t): option(Typ.t) =>
  switch (Typ.term_of(t)) {
  | Parens(t) => arrow_domain(t)
  | Arrow(a, _) => Some(a)
  | _ => None
  };

/* A Hazel value as a JS value: a function as a JS function (is_function
   decides), anything else by its form. */
let rec to_js = (v: Exp.t): Js.Unsafe.any =>
  is_function(v) ? function_of(v) : to_js_data(v)
and to_js_data = (v: Exp.t): Js.Unsafe.any =>
  switch (v.term) {
  | Atom(Int(b))
  | Atom(Nat(b)) => number_of_bigint(b)
  | Atom(SInt(i)) => Js.Unsafe.inject(Js.number_of_float(float_of_int(i)))
  | Atom(Float(f)) => Js.Unsafe.inject(Js.number_of_float(f))
  | Atom(Bool(b)) => Js.Unsafe.inject(Js.bool(b))
  | Atom(String(s)) => js_string(s)
  | ListLit(xs) => js_array(List.map(to_js, xs))
  | Tuple([]) => Js.Unsafe.inject(Js.null)
  | Tuple(xs) =>
    let labeled =
      List.filter_map(
        (x: Exp.t) =>
          switch (x.term) {
          | TupLabel({term: Label(l), _}, v) => Some((l, to_js(v)))
          | _ => None
          },
        xs,
      );
    List.length(labeled) == List.length(xs)
      ? js_object(labeled) : js_array(List.map(to_js, xs));
  /* a labeled tuple of one field */
  | TupLabel({term: Label(l), _}, x) => js_object([(l, to_js(x))])
  | Constructor(name, _) => js_object([("tag", js_string(name))])
  | Ap(_, {term: Constructor(name, _), _}, arg) =>
    js_object([("tag", js_string(name)), ("value", to_js(arg))])
  | Parens(e) => to_js(e)
  /* A closure over anything but a function (a form the evaluator could not
     finish, under its environment) reads as evaluate's finish would give
     it: the environment written in. */
  | Closure(env, e) => to_js(Evaluator.finish(~env, e))
  /* Anything else (a hole, a stuck form, an error) as its term, finished as
     evaluate would: what it holds written in, its ids fresh and its source
     whitespace gone, so the text does not depend on the run. */
  | _ =>
    js_object([
      (
        "hazel",
        js_string(DHExp.show(Evaluator.finish(~env=Builtins.env_init, v))),
      ),
    ])
  }
/* A Hazel function as a JS function: its arguments, one or a tuple of
   several, go to Hazel, and its result comes back as a JS value. */
and function_of = (f: Exp.t): Js.Unsafe.any => {
  /* (^ticket(736)) its arguments read by the type it declares, if any:
     one argument by the whole type, several by the tuple's components */
  let param = param_type(f);
  Js.Unsafe.inject(
    Js.Unsafe.callback_with_arguments(args => {
      let args = Array.to_list(Js.to_array(Js.Unsafe.coerce(args)));
      let arg =
        switch (args, param) {
        | ([], _) => Exp.fresh(Tuple([]))
        | ([a], Some(t)) => of_js_at(~recs=[], t, a)
        | ([a], None) => of_js(a)
        | (many, Some(t)) =>
          switch (prod_components(t)) {
          | Some(ts) when List.length(ts) == List.length(many) =>
            Exp.fresh(
              Tuple(
                List.map2((t, x) => of_js_at(~recs=[], t, x), ts, many),
              ),
            )
          | _ => Exp.fresh(Tuple(List.map(of_js, many)))
          }
        | (many, None) => Exp.fresh(Tuple(List.map(of_js, many)))
        };
      to_js(apply(f, arg));
    }),
  );
}
/* a product type's components, under its parentheses */
and prod_components = (t: Typ.t): option(list(Typ.t)) =>
  switch (Typ.term_of(t)) {
  | Parens(t) => prod_components(t)
  | Prod(ts) => Some(ts)
  | _ => None
  }
/* A JS value as a Hazel value. */
and of_js = (j: Js.Unsafe.any): Exp.t => {
  let kind = Js.to_string(Js.typeof(Js.Unsafe.coerce(j)));
  switch (kind) {
  | "number" =>
    let f: float = Js.float_of_number(Js.Unsafe.coerce(j));
    Float.is_integer(f) && Float.abs(f) < 1e15
      ? Exp.fresh(Atom(Int(Bigint.of_int(int_of_float(f)))))
      : Exp.fresh(Atom(Float(f)));
  | "boolean" => Exp.fresh(Atom(Bool(Js.to_bool(Js.Unsafe.coerce(j)))))
  | "string" => Exp.fresh(Atom(String(Js.to_string(Js.Unsafe.coerce(j)))))
  | "undefined" => Exp.fresh(Tuple([]))
  | "object" when Js.Unsafe.equals(j, Js.null) => Exp.fresh(Tuple([]))
  | "object" when is_handle(j) => handle_value(j)
  /* No Hazel value stands for a JS function, symbol or bigint: like
     undefined, they are () */
  | "function"
  | "symbol"
  | "bigint" => Exp.fresh(Tuple([]))
  | _
      when
        Js.to_bool(
          Js.Unsafe.fun_call(Js.Unsafe.js_expr("Array.isArray"), [|j|]),
        ) =>
    Exp.fresh(
      ListLit(
        Array.to_list(Js.to_array(Js.Unsafe.coerce(j))) |> List.map(of_js),
      ),
    )
  | _ =>
    let tag = Js.Unsafe.get(j, "tag");
    if (Js.to_string(Js.typeof(Js.Unsafe.coerce(tag))) == "string") {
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
      js_kind(value) == "undefined"
        ? constructor_of(name, None)
        : constructor_of(name, Some(of_js(value)));
    } else {
      let keys =
        Array.to_list(Js.to_array(Js.object_keys(Js.Unsafe.coerce(j))))
        |> List.map(Js.to_string);
      Exp.fresh(
        Tuple(
          List.map(
            k =>
              Exp.fresh(
                TupLabel(Exp.fresh(Label(k)), of_js(Js.Unsafe.get(j, k))),
              ),
            keys,
          ),
        ),
      );
    };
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
  let whole = () => kind == "number" && Float.is_integer(number());
  switch (Typ.term_of(ty)) {
  | Parens(t) => at(t, j)
  | Rec(tp, t) =>
    switch (tp.term) {
    | Var(name) => of_js_at(~recs=[(name, ty), ...recs], t, j)
    | _ => at(t, j)
    }
  | Var(name) when List.mem_assoc(name, recs) =>
    at(List.assoc(name, recs), j)
  | Atom(Float) when kind == "number" => Exp.fresh(Atom(Float(number())))
  | Atom(Int) when whole() =>
    Exp.fresh(
      Atom(Int(Bigint.of_string(Printf.sprintf("%.0f", number())))),
    )
  | Atom(Nat) when whole() && number() >= 0. =>
    Exp.fresh(
      Atom(Nat(Bigint.of_string(Printf.sprintf("%.0f", number())))),
    )
  | Atom(SInt) when whole() =>
    Exp.fresh(Atom(SInt(int_of_float(number()))))
  | List(t) when js_is_array(j) =>
    Exp.fresh(ListLit(List.map(x => at(t, x), js_elements(j))))
  | Prod(ts)
      when js_is_array(j) && List.length(js_elements(j)) == List.length(ts) =>
    Exp.fresh(Tuple(List.map2(at, ts, js_elements(j))))
  | Prod(ts) when kind == "object" && !Js.Unsafe.equals(j, Js.null) =>
    /* a labeled tuple, every field there: in the type's order */
    let fields =
      List.map(
        (t: Typ.t) =>
          switch (Typ.term_of(t)) {
          | TupLabel(l, t) =>
            switch (Typ.term_of(l)) {
            | Label(name)
                when js_kind(Js.Unsafe.get(j, name)) != "undefined" =>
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
          },
        ts,
      );
    List.for_all(Option.is_some, fields)
      ? Exp.fresh(Tuple(List.filter_map(x => x, fields))) : of_js(j);
  | Sum(variants)
      when
        kind == "object"
        && !Js.Unsafe.equals(j, Js.null)
        && js_kind(Js.Unsafe.get(j, "tag")) == "string" =>
    let name = Js.to_string(Js.Unsafe.coerce(Js.Unsafe.get(j, "tag")));
    let value = Js.Unsafe.get(j, "value");
    let arg =
      List.find_map(
        v =>
          switch (v) {
          | ConstructorMap.Variant(c, _, Some(t)) when c == name => Some(t)
          | _ => None
          },
        variants,
      );
    switch (arg) {
    | Some(t) when js_kind(value) != "undefined" =>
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

/* Hazel.value(x): x as a Hazel value, converted once, in a handle a call
   can be given in x's place (^ticket(551)) */
let handle_of = (j: Js.Unsafe.any): Js.Unsafe.any => {
  let h = js_object([]);
  ignore(
    Js.Unsafe.meth_call(handles, "set", [|h, Js.Unsafe.inject(of_js(j))|]),
  );
  h;
};

let errors_js = (errs: list(string)): Js.Unsafe.any =>
  js_array(List.map(js_string, errs));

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
    let (errs, elab) = analyze_term(term);
    js_object([
      ("errors", errors_js(errs)),
      ("value", to_js(evaluate(elab))),
    ]);
  };

/* A program of named modules, from a page's spec */
type program_spec = {
  preamble: string,
  modules: list((string, string)),
  tail: string,
};

let js_is_object = (j: Js.Unsafe.any): bool =>
  Js.to_string(Js.typeof(Js.Unsafe.coerce(j))) == "object"
  && !Js.Unsafe.equals(j, Js.null);

/* j[key] when j is an object and that is a string, else default */
let js_field_string = (j: Js.Unsafe.any, key: string, ~default: string) =>
  if (js_is_object(j)) {
    let v = Js.Unsafe.get(j, key);
    Js.to_string(Js.typeof(Js.Unsafe.coerce(v))) == "string"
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
        |> List.map(m =>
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
    List.map(
      ((name, n)) =>
        (name, Js.Unsafe.inject(Js.number_of_float(float_of_int(n)))),
      counts,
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
  let none = List.for_all(((_, n)) => n == 0);
  let ok =
    errors == []
    && program_holes == 0
    && none(holes)
    && program_incomplete == 0
    && none(incomplete);
  [
    ("ok", Js.Unsafe.inject(Js.bool(ok))),
    (
      "errors",
      js_array(
        List.map(
          (e: ModuleProgram.error) =>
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
            ]),
          errors,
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
  let value = to_js(evaluate(a.elab));
  js_object(program_fields(a, ~ms=now() -. t0) @ [("value", value)]);
};
