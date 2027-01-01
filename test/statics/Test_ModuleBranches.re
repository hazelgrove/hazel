/* The laws of what the branches of an `if` or a `case` hide (the page, §6, branches),
   for programs drawn at random. What a program says of its hidden types is which uses of
   its values it accepts: each reader at each value, and each value as a number. */
open Language;
module Gen = QCheck.Gen;
let fmt = Printf.sprintf;

/* Modules of one signature. [Inside] a branch are X, Y and W, a new one in each: X and Y
   themselves, the submodule W.P, and what the function G from outside makes of X or Y. */
type thing =
  | Outside(string)
  | Inside(string)
  | Submodule(string)
  | Made_from(string);
/* What an entry of all branches is of the thing that it is of. */
type kind =
  | Module
  | Value
  | Reader
  | Listed;
type part =
  | Of(thing)
  | Hole
  /* Of a list only. */
  | Empty;
type branch =
  | Parts(list(part))
  /* What the function gives for another number. */
  | Again;
/* How the branches come to their uses. */
type form =
  | Tuple
  | Members
  | Function;
type program = {
  form,
  kinds: list(kind),
  branches: list(branch),
};
/* How branches are put together, which are here by their numbers. */
type grouping =
  | Case(list(grouping))
  | If(grouping, grouping)
  | Branch(int);

let signature = "type S = { type T; let x : T; let read : T -> Int } in ";
let definition = name => {
  let of_numbers = "{ type T = Int; let x = 1; let read(n) = n + 1 }";
  let of_booleans = "{ type T = Bool; let x = true; let read(b) = if b then 1 else 2 }";
  let (signature, body) =
    switch (name) {
    | "A"
    | "X" => ("S", of_numbers)
    | "W" => ("{ module P : S }", "{ module P = " ++ of_booleans ++ " }")
    | "G" => ("S -> S", "fun m -> " ++ of_booleans)
    | _ => ("S", of_booleans)
    };
  fmt("module %s : %s = %s in ", name, signature, body);
};
let name =
  fun
  | Outside(x)
  | Inside(x) => x
  | Submodule(x) => x ++ ".P"
  | Made_from(x) => "G(" ++ x ++ ")";
let entry = i => fmt("e%d", i);
let module_entry = i => fmt("M%d", i);

let part_text = (kind, part) =>
  switch (part, kind) {
  | (Hole, _) => "?"
  | (Empty, _) => "[]"
  | (Of(thing), Module) => name(thing)
  | (Of(thing), Value) => name(thing) ++ ".x"
  | (Of(thing), Reader) => name(thing) ++ ".read"
  | (Of(thing), Listed) => "[" ++ name(thing) ++ ".x]"
  };
let hidden_in = branch =>
  switch (branch) {
  | Again => []
  | Parts(parts) =>
    List.filter_map(
      parts,
      ~f=
        fun
        | Of(Inside(x) | Submodule(x) | Made_from(x)) => Some(x)
        | Of(Outside(_))
        | Hole
        | Empty => None,
    )
    |> List.dedup_and_sort(~compare=String.compare)
  };
let branch_text = (~moved_out, { form, kinds, _ }, branch) =>
  switch (branch) {
  | Again => "f(i - 1)"
  | Parts(parts) =>
    let texts = List.map2_exn(kinds, parts, ~f=part_text);
    let body =
      switch (form) {
      | Tuple => "(" ++ String.concat(~sep=", ", texts) ++ ")"
      | Members
      | Function =>
        let member = (i, (kind, text)) =>
          switch (kind) {
          | Module => fmt("module %s = %s", module_entry(i), text)
          | Value
          | Reader
          | Listed => fmt("let %s = %s", entry(i), text)
          };
        "{ "
        ++ String.concat(
             ~sep="; ",
             List.mapi(List.zip_exn(kinds, texts), ~f=member),
           )
        ++ " }";
      };
    let hidden =
      List.filter(hidden_in(branch), ~f=x =>
        !List.mem(moved_out, x, ~equal=String.equal)
      );
    "(" ++ String.concat(List.map(hidden, ~f=definition)) ++ body ++ ")";
  };
/* Branch n runs where i is n. */
let rec first_of =
  fun
  | Branch(n) => n
  | If(one, _) => first_of(one)
  | Case(all) => first_of(List.hd_exn(all));
let rec numbers =
  fun
  | Branch(n) => [n]
  | If(one, other) => numbers(one) @ numbers(other)
  | Case(all) => List.concat_map(all, ~f=numbers);
let rec grouped = (text, grouping) =>
  switch (grouping) {
  | Branch(n) => text(n)
  | If(one, other) =>
    let is_one =
      String.concat(
        ~sep=" || ",
        List.map(numbers(one), ~f=fmt("i == %d")),
      );
    fmt(
      "(if %s then %s else %s)",
      is_one,
      grouped(text, one),
      grouped(text, other),
    );
  | Case(all) =>
    let last = List.length(all) - 1;
    let rule = (i, one) =>
      fmt(
        "| %s => %s ",
        i == last ? "_" : Int.to_string(first_of(one)),
        grouped(text, one),
      );
    "case i " ++ String.concat(List.mapi(all, ~f=rule)) ++ "end";
  };

let outside_of = ({ branches, _ }) =>
  List.concat_map(
    branches,
    ~f=
      fun
      | Again => []
      | Parts(parts) =>
        List.filter_map(
          parts,
          ~f=
            fun
            | Of(Outside(x)) => Some(x)
            | Of(Made_from(_)) => Some("G")
            | Of(Inside(_) | Submodule(_))
            | Hole
            | Empty => None,
        ),
  )
  |> List.dedup_and_sort(~compare=String.compare);

/* The entries of all branches, as they are written after them. */
let entries_of = (~run, { form, kinds, _ }) =>
  List.mapi(
    kinds,
    ~f=(i, kind) => {
      let name =
        switch (kind) {
        | Module => module_entry(i)
        | Value
        | Reader
        | Listed => entry(i)
        };
      let e =
        switch (form) {
        | Tuple => name
        | Members => "r." ++ name
        | Function => fmt("f(%d).%s", run, name)
        };
      (kind, e);
    },
  );

/* [run]: which branch runs. [moved_out]: what the first branch does not hide. */
let before_uses = (~moved_out=[], ~run=0, program, grouping) => {
  let branches =
    grouped(
      n =>
        branch_text(
          ~moved_out=n == 0 ? moved_out : [],
          program,
          List.nth_exn(program.branches, n),
        ),
      grouping,
    );
  signature
  ++ String.concat(
       List.map(outside_of(program) @ moved_out, ~f=definition),
     )
  ++ (
    switch (program.form) {
    | Tuple =>
      let names = List.map(entries_of(~run, program), ~f=snd);
      fmt(
        "let i = %d in let (%s) = %s in ",
        run,
        String.concat(~sep=", ", names),
        branches,
      );
    | Members => fmt("let i = %d in let r = %s in ", run, branches)
    | Function => fmt("let f = fun (i : Int) -> %s in ", branches)
    }
  );
};
/* What [use] makes of the value of an entry. A reader has none. */
let of_value = ((kind, e), ~use) =>
  switch (kind) {
  | Module => Some(use(e ++ ".x"))
  | Value => Some(use(e))
  | Listed => Some(fmt("case %s | [v] => %s | _ => 0 end", e, use("v")))
  | Reader => None
  };
let as_number = v => v ++ " + 1";
let uses = (~run=0, program) => {
  let entries = entries_of(~run, program);
  let readers =
    List.filter_map(entries, ~f=((kind, e)) =>
      switch (kind) {
      | Module => Some(v => e ++ ".read(" ++ v ++ ")")
      | Reader => Some(v => e ++ "(" ++ v ++ ")")
      | Value
      | Listed => None
      }
    );
  List.concat_map(entries, ~f=entry =>
    List.filter_map([as_number, ...readers], ~f=use => of_value(entry, ~use))
  );
};
/* The uses stand in one tuple, so that one look at the program says which of them have
   an error in them. By an error that is in none of them, none is accepted. */
let rec entries = (e: Exp.t) =>
  switch (Exp.term_of(e)) {
  | Let(_, _, rest)
  | ModuleExp(_, _, rest)
  | TyAlias(_, _, rest) => entries(rest)
  | Parens(e) => entries(e)
  | Tuple(es) => List.map(es, ~f=TupleEntry.value)
  | _ => Alcotest.fail("no tuple of uses")
  };
let accepted = (~moved_out=?, ~run=?, program, grouping) => {
  let uses = uses(~run?, program);
  let whole =
    Test_ModuleDesign.read(
      before_uses(~moved_out?, ~run?, program, grouping)
      ++ "("
      ++ String.concat(~sep=", ", uses)
      ++ ")",
    );
  let places = List.map(entries(whole), ~f=Exp.rep_id);
  let errors =
    Id.Map.fold(
      Test_Statics_Prelude.statics(whole),
      ~init=[],
      ~f=(~key as _, ~data as info, errors) =>
      Info.is_error(info)
        ? [[Info.id_of(info), ...Info.ancestors_of(info)], ...errors]
        : errors
    );
  let is_in = (error, place) => List.mem(error, place, ~equal=Id.equal);
  List.for_all(errors, ~f=error => List.exists(places, ~f=is_in(error)))
    ? List.zip_exn(uses, places)
      |> List.filter_map(~f=((use, place)) =>
           List.exists(errors, ~f=is_in(_, place)) ? None : Some(use)
         )
    : [];
};

let all_in_a_case = ({ branches, _ }) =>
  Case(List.mapi(branches, ~f=(n, _) => Branch(n)));

/* THE PROPERTIES */

let parts_of =
  fun
  | Again => []
  | Parts(parts) => parts;
/* What the branches have at each entry. */
let parts_by_entry = ({ kinds, branches, _ }) =>
  List.mapi(kinds, ~f=(i, _) =>
    List.filter_map(branches, ~f=branch => List.nth(parts_of(branch), i))
  );
let is_a_hole =
  fun
  | Hole => true
  | Of(_)
  | Empty => false;
let is_outside =
  fun
  | Of(Outside(_)) => true
  | Of(Inside(_) | Submodule(_) | Made_from(_))
  | Hole
  | Empty => false;
/* Of these: a module outside, one that the branch hides itself, a submodule of one and
   what a function makes of one. */
let is_of_two_forms = parts =>
  List.filter_map(
    parts,
    ~f=
      fun
      | Of(Outside(_)) => Some(0)
      | Of(Inside(_)) => Some(1)
      | Of(Submodule(_)) => Some(2)
      | Of(Made_from(_)) => Some(3)
      | Hole
      | Empty => None,
  )
  |> List.dedup_and_sort(~compare=Int.compare)
  |> List.length > 1;

/* KNOWN FAULT #4082, left out of the properties below. A hole at one entry decides whether
   modules of two forms at another are one. With B and G outside, and the branches
   { M0 = G(X), e1 = G(X).read } and { M0 = B, e1 = ? }, e1(M0.x) is accepted with X in the
   first branch and refused with X outside. */
let has_a_hole_and_two_forms = program => {
  let entries = parts_by_entry(program);
  List.exists(entries, ~f=List.exists(~f=is_a_hole))
  && List.exists(entries, ~f=is_of_two_forms);
};

/* KNOWN FAULT #4057, left out of two properties below. An empty list stands for a list of
   any hidden type, so it decides as a hole does whether modules of two forms are one, and
   whether the two things that another branch puts together are. */
let has_an_empty_list_and_two_things = program => {
  let has_an_empty_list =
    List.exists(program.branches, ~f=branch =>
      List.exists(
        parts_of(branch),
        ~f=
          fun
          | Empty => true
          | Of(_)
          | Hole => false,
      )
    );
  let is_of_two_things = branch =>
    List.filter_map(
      parts_of(branch),
      ~f=
        fun
        | Of(thing) => Some(name(thing))
        | Hole
        | Empty => None,
    )
    |> List.dedup_and_sort(~compare=String.compare)
    |> List.length > 1;
  has_an_empty_list
  && (
    List.exists(program.branches, ~f=is_of_two_things)
    || List.exists(parts_by_entry(program), ~f=is_of_two_forms)
  );
};

/* What is accepted of the one is accepted of the other. */
let no_more = (one, other) =>
  List.for_all(one, ~f=List.mem(other, _, ~equal=String.equal));
let the_same = (one, other) => no_more(one, other) && no_more(other, one);

/* A module that only the first branch hides can as well be bound before the branches. */
let moving_out = program => {
  let grouping = all_in_a_case(program);
  let (first, others) = (
    List.hd_exn(program.branches),
    List.tl_exn(program.branches),
  );
  let inside = accepted(program, grouping);
  let outside = accepted(~moved_out=hidden_in(first), program, grouping);
  let as_outside =
    fun
    | Of(Inside(x)) => Of(Outside(x))
    | part => part;
  let moved = {
    ...program,
    branches: [Parts(List.map(parts_of(first), ~f=as_outside)), ...others],
  };
  let others_hide =
    List.exists(others, ~f=b => !List.is_empty(hidden_in(b)));
  let others_have_a_hole =
    List.exists(others, ~f=b => List.exists(parts_of(b), ~f=is_a_hole));
  has_a_hole_and_two_forms(moved)
  || (
    switch (others_hide, others_have_a_hole) {
    | (false, false) => the_same(inside, outside)
    /* Outside it is one module or, by the hole, another. */
    | (false, true) => no_more(inside, outside)
    /* Inside the others can have modules that are joined with it. */
    | (true, false) => no_more(outside, inside)
    | (true, true) => true
    }
  );
};

/* Neither the order of the branches nor how they are nested says anything. */
let order_and_nesting = (program, grouping) =>
  the_same(
    accepted(program, all_in_a_case(program)),
    accepted(program, grouping),
  );

/* A hole adds no error. */
let holes = (program, with_holes) =>
  has_a_hole_and_two_forms(with_holes)
  || no_more(
       accepted(program, all_in_a_case(program)),
       accepted(with_holes, all_in_a_case(with_holes)),
     );

/* A hidden type is never shown: what no branch leaves open is not taken as a number,
   whatever they have beside it. */
let abstraction = program => {
  let is_open = i =>
    List.exists(
      program.branches,
      ~f=
        fun
        | Again => false
        | Parts(parts) =>
          switch (List.nth_exn(parts, i)) {
          | Hole
          | Empty => true
          | Of(_) => false
          },
    );
  let numbers =
    List.filteri(entries_of(~run=0, program), ~f=(i, _) => !is_open(i))
    |> List.filter_map(~f=of_value(~use=as_number));
  !
    List.exists(
      accepted(program, all_in_a_case(program)),
      ~f=List.mem(numbers, _, ~equal=String.equal),
    );
};

/* What is accepted runs to a number, whichever branch runs, if nothing is open. A call
   of the function that is being defined is: it is not known which module it has. What it
   should be is an open question for the inference of type holes (#3804), so no program of
   here has one. */
let runs = program => {
  let grouping = all_in_a_case(program);
  let is_a_number = value => Option.is_some(Stdlib.int_of_string_opt(value));
  List.for_alli(program.branches, ~f=(run, _) =>
    switch (accepted(~run, program, grouping)) {
    | [] => true
    | uses =>
      let sum = String.concat(~sep=" + ", List.map(uses, ~f=fmt("(%s)")));
      switch (
        Test_HiddenTypesDesign.given(
          before_uses(~run, program, grouping) ++ sum,
        )
      ) {
      | Gives({ value, _ }) => is_a_number(value)
      | Errors(_) => false
      };
    }
  );
};

/* THE PROGRAMS */

let gen_thing =
  Gen.oneof_weighted([
    (4, Gen.return(Inside("X"))),
    (2, Gen.return(Inside("Y"))),
    (2, Gen.return(Outside("A"))),
    (1, Gen.return(Outside("B"))),
    (2, Gen.return(Submodule("W"))),
    (1, Gen.return(Made_from("X"))),
    (1, Gen.return(Made_from("Y"))),
  ]);
let gen_hidden_itself =
  Gen.oneof_weighted([
    (2, Gen.return(Inside("X"))),
    (1, Gen.return(Inside("Y"))),
  ]);
let gen_kinds =
  Gen.oneof_list([
    [Module, Value],
    [Module, Listed],
    [Reader, Value],
    [Reader, Listed],
    [Module, Module, Value],
    [Module, Reader, Listed],
    [Module, Value, Value],
  ]);
/* [with_holes]: whether a branch can have holes. Few programs would have a use that is
   accepted if each entry were drawn alone: that takes entries of one thing in each branch,
   and in all branches one that is hidden there itself. An outside module, a submodule or
   what a function makes beside it is another. So most programs have only the modules X
   and Y in their branches, and most branches only one thing. */
let gen_program =
    (~forms=[Tuple, Members, Function], ~count, ~with_holes, ~again=true, ()) => {
  open Gen;
  let* form = oneof_list(forms);
  let* kinds = gen_kinds;
  let* n = count;
  let* gen_thing =
    oneof_weighted([
      (2, return(gen_hidden_itself)),
      (1, return(gen_thing)),
    ]);
  let gen_part = (~is_mixed, first, kind) => {
    let of_a_thing =
      map(
        thing => Of(thing),
        is_mixed
          ? oneof_weighted([(1, return(first)), (1, gen_thing)])
          : return(first),
      );
    oneof_weighted(
      [(5, of_a_thing)]
      @ (with_holes ? [(1, return(Hole))] : [])
      @ (
        switch (kind) {
        | Listed => [(2, return(Empty))]
        | Module
        | Value
        | Reader => []
        }
      ),
    );
  };
  let gen_branch = {
    let* first = gen_thing;
    let* is_mixed =
      oneof_weighted([(4, return(false)), (1, return(true))]);
    map(
      parts => Parts(parts),
      flatten_list(List.map(kinds, ~f=gen_part(~is_mixed, first))),
    );
  };
  /* A function can end with a call of itself. */
  let+ branches = flatten_list(List.init(n, ~f=_ => gen_branch))
  and+ ends_again = again ? bool : return(false);
  let branches =
    switch (form) {
    | Function when ends_again => List.tl_exn(branches) @ [Again]
    | Function
    | Tuple
    | Members => branches
    };
  {
    form,
    kinds,
    branches,
  };
};
let gen_grouping =
  Gen.(
    map2(
      (order, nested) =>
        switch (order) {
        | [a, b, c] =>
          let (a, b, c) = (Branch(a), Branch(b), Branch(c));
          nested ? If(a, If(b, c)) : If(If(a, b), c);
        | _ => Alcotest.fail("three branches")
        },
      shuffle_list([0, 1, 2]),
      bool,
    )
  );
/* A hole beside a thing that no branch hides is that one or another, in the group that
   has both: so the groups matter. What a call of the function gives is such a thing. And
   beside it a hidden module can be one with a submodule of another, or with what is made
   of one, which it is not in a group without the call. */
let depends_on_groups = program =>
  has_a_hole_and_two_forms(program)
  || has_an_empty_list_and_two_things(program)
  || List.exists(
       parts_by_entry(program),
       ~f=parts => {
         let has_a_call = List.length(parts) < List.length(program.branches);
         let has_a_hole = List.exists(parts, ~f=is_a_hole);
         has_a_hole
         && (has_a_call || List.exists(parts, ~f=is_outside))
         || has_a_call
         && is_of_two_forms(parts);
       },
     );
let gen_with_holes = program => {
  open Gen;
  let part = part =>
    map(
      is_kept => is_kept ? part : Hole,
      oneof_weighted([(2, return(true)), (1, return(false))]),
    );
  let branch =
    fun
    | Again => return(Again)
    | Parts(parts) =>
      map(parts => Parts(parts), flatten_list(List.map(parts, ~f=part)));
  map(
    branches =>
      (
        program,
        {
          ...program,
          branches,
        },
      ),
    flatten_list(List.map(program.branches, ~f=branch)),
  );
};

let print = (~grouping=?, program) =>
  before_uses(
    program,
    Option.value(grouping, ~default=all_in_a_case(program)),
  )
  ++ "…";
let law = (~quick, ~count, name, property, ~print, gen) => {
  let some =
    QuickAndSlow.aim(~minimum=count / 5, "with a use that is accepted");
  let not_all =
    QuickAndSlow.aim(~minimum=count / 5, "with a use that is refused");
  QuickAndSlow.law(
    ~quick,
    ~count,
    ~parts=4,
    ~aims=[some, not_all],
    name,
    QCheck.make(~print=((_, it)) => print(it), gen),
    ((program, it)) => {
      let of_all = List.length(uses(program));
      let of_these = List.length(accepted(program, all_in_a_case(program)));
      if (of_these > 0) {
        QuickAndSlow.reach(some);
      };
      if (of_these < of_all) {
        QuickAndSlow.reach(not_all);
      };
      property(it);
    },
  );
};
/* EXAMPLES beside `[]`, of which no element has the type that another branch hides: the
   laws draw it as an entry only, and under no other name. */
type said =
  /* It should have an error where the name X ends, which the type of X goes out of. It has
     none, and gets to this value: of most of them one that is stuck, a number read as a
     boolean. */
  | Known_fault_4057(string)
  /* It has no error, and gets to this value. */
  | Gives(string)
  /* It has no error. With the hole nobody knows what it gives. */
  | Accepted;
let beside_an_empty_list = {
  let x = definition("X");
  let y = definition("Y");
  let f = (~name="f", one, other) =>
    fmt(
      "let %s = fun (i : Int) -> if i == 0 then %s else %s in ",
      name,
      one,
      other,
    );
  let hiding_x = body => "(" ++ x ++ body ++ ")";
  let read_by_y = "case f(1) | [v] => Y.read(v) | _ => 0 end";
  let member_by_y = "case f(1).l | [v] => Y.read(v) | _ => 0 end";
  /* The result cast distributes over the stuck conditional. Both
     literals already have type Int. The failed condition remains. */
  let stuck = "if 1:T then 1 else 2";
  let programs = [
    (
      "in a list",
      Known_fault_4057(stuck),
      f("[[]]", hiding_x("[[X.x]]"))
      ++ "case f(1) | [[v]] => Y.read(v) | _ => 0 end",
    ),
    (
      "in a tuple",
      Known_fault_4057(stuck),
      f("(0, [])", hiding_x("(0, [X.x])"))
      ++ "case f(1) | (_, [v]) => Y.read(v) | _ => 0 end",
    ),
    (
      "at a label",
      Known_fault_4057(stuck),
      f("(n=0, l=[])", hiding_x("(n=0, l=[X.x])")) ++ member_by_y,
    ),
    (
      "as a member",
      Known_fault_4057(stuck),
      f("{ let l = [] }", hiding_x("{ let l = [X.x] }")) ++ member_by_y,
    ),
    (
      "in the last branch",
      Known_fault_4057("0"),
      f(hiding_x("[X.x]"), "[]") ++ read_by_y,
    ),
    (
      "in two branches of three",
      Known_fault_4057(stuck),
      fmt(
        "let f = fun (i : Int) -> case i | 0 => [] | 1 => %s | _ => [] end in ",
        hiding_x("[X.x]"),
      )
      ++ read_by_y,
    ),
    (
      "in an inner if",
      Known_fault_4057(stuck),
      f("[]", "(if i == 2 then [] else " ++ hiding_x("[X.x]") ++ ")")
      ++ read_by_y,
    ),
    (
      "beside a cons",
      Known_fault_4057(stuck),
      f("[]", hiding_x("X.x :: []")) ++ read_by_y,
    ),
    (
      "by a name",
      Known_fault_4057(stuck),
      "let e = [] in " ++ f("e", hiding_x("[X.x]")) ++ read_by_y,
    ),
    (
      "in two functions",
      Known_fault_4057("2"),
      f("[]", hiding_x("[X.x]"))
      ++ f(~name="g", "[]", hiding_x("[X.read]"))
      ++ "case (f(1), g(1)) | ([v], [r]) => r(v) | _ => 0 end",
    ),
    (
      "beside a module of another type",
      Known_fault_4057(stuck),
      "let f = fun (i : Int) -> case i | 0 => { module M = Y; let l = [] } | 1 => "
      ++ hiding_x("{ module M = X; let l = [X.x] }")
      ++ " | _ => "
      ++ hiding_x("{ module M = Y; let l = [X.x] }")
      ++ " end in case f(2).l | [v] => f(2).M.read(v) | _ => 0 end",
    ),
    (
      "beside a hole in a list",
      Accepted,
      f("[?]", hiding_x("[X.x]")) ++ read_by_y,
    ),
    ("beside a hole", Accepted, f("?", hiding_x("[X.x]")) ++ read_by_y),
    (
      "beside a module with its value",
      Gives("2"),
      f("[]", hiding_x("[{ module M = X; let v = X.x }]"))
      ++ "case f(1) | [p] => p.M.read(p.v) | _ => 0 end",
    ),
    (
      "beside numbers",
      Gives("2"),
      f("[]", "[1]") ++ "case f(1) | [v] => v + 1 | _ => 0 end",
    ),
    (
      "in a recursive function",
      Gives("[3, 2, 1]"),
      "let up = fun (i : Int) -> if i < 1 then [] else i :: up(i - 1) in up(3)",
    ),
    (
      "in a map",
      Gives("[2, 3]"),
      "let map = fun (f : Int -> Int, l : [Int]) -> case l | [] => [] | x :: r => f(x) :: map(f, r) end in map(fun x -> x + 1, [1, 2])",
    ),
    (
      "beside a type from outside",
      Gives("1"),
      f("[]", "Y.x :: []")
      ++ f(~name="g", "f(1)", "[]")
      ++ "case g(0) | [v] => Y.read(v) | _ => 0 end",
    ),
    (
      "in lists of a type from outside",
      Gives("1"),
      f("[[]]", "[[Y.x], []]")
      ++ "case f(1) | [[v], _] => Y.read(v) | _ => 0 end",
    ),
    ("in both branches", Gives("0"), f("[]", "[]") ++ read_by_y),
    (
      "where X is in scope",
      Gives("2"),
      x
      ++ "let l = if false then [] else [X.x] in case l | [v] => X.read(v) | _ => 0 end",
    ),
    (
      "as an argument of a module function",
      Gives("1"),
      "type E = { type T; let l : T } in module F(l : [Int]) : E = { type T = [Int]; let l = l } in let e = [] in let t : F(e).T = F(e).l in 1",
    ),
  ];
  let agrees = (said, answer: Test_ModuleDesign.outcome) =>
    switch (said, answer) {
    | (Known_fault_4057(value) | Gives(value), Runs(given)) =>
      String.equal(value, given)
    | (Accepted, Runs(_)) => true
    | (Known_fault_4057(_) | Gives(_) | Accepted, _) => false
    };
  List.map(programs, ~f=((name, said, program)) =>
    Alcotest.test_case(
      (
        switch (said) {
        | Known_fault_4057(_) => "Known fault #4057: "
        | Gives(_)
        | Accepted => ""
        }
      )
      ++ "an empty list "
      ++ name,
      `Quick,
      () => {
        let answer =
          Test_Statics_Prelude.parse_exp(signature ++ y ++ program)
          |> Test_ModuleDesign.outcome_of(~around_a_hole=false);
        if (!agrees(said, answer)) {
          Alcotest.fail(
            String.concat(
              ~sep="\n",
              [program, ...Test_ModuleDesign.show_outcome(answer)],
            ),
          );
        };
      },
    )
  );
};
let two_or_three = Gen.int_range(2, 3);
let tests = (
  "Statics.ModuleBranches",
  beside_an_empty_list
  @ law(
      ~quick=6,
      ~count=400,
      "a module that one branch hides can be bound before them",
      moving_out,
      ~print,
      Gen.map(
        program => (program, program),
        Gen.oneof([
          gen_program(
            ~forms=[Tuple, Members],
            ~count=two_or_three,
            ~with_holes=false,
            (),
          ),
          gen_program(
            ~forms=[Tuple, Members],
            ~count=two_or_three,
            ~with_holes=true,
            (),
          ),
        ]),
      ),
    )
  @ law(
      ~quick=6,
      ~count=400,
      "neither the order nor the nesting of branches says anything",
      ((program, grouping)) =>
        depends_on_groups(program) || order_and_nesting(program, grouping),
      ~print=((program, grouping)) => print(~grouping, program),
      Gen.map2(
        (program, grouping) => (program, (program, grouping)),
        gen_program(~count=Gen.return(3), ~with_holes=true, ()),
        gen_grouping,
      ),
    )
  @ law(
      ~quick=6,
      ~count=400,
      "a hole in a branch adds no error",
      ((program, with_holes)) => holes(program, with_holes),
      ~print=((_, with_holes)) => print(with_holes),
      Gen.bind(
        gen_program(~count=two_or_three, ~with_holes=false, ()), program =>
        Gen.map(it => (program, it), gen_with_holes(program))
      ),
    )
  @ law(
      ~quick=8,
      ~count=400,
      "a hidden type is not shown",
      abstraction,
      ~print,
      Gen.map(
        program => (program, program),
        gen_program(~count=two_or_three, ~with_holes=true, ()),
      ),
    )
  @ law(
      ~quick=4,
      ~count=200,
      "what is accepted runs, whichever branch runs",
      program => has_an_empty_list_and_two_things(program) || runs(program),
      ~print,
      Gen.map(
        program => (program, program),
        gen_program(~count=two_or_three, ~with_holes=false, ~again=false, ()),
      ),
    ),
);
