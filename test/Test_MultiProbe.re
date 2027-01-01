/**
 * This file contains tests to validate the MultiProbe module's probe placement logic.
 *
 * Tests are written in concrete syntax with trailing comments indicating expected probe results:
 *
 * Example:
 * let a = 1 + 2 in # 1 + 2 #
 * let (x, y) = 1 in # 1 #
 * a # no probe #
 *
 * The test harness extracts comments and compares them to actual probe placements.
 */
open Alcotest;
open Haz3lcore;
open Language;

/* Comment parsing utilities */

/* Extract trailing comments from each line of code */
let extract_line_comments = (code: string): (string, list(option(string))) => {
  let lines = String.split(code, ~on='\n');

  let process_line = (line: string): (string, option(string)) => {
    /* Find the position of "#" comment delimiters */
    switch (String.index(line, '#')) {
    | Some(first_hash) =>
      /* Look for the closing # after the first one */
      let after_first = first_hash + 1;
      switch (String.index_from(line, after_first, '#')) {
      | Some(second_hash) =>
        let clean_line =
          String.sub(line, ~pos=0, ~len=first_hash) |> String.strip;
        let comment_part =
          String.sub(line, ~pos=after_first, ~len=second_hash - after_first)
          |> String.strip;

        let expected =
          if (String.equal(comment_part, "no probe")) {
            None;
          } else {
            Some(comment_part);
          };
        (clean_line, expected);
      | None => (line, None)
      };
    | None => (line, None)
    };
  };

  let (clean_lines, comments) =
    lines |> List.map(~f=process_line) |> List.unzip;
  let clean_code = String.concat(~sep="\n", clean_lines);
  (clean_code, comments);
};

/* Normalize whitespace by collapsing linebreaks and multiple spaces into single spaces */
let normalize_whitespace = (s: string): string => {
  let s = Str.global_replace(Str.regexp("[\n\r\t]+"), " ", s);
  let s = Str.global_replace(Str.regexp(" +"), " ", s);
  String.strip(s);
};

/* Convert term ID to string representation using segment */
let term_id_to_string =
    (id: Id.t, _terms: TermMap.t, data: TermData.t): option(string) => {
  switch (TermData.segment(id, data)) {
  | Some(segment) =>
    Some(
      Base.segment_to_string(
        ~holes="",
        ~concave_holes="",
        ~refractor_seg_to_seg=(a, b) => (a, b),
        ~refractors=[],
        ~projector_to_segment=_ => [],
        segment,
      )
      |> normalize_whitespace,
    )
  | None => None
  };
};

/* Main testing function */
let test_probe_placement = (~name: string, ~code: string): test_case(_) => {
  test_case(
    name,
    `Quick,
    () => {
      /* Parse the test code to extract expected results */
      let (clean_code, expected_comments) = extract_line_comments(code);

      /* Filter out lines with no expected probe and extract expected strings */
      let expected_probes = expected_comments |> List.filter_opt;

      /* Parse the clean code into a zipper */
      let zipper =
        switch (Parser.to_zipper(~root=Exp, clean_code)) {
        | Some(z) => z
        | None => fail("Failed to parse code: " ++ clean_code)
        };

      /* Get the term for statics computation */
      let root_segment = Zipper.unselect_and_zip(zipper);
      let root_id =
        Segment.root_id(Segment.skel(root_segment), root_segment);

      /* Compute statics */
      let MakeTerm.{ term, _ } = MakeTerm.go(root_segment);
      let (info_map, _) =
        Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);

      /* Build the syntax cache with statics */
      let syntax =
        CachedSyntax.mk(
          ~show_implicit_quantifiers=true,
          zipper,
          ~info_map,
          ~dyn_map=Id.Map.empty,
        );

      /* Call MultiProbe to get probe term IDs using the sophisticated version.
         Use target_subterm_ids to narrow the anchor (e.g. Let/Module → def),
         matching the production pipeline in ProbePerform.add_multi. */
      let target_ids = ProbeTargets.target_subterm_ids(root_id, info_map);
      let probe_ids =
        List.concat_map(
          ~f=
            target_id =>
              switch (
                MultiProbe.ids_to_multiprobe(
                  target_id,
                  syntax.term_data,
                  syntax.terms,
                  syntax.measured,
                  info_map,
                )
              ) {
              | Some(ids) => List.filter_opt(ids)
              | None => fail("MultiProbe returned None")
              },
          target_ids,
        )
        |> List.fold_left(
             ~f=
               (acc, id) =>
                 List.mem(acc, id, ~equal=Poly.equal) ? acc : [id, ...acc],
             ~init=[],
           )
        |> List.rev;

      /* Sort probes by where each term ENDS (row, then col): a multi-probe
         "belongs to" the line its term ends on (that's where the value
         annotation renders). With a single anchor this is a no-op
         (ids_to_multiprobe already yields probes in end-row order), but
         multi-anchor cases — e.g. function-definition sugar, where the
         parameter pattern is anchored separately and sits above the body —
         must be compared in line order to match the per-line comments. */
      let probe_ids =
        List.stable_sort(
          ~compare=
            (a, b) =>
              switch (
                TermData.extreme_measures(
                  a,
                  syntax.term_data,
                  syntax.measured,
                ),
                TermData.extreme_measures(
                  b,
                  syntax.term_data,
                  syntax.measured,
                ),
              ) {
              | (Some((_, ea)), Some((_, eb))) =>
                switch (Int.compare(ea.row, eb.row)) {
                | 0 => Int.compare(ea.col, eb.col)
                | n => n
                }
              | _ => 0
              },
          probe_ids,
        );

      /* Convert probe IDs to string representations */
      let actual_probes =
        List.filter_map(
          ~f=term_id_to_string(_, syntax.terms, syntax.term_data),
          probe_ids,
        );

      /* Debug for failing tests */
      if (List.length(expected_probes) != List.length(actual_probes)) {
        print_endline(
          "Expected: "
          ++ String.concat(
               ~sep=", ",
               List.map(~f=s => "'" ++ s ++ "'", expected_probes),
             ),
        );
        print_endline(
          "Actual: "
          ++ String.concat(
               ~sep=", ",
               List.map(~f=s => "'" ++ s ++ "'", actual_probes),
             ),
        );
      };

      /* Compare expected vs actual */
      let expected_count = List.length(expected_probes);
      let actual_count = List.length(actual_probes);

      check(int, "Number of probes", expected_count, actual_count);

      /* Compare each probe string */
      List.iter2_exn(expected_probes, actual_probes, ~f=(expected, actual) => {
        check(string, "Probe content", expected, actual)
      });
    },
  );
};

/* Basic test cases */
let basic_tests = [
  test_probe_placement(~name="Probe atomic literal", ~code={|1 # 1 #|}),
  test_probe_placement(
    ~name="Probe largest rightmost term",
    ~code={|2 + 1 # 2 + 1 #|},
  ),
  test_probe_placement(
    ~name="Single-line function application",
    ~code={|get_fn(true) # get_fn(true) #|},
  ),
];

/* NESTED / MULTILINE */
let nested_multiline_tests = [
  test_probe_placement(
    ~name="Multi-line parens - don't redundatly probe parens",
    ~code=
      {|
let x = (    # x #
  1 + 1      # 1 + 1 #
) in
1 + 1        # no probe #|},
  ),
  test_probe_placement(
    ~name="Multi-line function application - probe ap not last arg",
    ~code=
      {|
let x = f(1 + 1,  # 1 + 1 #
  2) in           # f(1 + 1, 2) #
1 + 1             # no probe #|},
  ),
];

/* HOLE AVOIDANCE EXAMPLES - prefer non-holes when available */
let hole_avoidance_tests = [
  test_probe_placement(
    ~name="Avoid hole if there's an alternative",
    ~code=
      {|
let incomplete = ? in  # incomplete #
1 + 1                  # no probe #|},
  ),
  test_probe_placement(
    ~name="Probe hole if there's no alternative",
    ~code={|? # ? #|},
  ),
];

/* CONTAINER SPECIAL CASES - multi-line containers prefer elements */
let container_tests = [
  test_probe_placement(
    //TODO: consider probing parens instead of tuple
    ~name="Single-line tuple - normal behavior",
    ~code={|let pair = (a, b) in # a, b #
pair # no probe #|},
  ),
  test_probe_placement(
    ~name="Single-line list - normal behavior",
    ~code={|let list = [1, 2, 3 + 1] in # [1, 2, 3 + 1] #
list # no probe #|},
  ),
  /* Note: Multi-line containers probe the trailing elements on each line,
     but not the cotainer itself */
  test_probe_placement(
    ~name="Multi-line tuple - probe elements but not container",
    ~code=
      {|let triple = ( # triple #
  a, # a #
  b, # b #
  c # c #
) in
1 + 1 # no probe #|},
  ),
  test_probe_placement(
    ~name="Multi-line tuple - probe trailing elements on each line 1",
    ~code=
      {|let triple = ( # triple #
  a, # a #
  b, c + d # c + d #
) in
1 + 1 # no probe #|},
  ),
  test_probe_placement(
    ~name="Multi-line tuple - probe trailing elements on each line 2",
    ~code=
      {|let triple = ( # triple #
  a, b + c, # b + c #
  d # d #
) in
1 + 1 # no probe #|},
  ),
  test_probe_placement(
    ~name="Multi-line list - probe elements but not container",
    ~code=
      {|let items = [ # items #
  a, # a #
  b, # b #
  c # c #
] in
1 + 1 # no probe #|},
  ),
];

/* TUPLABEL SPECIAL CASES - probe RHS value, not the label */
let tuplabel_tests = [
  test_probe_placement(
    ~name="Infix minus - a real operator, not a pending -> prefix",
    ~code={|let x = 1 - 2 in # 1 - 2 #
x # no probe #|},
  ),
  test_probe_placement(
    ~name="Multi-line record - probe values not tuplabels",
    ~code=
      {|let x = ( # x #
  brush = "a", # "a" #
  palette = 1 + 2 # 1 + 2 #
) in
x # no probe #|},
  ),
  test_probe_placement(
    ~name="Multi-line record of one field - probe its value",
    ~code={|let x = ( # x #
  brush = "a" # "a" #
) in
x # no probe #|},
  ),
  test_probe_placement(
    ~name="Single-line record - probe values not tuplabels",
    ~code={|let x = (a = 1, b = 2) in # a = 1, b = 2 #
x # no probe #|},
  ),
];

/* LET EXPRESSION SPECIAL CASES - testing let body handling */
let let_expression_tests = [
  test_probe_placement(
    ~name="Only one term at rightmost position",
    ~code={|let (x, y) = 1 in # 1 #
1 + 1 # no probe #|},
  ),
  test_probe_placement(
    ~name="Multiple terms at rightmost - largest wins",
    ~code={|let (x, y) = 2 + 1 in # 2 + 1 #
1 + 1 # no probe #|},
  ),
  test_probe_placement(
    ~name="Let with hole body ending on same line - don't probe let or hole",
    ~code={|let x = 2 + 1 in ? # 2 + 1 #|},
  ),
  test_probe_placement(
    ~name="Let with hole body plus hole avoidance",
    ~code={|let x = ? in ? # x #|},
  ),
  test_probe_placement(
    /* Probing whole let vs body is semantically equivalent (same value).
     * Current implementation keeps it simpler by using default behavior. */
    ~name="Normal single line let (no hole body)",
    ~code={|let x = 2 + 1 in x # let x = 2 + 1 in x #|},
  ),
];

/* IF EXPRESSION SPECIAL CASES - multi-line if prefers trailing else */
let if_expression_tests = [
  test_probe_placement(
    ~name="Single-line if - default behavior",
    ~code=
      {|let result = if c then a else b in # if c then a else b #
1 + 1 # no probe #|},
  ),
  test_probe_placement(
    ~name="Multi-line if - probe branches",
    ~code=
      {|let result =  # no probe #
  if condition then   # condition #
  branch1             # branch1 #
  else branch2 in     # branch2 #
1 + 1                 # no probe #|},
  ),
  test_probe_placement(
    ~name="Nested if - probe branches",
    ~code=
      {|let complex =   # no probe #
  if outer_cond then    # outer_cond #
    if inner_cond then  # inner_cond #
    val1                # val1 #
    else val2           # val2 #
  else val3 in          # val3 #
1 + 1                   # no probe #|},
  ),
  test_probe_placement(
    ~name="Multi-line if with hole else - probe hole for branch frequency",
    ~code=
      {|let result =  # no probe #
  if condition then   # condition #
  branch1             # branch1 #
  else ? in           # ? #
1 + 1                 # no probe #|},
  ),
];

/* FUNCTION TYPE FILTERING - soft reject function values (probe if nothing better) */
let function_type_tests = [
  test_probe_placement(
    ~name=
      "Function literal - probe body, fallback to function-typed var if no alternative",
    ~code=
      {|
let adder =              # no probe #
  fun x -> x + 1 in      # x + 1 #
adder                    # no probe #|},
  ),
];

/* CASE EXPRESSION SPECIAL CASES - multi-tile forms (case + rules) */
let case_expression_tests = [
  test_probe_placement(
    ~name="Single-line case - probe scrutinee and case expression",
    ~code={|case 0      # 0 #
| _ => 1 end # case 0 | _ => 1 end #|},
  ),
  test_probe_placement(
    ~name="Multi-line case - end on own line",
    ~code=
      {|case 0      # 0 #
| _ => 1    # 1 #
end         # case 0 | _ => 1 end #|},
  ),
  test_probe_placement(
    ~name="Case with multiple branches",
    ~code=
      {|case x        # x #
| 0 => a      # a #
| _ => b      # b #
end           # case x | 0 => a | _ => b end #|},
  ),
];

/* INCOMPLETE BINDING FORM SPECIAL CASES - prefer trailing sibling over
 * the incomplete form, same rationale as complete if adjustment */
let incomplete_binding_tests = [
  test_probe_placement(
    ~name="Incomplete if (just if keyword) - probe hole not incomplete tile",
    ~code={|if ? # ? #|},
  ),
  test_probe_placement(
    ~name="Incomplete if-then (missing else) - probe hole not incomplete tile",
    ~code={|if cond  # cond #
then ?   # ? #|},
  ),
];

/* DELIMITER PREFIX SPECIAL CASES - never probe partial keywords like
 * `th` (prefix of `then`). These get InfixDelimiterPrefix molds when
 * in infix position between two operands. */
let delimiter_prefix_tests = [
  test_probe_placement(
    ~name=
      "Delimiter prefix after if condition - probe hole not partial keyword",
    ~code={|if cond  # cond #
th ?     # ? #|},
  ),
];

/* MODULE SPECIAL CASES - module body items.
 * Module definitions (ModLet, ModType, ModuleMod) are not expressions
 * and have no runtime value, so multi-probe skips them in favor of
 * their definition subexpressions. */
let module_tests = [
  test_case(
    "A probe on a binding stops at its definition or the test result",
    `Quick,
    () => {
      let check_target = code => {
        let e = AtOnce.exp(code);
        let (info, _) = StandaloneProgram.statics_and_elab(e);
        let (anchor, expected) =
          switch (e.term) {
          | Let(_, def, _)
          | ModuleExp(_, def, _) => (Exp.rep_id(e), def)
          | Module([
              { term: ModuleMod(_, def) | ModLet(_, def), _ } as item,
            ]) => (
              Mod.rep_id(item),
              def,
            )
          | Test(body)
          | HintedTest(body, _) => (Exp.rep_id(body), body)
          | _ => fail(code)
          };
        check(
          bool,
          code,
          true,
          ProbePerform.is_definition_form(anchor, info),
        );
        check(
          list(string),
          code,
          [Id.to_string(Exp.rep_id(expected))],
          List.map(
            ProbeTargets.target_subterm_ids(anchor, info),
            ~f=Id.to_string,
          ),
        );
      };
      List.iter(
        [
          "{ module M = let a = 1 in { let x = a } }",
          "{ let x = module M = { let x = 1 } in M.x }",
          "let r = module M = { let x = 1 } in M.x in r",
          "module M = let a = 1 in { let x = a } in M.x",
          "module M = module N = {} in N in M",
          "test module M = { let x = 1 } in M.x == 1 end",
          "test let x = 1 in x == 1 end",
        ],
        ~f=check_target,
      );
    },
  ),
  test_probe_placement(
    ~name="A module before a hole probes the value bound",
    ~code={|module M = { let x = 1 + 2 } in ? # { let x = 1 + 2 } #|},
  ),
  test_probe_placement(
    ~name="Single-line module - probe module expression",
    ~code={|let m = { let x = 1 } in # { let x = 1 } #
m.x # no probe #|},
  ),
  test_probe_placement(
    ~name="Multi-line module - probe definition expressions, not items",
    ~code=
      {|let m = { # m #
  let x = 1 + 2; # 1 + 2 #
  let y = 3 + 4 # 3 + 4 #
} in              # { let x = 1 + 2; let y = 3 + 4 } #
m.x + m.y # no probe #|},
  ),
  test_probe_placement(
    ~name="Module keyword - probe definition expression",
    ~code=
      {|module m = { # m #
  let x = 1 + 2 # 1 + 2 #
} in              # { let x = 1 + 2 } #
m.x # no probe #|},
  ),
  test_probe_placement(
    ~name="Module with type definition - probe definition expression",
    ~code=
      {|let m = { # m #
  type T = Int;
  let x : T = 42 # 42 #
} in              # { type T = Int; let x : T = 42 } #
m.x # no probe #|},
  ),
  test_probe_placement(
    ~name=
      "Module with bare expression - probe definitions and bare expression",
    ~code=
      {|let m = { # m #
  let x = 1; # 1 #
  1 + 3 # 1 + 3 #
} in              # { let x = 1; 1 + 3 } #
m.x # no probe #|},
  ),
];

/* Cmd+E on a definition header multi-probes the
 * definition's lines, the same expansion the placement tests above check.
 * Lists the probes placed (manual first, then multi) after the first toggle, and again after a second toggle (which removes them). */
let test_header_toggle =
    (
      ~name: string,
      ~code: string,
      ~probed: list(string),
      ~after_second: list(string),
    )
    : test_case(_) =>
  test_case(
    name,
    `Quick,
    () => {
      let zipper =
        switch (Parser.to_zipper(~root=Exp, code)) {
        | Some(z) => z
        | None => fail("Failed to parse code: " ++ code)
        };
      let root_segment = Zipper.unselect_and_zip(zipper);
      let root_id =
        Segment.root_id(Segment.skel(root_segment), root_segment);
      let MakeTerm.{ term, _ } = MakeTerm.go(root_segment);
      let (info_map, _) =
        Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
      let toggle = zipper => {
        let syntax =
          CachedSyntax.mk(
            ~show_implicit_quantifiers=true,
            zipper,
            ~info_map,
            ~dyn_map=Id.Map.empty,
          );
        let z = Test_Editing.perform(zipper, [Probe(ToggleManual)]);
        /* The editor regenerates ephemerals from the multi ids after every
         * action (ProbeFocus.editor_effects); mirror that here. */
        let z = ProbePerform.add_ids_from_multi_term(~syntax, ~info_map, z);
        let manual_ids = List.map(~f=fst, z.refractors.manuals);
        let multi_ids =
          Id.Map.keys(z.refractors.multis.ephemerals)
          |> ProbeTargets.sort_ids_lexically(~syntax);
        let actual =
          List.filter_map(
            ~f=term_id_to_string(_, syntax.terms, syntax.term_data),
            manual_ids @ multi_ids,
          );
        (z, actual);
      };
      let (z1, actual1) =
        Move.jump_to_id_indicated(zipper, root_id)
        |> Option.value_exn
        |> toggle;
      check(list(string), "probes after first toggle", probed, actual1);
      let (_, actual2) = toggle(z1);
      check(
        list(string),
        "probes after second toggle",
        after_second,
        actual2,
      );
    },
  );

let header_toggle_tests = [
  test_header_toggle(
    ~name="let header - multi-probes each line of the definition",
    ~code={|let m = {
  let x = 1 + 2;
  let y = 3 + 4
} in
m.x + m.y|},
    ~probed=["m", "{ let x = 1 + 2; let y = 3 + 4 }", "1 + 2", "3 + 4"],
    ~after_second=[],
  ),
  test_header_toggle(
    ~name="module header - multi-probes each member, like let",
    ~code={|module m = {
  let x = 1 + 2;
  let y = 3 + 4
} in
m.x + m.y|},
    ~probed=["m", "{ let x = 1 + 2; let y = 3 + 4 }", "1 + 2", "3 + 4"],
    ~after_second=[],
  ),
  test_header_toggle(
    ~name="module header with signature - multi-probes definitions only",
    ~code=
      {|module m : {
  let x : Int;
  let y : Int
} = {
  let x = 1 + 2;
  let y = 3 + 4
} in
m.x + m.y|},
    ~probed=["{ let x = 1 + 2; let y = 3 + 4 }", "1 + 2", "3 + 4"],
    ~after_second=[],
  ),
];

/* MODULE KEYWORD WITH SIGNATURE - probes should only appear on
 * the definition expression, not the signature or the body. */
let module_sig_tests = [
  test_case(
    "A signature pattern has a type probe but no value probe",
    `Quick,
    () => {
      let run = source => {
        let z = Option.value_exn(Parser.to_zipper(~root=Exp, source));
        let MakeTerm.{ term, _ } = MakeTerm.go(Zipper.unselect_and_zip(z));
        let (info_map, _) =
          Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
        let syntax =
          CachedSyntax.mk(
            ~show_implicit_quantifiers=true,
            z,
            ~info_map,
            ~dyn_map=Id.Map.empty,
          );
        let ids =
          Id.Map.to_alist(info_map)
          |> List.filter_map(~f=((id, i: Info.t)) =>
               switch (i) {
               | InfoPat(_) when !MultiProbe.can_sample(info_map, Some(i)) =>
                 Some(id)
               | _ => None
               }
             );
        check(bool, source, true, !List.is_empty(ids));
        List.iter(
          ids,
          ~f=id => {
            check(
              bool,
              "no value",
              false,
              ProbePerform.can_probe(id, info_map),
            );
            check(
              bool,
              "a type",
              true,
              ProbePerform.can_statics(id, info_map),
            );
            let check_visible = (expected, z: Zipper.t) =>
              check(
                bool,
                source,
                expected,
                switch (ProbeTargets.probe_status(id, info_map, z.refractors)) {
                | Statics([_]) => true
                | _ => false
                },
              );
            let toggle = ProbePerform.toggle_statics(~syntax, id, info_map);
            let shown = toggle(z);
            check_visible(true, shown);
            check_visible(false, toggle(shown));
            let place = ProbePerform.place_statics_at(~syntax, id, info_map);
            let placed = place(place(z));
            check_visible(true, placed);
            check_visible(
              false,
              ProbePerform.remove_statics_at(id, info_map, placed),
            );
          },
        );
      };
      run("module M : { let x : Int } = { let x = 1 } in M.x");
      run("type S = { module N : { let f : Bool } } in 0");
    },
  ),
  test_case(
    "Signature patterns have no sample, including under an ascription",
    `Quick,
    () => {
      let source = "type S = { let empty : Int; module N : { let f : Bool } } in { let value = 0 }";
      let (info, _) =
        StandaloneProgram.statics_and_elab(AtOnce.exp(source));
      let places =
        Id.Map.to_alist(info)
        |> List.filter_map(~f=((id, i: Info.t)) =>
             switch (i) {
             | InfoPat({ user_term: { term: Var(x), _ }, _ }) =>
               Some((x, ProbePerform.can_probe(id, info)))
             | InfoPat({ user_term: { term: Asc(_), _ }, _ }) =>
               Some(("ascription", ProbePerform.can_probe(id, info)))
             | _ => None
             }
           )
        |> List.dedup_and_sort(~compare=Poly.compare);
      check(
        list(pair(string, bool)),
        source,
        [
          ("ascription", false),
          ("empty", false),
          ("f", false),
          ("value", true),
        ],
        places,
      );
    },
  ),
  test_probe_placement(
    ~name="Type members do not supply value probes",
    ~code=
      {|{
  type S = {
    let x : Int # no probe #
  };
  let x = 1 # 1 #
} # { type S = { let x : Int }; let x = 1 } #|},
  ),
  test_probe_placement(
    ~name="Module keyword with sig - no probe on sig items or body",
    ~code=
      {|module M : {
let x : Int # no probe #
} = {
let x = 1 # 1 #
} in              # { let x = 1 } #
1 # no probe #|},
  ),
  test_probe_placement(
    ~name="Module keyword with sig - multi member",
    ~code=
      {|module M : {
let x : Int; # no probe #
let y : Bool # no probe #
} = {
let x = 1; # 1 #
let y = true # true #
} in              # { let x = 1; let y = true } #
M.x # no probe #|},
  ),
];

/* FUNCTION-DEFINITION SUGAR - `let f(args) = body` keeps params in the
 * surface binder, so target_subterm_ids anchors the param pattern
 * separately (mirroring the Fun-literal case). The container logic then
 * shows the whole param tuple on one line, or each param when split. */
let function_sugar_tests = [
  test_probe_placement(
    ~name="Sugar one-line params - probe whole param tuple + body",
    ~code=
      {|let f(x: Int, y: Int): Int = # x: Int, y: Int #
  x + y                          # x + y #
in f(1, 2)                       # no probe #|},
  ),
  test_probe_placement(
    ~name="Sugar multi-line params - probe each param + body",
    ~code=
      {|let f(             # no probe #
  x: Int,          # x: Int #
  y: Int           # y: Int #
): Int =           # no probe #
  x + y            # x + y #
in f(1, 2)         # no probe #|},
  ),
  test_probe_placement(
    ~name="Sugar mixed line breaks - trailing param on each line + body",
    ~code=
      {|let f(x: Int,      # x: Int #
  y: Int): Int =   # y: Int #
  x + y            # x + y #
in f(1, 2)         # no probe #|},
  ),
  test_probe_placement(
    ~name="Sugar no return type - probe param + body",
    ~code=
      {|let f(x: Int) =    # x: Int #
  x + 1            # x + 1 #
in f(1)            # no probe #|},
  ),
  /* Repro: slide-11 shape — sugar definition whose body is a
   * multi-line let chain ending in a binop tail. The tail line
   * (base + adjust) must get a probe. */
  test_probe_placement(
    ~name="Sugar with let-chain body - probe chain tail",
    ~code=
      {|let f(             # no probe #
  base: Int,       # base: Int #
  phase: Bool): Int =  # phase: Bool #
  let adjust =     # adjust #
    case phase     # phase #
    | true => 50   # 50 #
    | false => 0   # 0 #
    end            # case phase | true => 50 | false => 0 end #
  in
  base + adjust    # base + adjust #
in f(1, true)      # no probe #|},
  ),
];

/* Both controls are available on an item with a value. */
let module_item_probe = (kind, can_probe) =>
  test_case(
    "A " ++ kind ++ " probe stands at a module's item that defines a value",
    `Quick,
    () => {
      let program = "{ type T = Int; let x : T = 1; let f = fun n -> let y = n + 1 in y * 2; let g(y) = y; module N = { let z = 2 } }";
      let zipper = Option.value_exn(Parser.to_zipper(~root=Exp, program));
      let MakeTerm.{ term, _ } =
        MakeTerm.go(Zipper.unselect_and_zip(zipper));
      let (info_map, _) =
        Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
      let items =
        Id.Map.to_alist(info_map)
        |> List.filter_map(~f=((id, info: Info.t)) =>
             switch (info) {
             | InfoMod({ user_term: { term: ModType(_), _ }, _ }) =>
               Some(("type", can_probe(id, info_map)))
             | InfoMod({ user_term: { term: ModLet(_), _ }, _ }) =>
               Some(("let", can_probe(id, info_map)))
             | InfoMod({ user_term: { term: ModuleMod(_), _ }, _ }) =>
               Some(("module", can_probe(id, info_map)))
             | _ => None
             }
           )
        |> List.dedup_and_sort(~compare=Poly.compare);
      check(
        list(pair(string, bool)),
        "each kind of item",
        [("let", true), ("module", true), ("type", false)],
        items,
      );
    },
  );
let module_item_type_probe_tests = [
  module_item_probe("type", ProbePerform.can_statics),
  module_item_probe("value", ProbePerform.can_probe),
];

let tests = [
  ("MultiProbe.ModuleItemTypes", module_item_type_probe_tests),
  ("MultiProbe.Basic", basic_tests),
  ("MultiProbe.FunctionSugar", function_sugar_tests),
  ("MultiProbe.DefaultSelection", nested_multiline_tests),
  ("MultiProbe.HoleAvoidance", hole_avoidance_tests),
  ("MultiProbe.Containers", container_tests),
  ("MultiProbe.TupLabels", tuplabel_tests),
  ("MultiProbe.LetExpressions", let_expression_tests),
  ("MultiProbe.IfExpressions", if_expression_tests),
  ("MultiProbe.FunctionTypes", function_type_tests),
  ("MultiProbe.CaseExpressions", case_expression_tests),
  ("MultiProbe.IncompleteBindingForms", incomplete_binding_tests),
  ("MultiProbe.DelimiterPrefixes", delimiter_prefix_tests),
  ("MultiProbe.Modules", module_tests),
  ("MultiProbe.ModuleSig", module_sig_tests),
  ("MultiProbe.HeaderToggle", header_toggle_tests),
];
