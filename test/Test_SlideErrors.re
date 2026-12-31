/* Every program under hazel-programs/docs has as many errors as it is meant
   to have, counted as the Problems sidebar lists them: Syntax Errors and
   Static Errors, not holes or warnings. */
open Alcotest;
open Haz3lcore;

type meant = {
  /* under hazel-programs/docs */
  slide: string,
  count: int,
  /* Where the slide shows its errors in a part of their own, the line that
     begins the part: the `count` errors are after it, and none before. */
  part: option(string),
};

/* A slide not listed here has no errors. */
let meant: list(meant) = [
  {
    slide: "b2t2/errors-malformed-tables.hz",
    count: 13,
    part: Some("let swappedColumns : Schema = ["),
  },
  {
    slide: "b2t2/errors-using-tables-blackandwhite.hz",
    count: 1,
    part: None,
  },
  {
    slide: "b2t2/errors-using-tables-browngetacne.hz",
    count: 1,
    part: None,
  },
  {
    slide: "b2t2/errors-using-tables-brownjellybeans.hz",
    count: 1,
    part: None,
  },
  {
    slide: "b2t2/errors-using-tables-employeetodepartment.hz",
    count: 2,
    part: None,
  },
  {
    slide: "b2t2/errors-using-tables-favoritecolor.hz",
    count: 1,
    part: None,
  },
  {
    slide: "b2t2/errors-using-tables-midfinal.hz",
    count: 1,
    part: None,
  },
  {
    slide: "b2t2/errors-using-tables-piecount.hz",
    count: 2,
    part: None,
  },
  {
    slide: "reference/adts.hz",
    count: 5,
    part: None,
  },
  {
    slide: "reference/basic-reference.hz",
    count: 2,
    part: None,
  },
  {
    slide: "reference/module-signatures.hz",
    count: 12,
    part: Some("# D. SIGNATURE ERRORS #"),
  },
  {
    slide: "reference/modules.hz",
    count: 5,
    part: None,
  },
  {
    slide: "reference/probes.hz",
    count: 1,
    part: None,
  },
  {
    slide: "reference/projectors.hz",
    count: 3,
    part: None,
  },
  {
    slide: "reference/tuples.hz",
    count: 14,
    part: Some("# Static Errors #"),
  },
];

/* One row of the sidebar's two sections of errors. */
type error = {
  /* in the file, also where the editor has folded it away */
  line: int,
  text: string,
};

/* The Basic Reference deliberately demonstrates one false equation. */
let expected_failures = slide =>
  String.equal(slide, "reference/basic-reference.hz")
    ? [AtOnce.exp("test 2 + 2 == 5 end")] : [];

/* Every example runs every assertion, including on slides with static errors. */
let assertions = (slide, statics: CachedStatics.t) => {
  open Language;
  let results =
    SlideChecks.run(~name=slide, statics.term, statics.elaborated);
  let failures =
    List.filter_map(results.test_map, ~f=((id, instances)) =>
      switch (TestMap.joint_status(instances)) {
      | Pass => None
      | Fail => Some(Option.value_exn(Exp.find_by_id(id, statics.term)))
      | Indet => fail(slide ++ " has an indeterminate test")
      }
    );
  check(
    list(testable(Exp.pp, Equality.(equality(syntactic_settings).exp))),
    slide ++ " has the intended failing examples",
    expected_failures(slide),
    failures,
  );
};

let errors_of = (~slide, ~run, src: string): list(error) => {
  /* as the slide registries and the scratch editor load it */
  let editor =
    PersistentZipper.of_slide_text(src)
    |> PersistentZipper.unpersist(~root=Exp)
    |> Editor.Model.mk(~root=Exp);
  let statics =
    CachedStatics.init(
      ~settings=Language.CoreSettings.on,
      ~is_dynamic_term=false,
      ~stitch=Fn.id,
      ~root=Exp,
      editor.state.zipper,
    );
  if (run) {
    assertions(slide, statics);
  };
  let collection =
    ProblemCollection.make(
      ~display_warnings=true,
      [
        {
          label: None,
          sources: [
            {
              statics,
              syntax: editor.syntax,
            },
          ],
        },
      ],
    );
  /* with every projector replaced by its syntax, rows are the file's lines */
  let unfolded =
    Measured.of_program_segment(
      ZipperBase.MapPiece.of_segment(
        fun
        | Projector(p) => [p.syntax]
        | piece => [piece],
        editor.syntax.segment,
      ),
      Language.Id.Map.empty,
      Language.Id.Map.empty,
    );
  let line_of = (id: Language.Id.t) =>
    ProblemCollection.nearest_measured_id(
      ~info_map=statics.info_map,
      ~measured=unfolded,
      id,
    )
    |> Option.bind(~f=id => Measured.find_by_id(id, unfolded))
    |> Option.value_map(~default=0, ~f=(m: Measured.measurement) =>
         m.origin.row + 1
       );
  let text_of = (problem: ProblemCollection.problem) =>
    switch (problem.source) {
    | Structural(description) => description
    | FromProjector(_, { message }) => message
    | FromInfo(info) =>
      ErrorPrint.string_of_marks(info, Language.Info.marks_of(info))
      ++ " in `"
      ++ ErrorPrint.term_string_of(info)
      ++ "`"
    };
  List.concat_map(collection.groups, ~f=group =>
    List.concat_map(group.problems_by_category, ~f=((category, problems)) =>
      switch (category) {
      | Syntax
      | Static =>
        List.map(problems, ~f=located =>
          {
            line: line_of(located.problem.id),
            text: text_of(located.problem),
          }
        )
      | Hole
      | Warning
      | Projector => []
      }
    )
  )
  |> List.sort(~compare=(a, b) => Int.compare(a.line, b.line));
};

/* In the paired tables, only the incorrect version may have errors.
   Brown Jellybeans first contrasts two string versions with no static errors. */
let table_error_range = (slide, lines) =>
  if (String.is_prefix(slide, ~prefix="b2t2/errors-using-tables-")) {
    let last = marker =>
      Array.foldi(lines, ~init=None, ~f=(i, found, line) =>
        String.equal(String.strip(line), marker) ? Some(i + 1) : found
      )
      |> Option.value_or_thunk(~default=() =>
           failf("%s lacks %s", slide, marker)
         );
    Some((last("let incorrect ="), last("let correct =")));
  } else {
    None;
  };

/* These demonstrations name the individual bad bindings in the prose. */
let bad_bindings = (slide, lines, errors) => {
  let expected =
    switch (slide) {
    | "reference/basic-reference.hz" => ["let non_empty_hole", "let bad_num"]
    | "reference/probes.hz" => ["let a: Bool = ^^statics(1)"]
    | "reference/projectors.hz" => [
        "let (a:Int",
        "let (a:Int",
        "let box: Int",
      ]
    | _ => []
    };
  if (!List.is_empty(expected)) {
    let at = prefix =>
      Array.findi(lines, ~f=(_, line) =>
        String.is_prefix(String.strip(line), ~prefix)
      )
      |> Option.value_or_thunk(~default=() =>
           failf("%s lacks %s", slide, prefix)
         )
      |> fst
      |> Int.succ;
    check(
      list(int),
      slide ++ " errors on the intended bindings",
      List.map(expected, ~f=at),
      List.map(errors, ~f=e => e.line),
    );
  };
};

/* What is wrong with a slide that should be as `meant` says, if anything */
let complaint = (~run, ~meant: meant, src: string): option(string) => {
  let lines = String.split_lines(src) |> Array.of_list;
  let part_line =
    Option.map(meant.part, ~f=part =>
      switch (
        Array.findi(lines, ~f=(_, l) => String.equal(String.strip(l), part))
      ) {
      | Some((i, _)) => i + 1
      | None => failf("%s: no line `%s`", meant.slide, part)
      }
    );
  let errors = errors_of(~slide=meant.slide, ~run, src);
  bad_bindings(meant.slide, lines, errors);
  let range = table_error_range(meant.slide, lines);
  let (outside, inside) =
    List.partition_tf(errors, ~f=e =>
      Option.exists(part_line, ~f=start => e.line < start)
      || Option.exists(range, ~f=((start, stop)) =>
           e.line < start || e.line >= stop
         )
    );
  let list =
    List.map(
      _,
      ~f=({ line, text }) => {
        let source =
          line > 0 && line <= Array.length(lines)
            ? String.strip(lines[line - 1]) : "";
        Printf.sprintf(
          "  %s:%d: %s\n      %s\n",
          meant.slide,
          line,
          source,
          String.substr_replace_all(text, ~pattern="\n", ~with_=" "),
        );
      },
    );
  let too_many =
    switch (outside) {
    | [] => []
    | _ => [
        Printf.sprintf(
          "%s: %d errors that are not meant\n",
          meant.slide,
          List.length(outside),
        ),
        ...list(outside),
      ]
    };
  let miscounted =
    List.length(inside) == meant.count
      ? []
      : [
        Printf.sprintf(
          "%s: %d errors meant, %d found\n",
          meant.slide,
          meant.count,
          List.length(inside),
        ),
        ...list(inside),
      ];
  switch (too_many @ miscounted) {
  | [] => None
  | report => Some(String.concat(report))
  };
};

/* The slides whose path begins with `only`, or all */
let docs_have_the_errors_meant = (~only=?, ()) => {
  /* from the repository's root, or from _build/default/test under dune */
  let root = SlideChecks.programs("docs");
  let slides =
    ParsedCorpus.find_hz(root)
    |> List.map(~f=String.chop_prefix_exn(~prefix=root ++ "/"))
    |> List.sort(~compare=String.compare);
  check(
    list(string),
    "listed slides that do not exist",
    [],
    List.filter_map(meant, ~f=m =>
      List.mem(slides, m.slide, ~equal=String.equal) ? None : Some(m.slide)
    ),
  );
  let complaints =
    List.filter_map(
      List.filter(slides, ~f=slide =>
        Option.for_all(only, ~f=prefix => String.is_prefix(slide, ~prefix))
      ),
      ~f=slide => {
        let meant =
          List.find(meant, ~f=m => String.equal(m.slide, slide))
          |> Option.value(
               ~default={
                 slide,
                 count: 0,
                 part: None,
               },
             );
        complaint(
          ~run=Option.is_none(only),
          ~meant,
          In_channel.read_all(Filename.concat(root, slide)),
        );
      },
    );
  if (!List.is_empty(complaints)) {
    fail("\n" ++ String.concat(complaints));
  };
};

let tests = (
  "SlideErrors",
  [
    /* One slide with a part for its errors: the folder takes over a second. */
    test_case(
      "the reference slide of tuples has the errors meant",
      `Quick,
      docs_have_the_errors_meant(~only="reference/tuples"),
    ),
    test_case(
      "the documentation runs its tests and has the errors meant",
      `Slow,
      docs_have_the_errors_meant,
    ),
  ],
);
