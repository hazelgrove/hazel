open Alcotest;
open Language;

module CC = Web.ColorConfiguration;

/* The Colors config slide is committed Hazel text
   (hazel-programs/config/colors.hz) with an OCaml contract around it
   (ColorConfiguration.re): the CSS custom properties the app expects it to
   define, and the type it is analyzed against. Because those live apart from
   the program, they can drift from it, and nothing at runtime would say so —
   a color the slide stops defining just keeps its stylesheet default, which
   is invisible in light mode and broken in dark.

   So the tests pin the join. The slide must satisfy its analyzed type with no
   static errors, that analysis must actually be engaged, and evaluating the
   slide must yield exactly the contract's variables — the applier reads the
   EVALUATED value, so type-checking alone would not catch a slide that checks
   but produces nothing. */

let source_satisfies_expected_type = () =>
  check(
    int,
    "built-in Colors source has no static errors under its expected type",
    0,
    ConfigSlideCheck.error_count(~ana=CC.expected_type, CC.source),
  );

/* Negative control: a vacuous ~ana would pass the check above on its own. */
let analysis_is_engaged = () =>
  check(
    bool,
    "analyzing the Colors source against String reports an error",
    true,
    ConfigSlideCheck.error_count(
      ~ana=IdTagged.FreshGrammar.Typ.string(),
      CC.source,
    )
    > 0,
  );

let expected_type_rejects_non_theme = () =>
  check(
    bool,
    "analyzing a non-theme against expected_type reports an error",
    true,
    ConfigSlideCheck.error_count(
      ~ana=CC.expected_type,
      Haz3lcore.PersistentZipper.of_slide_text("1"),
    )
    > 0,
  );

/* Evaluated once: statics is memoized but evaluation is not, and the slide is
   a 400-line program. */
let evaluated = lazy(CC.vars_of_source(CC.source));
let evaluated_vars = () => Lazy.force(evaluated);

let declared_names = CC.all_targets;

/* The join between the slide and its contract. A name in the contract that
   the slide does not produce is a variable that silently keeps its stylesheet
   default; a name the slide produces that the contract does not declare is a
   variable nothing analyzes. */
let slide_matches_contract = () => {
  let produced = List.map(~f=fst, evaluated_vars());
  check(
    list(string),
    "every declared color is produced by the slide",
    [],
    List.filter(
      ~f=n => !List.mem(produced, n, ~equal=String.equal),
      declared_names,
    ),
  );
  check(
    list(string),
    "the slide produces nothing the contract does not declare",
    [],
    List.filter(
      ~f=n => !List.mem(declared_names, n, ~equal=String.equal),
      produced,
    ),
  );
  check(
    int,
    "no variable is emitted twice",
    0,
    List.length(produced)
    - List.length(List.dedup_and_sort(~compare=String.compare, produced)),
  );
};

let starts_with = (p, s) =>
  String.length(s) >= String.length(p)
  && String.equal(String.sub(s, ~pos=0, ~len=String.length(p)), p);

let contains = (needle, s) => {
  let (n, h) = (String.length(needle), String.length(s));
  let rec go = i =>
    i
    + n <= h
    && (String.equal(String.sub(s, ~pos=i, ~len=n), needle) || go(i + 1));
  go(0);
};

/* OCaml float printing is the hazard: `%g` renders 1e-05 or nan, both of
   which a browser silently drops rather than reporting. */
let plausible = s =>
  (
    starts_with("oklch(", s)
    || starts_with("color-mix(", s)
    /* A seed written in sRGB bytes that nothing adjusted stays `Rgb`, and
       renders as rgb() -- valid CSS, and not to be read as unparseable. */
    || starts_with("rgb(", s)
    || starts_with("#", s)
  )
  && !List.exists(~f=bad => contains(bad, s), ["nan", "inf", "e-", "e+"]);

/* Two emitted properties carry flags rather than colors, and are the only
   ones this check does not apply to. */
let flags = [CC.polarity_target, CC.contrast_target];

let unparseable = vars =>
  vars
  |> List.filter(~f=((n, v)) =>
       !List.mem(flags, n, ~equal=String.equal) && !plausible(v)
     )
  |> List.map(~f=((n, v)) => n ++ " = " ++ v);

/* The applier writes these straight into a CSS custom property, where an
   unparseable value is silently ignored by the browser. */
let every_value_is_css = () => {
  check(
    list(string),
    "no color renders to something CSS cannot parse",
    [],
    unparseable(evaluated_vars()),
  );
};

/* The shape the slide is written for. The scheme flags are read at the very
   bottom and NOWHERE else: everything above is written once and reused by all
   four schemes. This is the property the slide was restructured to get, and
   it is what makes adding a scheme cost one line instead of one conditional
   per color — the previous shape tested `dark_mode` at all 50-odd places a
   color differed. Comments are stripped first, since the header prose names
   the flags. */
let strip_comments = (text: string) => {
  let buf = Buffer.create(String.length(text));
  let inside = ref(false);
  String.iter(text, ~f=c =>
    if (Char.equal(c, '#')) {
      inside := ! inside^;
    } else if (! inside^) {
      Buffer.add_char(buf, c);
    }
  );
  Buffer.contents(buf);
};

/* Identifier tokens, split on anything that cannot appear in a name. The
   flags are read inside a tuple scrutinee — `case (dark_mode, ...` — so
   splitting on spaces alone would miss them. */
let words = text =>
  String.map(text, ~f=c =>
    switch (c) {
    | 'a' .. 'z'
    | 'A' .. 'Z'
    | '0' .. '9'
    | '_' => c
    | _ => ' '
    }
  )
  |> String.split(~on=' ')
  |> List.filter(~f=w => !String.equal(w, ""));

let flags_are_read_once = () => {
  let ws = words(strip_comments(CC.source.backup_text));
  let occurrences = w => List.count(ws, ~f=String.equal(w));
  /* one binding plus one use */
  check(
    int,
    "`dark_mode` is bound once and read once",
    2,
    occurrences("dark_mode"),
  );
  check(
    int,
    "`high_contrast` is bound once and read once",
    2,
    occurrences("high_contrast"),
  );
  /* One branch total: a single `case` on the flag pair covers all four
     schemes, so each flag is read once and no `if` survives. Nested `if`s
     would read one of the two flags twice. */
  check(int, "the slide branches exactly once", 1, occurrences("case"));
  check(int, "the slide uses no `if`", 0, occurrences("if"));
};

/* The slide MUST take the fast (menhir) parse path. When it does not, nothing
   fails and nothing is logged to the user — the recovering parser is quadratic,
   so the only symptom is that loading the Colors slide takes ~25 seconds
   instead of ~10ms. The trap is easy to spring: a labelled field written
   `BR2 = ...` instead of `` `BR2` = ... `` lexes as a CONSTRUCTOR, which
   menhir rejects. */
let slide_takes_the_fast_parse_path = () =>
  switch (
    Haz3lcore.FastParse.parsed_of_text(
      /* the same hooks PersistentZipper.parse_text uses, so this asks the
         real question: does the LOAD path take the fast route? */
      ~materialize=Haz3lcore.Triggers.invoked_projector,
      ~collect_refractors=true,
      ~root=Exp,
      CC.source.backup_text,
    )
  ) {
  | Ok(_) => ()
  | Error(note) =>
    fail(
      "colors.hz does not parse with FastParse, so loading it falls back to "
      ++ "the quadratic parser: "
      ++ note,
    )
  };

/* Everything above evaluates the slide as committed — both flags false — so
   only `light` is ever exercised. Statics does cover all four schemes (the
   whole program is analyzed), but evaluation does not, and it is evaluation
   the applier reads.

   The two flags are closed `^^check` literals, so rewriting them in the
   source text is the only lever the program offers. Splitting on the literal
   also pins that there are exactly two of them. */
let split_on_string = (~needle, s) => {
  let (n, h) = (String.length(needle), String.length(s));
  let rec go = (start, i, acc) =>
    if (i + n > h) {
      List.rev([String.sub(s, ~pos=start, ~len=h - start), ...acc]);
    } else if (String.equal(String.sub(s, ~pos=i, ~len=n), needle)) {
      go(i + n, i + n, [String.sub(s, ~pos=start, ~len=i - start), ...acc]);
    } else {
      go(start, i + 1, acc);
    };
  go(0, 0, []);
};

let flag_literal = "^^check(false)";

/* dark_mode is bound first, high_contrast second. */
let source_with_flags = (~dark_mode: bool, ~high_contrast: bool) =>
  switch (split_on_string(~needle=flag_literal, CC.source.backup_text)) {
  | [before, between, after] =>
    let lit = v => "^^check(" ++ string_of_bool(v) ++ ")";
    before
    ++ lit(dark_mode)
    ++ between
    ++ lit(high_contrast)
    ++ after
    |> Haz3lcore.PersistentZipper.of_slide_text;
  | parts =>
    failf(
      "colors.hz: expected exactly two %s flag literals, found %d",
      flag_literal,
      List.length(parts) - 1,
    )
  };

let schemes = [
  ("light", false, false),
  ("contrast_light", false, true),
  ("dark", true, false),
  ("contrast_dark", true, true),
];

/* `light` is the committed text exactly -- source_with_flags requires both
   flags false -- so it shares the slide's one evaluation above. */
let scheme_vars = ((_, dark_mode, high_contrast)) =>
  !dark_mode && !high_contrast
    ? evaluated_vars()
    : CC.vars_of_source(source_with_flags(~dark_mode, ~high_contrast));

let evaluated_schemes =
  lazy(List.map(~f=s => (s, scheme_vars(s)), schemes));

/* Each scheme must define the whole contract and render to real CSS — a
   scheme nothing evaluates can go bad silently, and only `light` is on the
   default path. */
let every_scheme_is_complete_and_css = () =>
  List.iter(
    ~f=
      (((label, _, _), vars)) => {
        let produced = List.map(~f=fst, vars);
        check(
          list(string),
          label ++ ": every declared color is produced",
          [],
          List.filter(
            ~f=n => !List.mem(produced, n, ~equal=String.equal),
            declared_names,
          ),
        );
        check(
          list(string),
          label ++ ": no color renders to something CSS cannot parse",
          [],
          unparseable(vars),
        );
      },
    Lazy.force(evaluated_schemes),
  );

/* The flags must COMPOSE. This is the regression: the switch used to read
   `high_contrast` first and return, so `dark_mode` was dead whenever high
   contrast was on and (true, true) gave back the light high-contrast scheme.
   Any scheme pair that renders identically means a flag is being ignored. */
let schemes_are_pairwise_distinct = () => {
  let evaluated = Lazy.force(evaluated_schemes);
  let collisions =
    List.concat_map(
      ~f=
        (((a, _, _), va)) =>
          List.filter_map(
            ~f=
              (((b, _, _), vb)) =>
                String.(a < b) && Poly.equal(va, vb)
                  ? Some(a ++ " == " ++ b) : None,
            evaluated,
          ),
      evaluated,
    );
  check(list(string), "no two schemes render identically", [], collisions);
};

/* Faint text can be read on every background it stands on, and is still
   fainter there than muted text. Measured in OKLCh lightness points, the
   perceptual axis the schemes are built on. */
let faint_text_backgrounds = [
  "cell-active",
  "ui-bkg",
  "surface-code",
  "surface-raised",
];

let faint_text_is_legible_and_faint = () =>
  List.iter(
    ~f=
      (((label, _, _), vars)) => {
        let lightness = name =>
          Stdlib.Scanf.sscanf(
            List.Assoc.find_exn(vars, name, ~equal=String.equal),
            "oklch(%f%%",
            Fn.id,
          );
        let contrast = (text, bg) =>
          Float.abs(lightness(text) -. lightness(bg));
        check(
          list(string),
          label ++ ": backgrounds where faint text is lost, or not faint",
          [],
          List.filter(
            ~f=
              bg =>
                Float.(
                  contrast("text-faint", bg) < 8.
                  || contrast("text-faint", bg) >= contrast("text-muted", bg)
                ),
            faint_text_backgrounds,
          ),
        );
      },
    Lazy.force(evaluated_schemes),
  );

/* The startup path rests on this: a slide that does not satisfy the contract
   must yield NO colors -- not a partial theme, and not an exception.
   `apply_theme_at_startup` reads `[]` as "change nothing", which keeps the
   last theme up while the user repairs the slide. A partial theme would
   half-apply instead, and an exception would take the app down before Bonsai
   starts. */
let a_non_theme_yields_no_colors = () =>
  List.iter(
    ~f=
      ((label, text)) =>
        check(
          list(pair(string, string)),
          label ++ ": produces no colors",
          [],
          CC.vars_of_source(Haz3lcore.PersistentZipper.of_slide_text(text)),
        ),
    [
      ("an int", "1 + 1"),
      ("a string", "\"not a theme\""),
      ("empty", ""),
      ("the wrong record", "(palette = 1, roles = 2)"),
      /* The shape the slide had before the palette/roles rewrite. */
      ("the old flat list", "[(\"T1\", \"oklch(97% 0.025 90)\")]"),
    ],
  );

/* Where the UPDATE_* modes write. dune runs the tests inside _build, where the
   first match for a path is dune's copy; the file to rewrite is the source. */
let to_rewrite = (~rel, found) => {
  let cwd = Stdlib.Sys.getcwd();
  switch (String.substr_index(cwd, ~pattern="/_build/")) {
  | Some(i) => Filename.concat(String.prefix(cwd, i), rel)
  | None => found
  };
};

/* ── Golden: every variable, every scheme ──────────────────────────────

      The slide is 165 variables across four schemes, and the interesting
      failure is not "it errored" but "a color moved". Nothing above would
      notice: the contract check only asks WHICH names appear, and the CSS check
      only asks whether each value parses. So the values themselves are pinned
      here, and a diff is the review.

      Regenerate deliberately, never reflexively -- the diff IS the thing to
      read, and an unexplained line in it is the bug:

          UPDATE_COLOR_GOLDEN=1 ./run_tests test 'ColorConfiguration'
   */
let golden_candidates = [
  "test/goldens/colors.tsv",
  "../test/goldens/colors.tsv",
  "../../test/goldens/colors.tsv",
  "../../../test/goldens/colors.tsv",
  "../../../../test/goldens/colors.tsv",
];

let golden_path = () =>
  switch (List.find(golden_candidates, ~f=Stdlib.Sys.file_exists)) {
  | Some(p) => p
  | None =>
    /* First run, or the file was deleted: write where the tree root is. */
    switch (
      List.find(
        ~f=Stdlib.Sys.file_exists,
        [
          "test/goldens",
          "../test/goldens",
          "../../test/goldens",
          "../../../test/goldens",
          "../../../../test/goldens",
        ],
      )
    ) {
    | Some(d) => Filename.concat(d, "colors.tsv")
    | None => failwith("Colors golden: cannot locate test/goldens")
    }
  };

let render_golden = (): string => {
  let buf = Buffer.create(64 * 1024);
  List.iter(
    ~f=
      (((label, _, _), vars)) =>
        List.iter(
          ~f=
            ((n, v)) =>
              Buffer.add_string(
                buf,
                Printf.sprintf("%s\t%s\t%s\n", label, n, v),
              ),
          List.sort(
            ~compare=
              Tuple2.compare(~cmp1=String.compare, ~cmp2=String.compare),
            vars,
          ),
        ),
    Lazy.force(evaluated_schemes),
  );
  Buffer.contents(buf);
};

let colors_match_golden = () => {
  let path = golden_path();
  let actual = render_golden();
  if (Option.is_some(Stdlib.Sys.getenv_opt("UPDATE_COLOR_GOLDEN"))) {
    let path = to_rewrite(~rel="test/goldens/colors.tsv", path);
    Out_channel.write_all(path, ~data=actual);
    check(bool, "golden rewritten (" ++ path ++ ")", true, true);
  } else if (!Stdlib.Sys.file_exists(path)) {
    failwith(
      "Colors golden missing at "
      ++ path
      ++ " -- run UPDATE_COLOR_GOLDEN=1 ./run_tests test 'ColorConfiguration'",
    );
  } else {
    let expected = In_channel.read_all(path);
    /* Report the differing LINES, not a 40KB blob: alcotest would print both
       whole files and the actual change would be unfindable. */
    let split = t =>
      String.split(t, ~on='\n') |> List.filter(~f=l => !String.equal(l, ""));
    let (e, a) = (split(expected), split(actual));
    let missing =
      List.filter(~f=l => !List.mem(a, l, ~equal=String.equal), e);
    let extra = List.filter(~f=l => !List.mem(e, l, ~equal=String.equal), a);
    check(
      list(string),
      "no color changed value (was, per the golden)",
      [],
      missing,
    );
    check(list(string), "no color appeared or moved (is, now)", [], extra);
  };
};

/* ── The fan-out table ─────────────────────────────────────────────────

   These need no evaluation: they are properties of the table alone, so they
   fail in milliseconds and point straight at the row that is wrong. The
   table is the join between what a themer writes and what the stylesheets
   read, and a mistake in it is invisible from either side. */
let table_is_well_formed = () => {
  check(
    list(string),
    "no field expands to an empty target list",
    [],
    List.filter_map(
      ~f=
        (((group, name), targets)) =>
          List.is_empty(targets) ? Some(group ++ "." ++ name) : None,
      CC.aliases,
    ),
  );
  /* Two fields writing one property means whichever evaluates last silently
     wins, which is a coin toss dressed up as a theme. */
  let dupes =
    List.filter(
      ~f=t => List.count(CC.all_targets, ~f=String.equal(t)) > 1,
      List.dedup_and_sort(~compare=String.compare, CC.all_targets),
    );
  check(list(string), "no property is written by two fields", [], dupes);
  /* An alias for a field the slide does not have is a silent no-op. */
  check(
    list(string),
    "every aliased field exists",
    [],
    List.filter(
      ~f=
        ((key, _)) =>
          !
            List.mem(
              CC.field_names,
              key,
              ~equal=Tuple2.equal(~eq1=String.equal, ~eq2=String.equal),
            ),
      CC.aliases,
    )
    |> List.map(~f=(((group, name), _)) => group ++ "." ++ name),
  );
};

/* A complete value need not come from the large example slide. Whatever
   the fan-out, painting every field one color must paint every target
   that color. Dropping a single field must leave the old theme intact. */
let uniform_value = (~palette=CC.CS.palette, color) => {
  open IdTagged.FreshGrammar;
  let colors = fields =>
    Exp.tuple_entries(
      List.map(fields, ~f=name => Exp.labeled(name, CC.C.exp_of(color))),
    );
  Exp.tuple_entries([
    Exp.labeled(CC.CS.polarity_field, Exp.bool(true)),
    Exp.labeled(CC.CS.contrast_field, Exp.bool(true)),
    Exp.labeled("palette", colors(palette)),
    Exp.labeled(
      "roles",
      Exp.tuple_entries(
        List.map(CC.CS.role_groups, ~f=((name, fields)) =>
          Exp.labeled(name, colors(fields))
        ),
      ),
    ),
  ]);
};

let uniform_theme = () => {
  let theme = palette =>
    CC.css_vars_of_value(uniform_value(~palette, Transparent));
  let expected =
    List.map(declared_names, ~f=name =>
      (
        name,
        String.equal(name, CC.polarity_target)
          ? "dark"
          : String.equal(name, CC.contrast_target)
              ? "high" : CC.C.to_css(Transparent),
      )
    );
  let sorted =
    List.sort(
      ~compare=Tuple2.compare(~cmp1=String.compare, ~cmp2=String.compare),
    );
  let vars = list(pair(string, string));
  check(
    vars,
    "all properties",
    sorted(expected),
    sorted(theme(CC.CS.palette)),
  );
  check(vars, "one color missing", [], theme(List.drop(CC.CS.palette, 1)));
};

/* The gate: a slide missing even one property yields nothing rather than a
   half-applied theme. */
let a_partial_theme_yields_nothing = () => {
  let text = CC.source.backup_text;
  /* Drop one leaf by breaking its color, leaving the shape intact. */
  let broken =
    /* Break one leaf while leaving the shape intact. Anchored on the value,
       not on a field name, so a rename does not silently turn this test into
       a no-op that always passes. */
    Str.replace_first(Str.regexp_string("= Transparent,"), "= 1,", text);
  check(bool, "the edit applied", true, !String.equal(broken, text));
  check(
    list(pair(string, string)),
    "one undecodable color yields no theme at all",
    [],
    CC.vars_of_source(Haz3lcore.PersistentZipper.of_slide_text(broken)),
  );
};

/* ── The generated stylesheet ──────────────────────────────────────────

     Every color the theme writes also needs a default, for the window before
     the theme is applied -- a first-ever load, or one whose slide fails to
     evaluate. Those defaults used to be hand-written, in a second idiom
     (`oklch(from var(--frame-1) 70% c h)`) that restated the slide's
     derivations in CSS, and some had drifted into projector stylesheets as
     `hsl()` colors from a palette that no longer existed.

     `style/theme-generated.css` is emitted from the light scheme instead, so a
     default is byte-for-byte the value the theme will set and nothing shifts
     when the theme lands. The WHOLE file is generated, header included, which
     is why this compares it entire rather than splicing a marked block: a
     generated file that also holds hand-written lines invites edits to the
     generated half. Regenerate with:

         make update-css-defaults
   */
let theme_css_rel = "src/web/www/style/theme-generated.css";

let source_path = rel =>
  switch (
    List.find(
      ~f=Stdlib.Sys.file_exists,
      List.map(
        ~f=p => p ++ rel,
        ["", "../", "../../", "../../../", "../../../../"],
      ),
    )
  ) {
  | Some(p) => p
  | None => failwith("cannot find " ++ rel)
  };

/* The full run and regeneration evaluate the slide. Quick tests read the
   light scheme from the same golden that the full run checks against all
   four evaluations. Stamp the source too, so a slide edit cannot leave a
   stale sheet green in the quick tests. */
let golden_light = () =>
  In_channel.read_lines(golden_path())
  |> List.filter_map(~f=line =>
       switch (String.split(line, ~on='\t')) {
       | ["light", name, value] => Some((name, value))
       | _ => None
       }
     );

let render_theme_css = light => {
  let decls =
    List.sort(
      ~compare=Tuple2.compare(~cmp1=String.compare, ~cmp2=String.compare),
      light,
    )
    |> List.map(~f=((n, v)) => Printf.sprintf("  --%s: %s;\n", n, v))
    |> String.concat;
  let stamp = Stdlib.Digest.to_hex(Stdlib.Digest.string(decls));
  {|/* GENERATED FILE -- DO NOT EDIT.

   Emitted from the Colors configuration slide (hazel-programs/config/colors.hz)
   by `make update-css-defaults`, which is checked by Test_ColorConfiguration.
   Any edit here is overwritten by the next run.
   Source digest |}
  ++ Stdlib.Digest.to_hex(Stdlib.Digest.string(CC.source.backup_text))
  ++ {|

   These are the colors of the slide as committed, and the app embeds this file
   to read them from it. At startup it writes every one of these properties
   onto the document: with the values here, or, if the user has changed the
   slide, with those their slide evaluates to. As a stylesheet this file is
   what the first frame uses, before that happens, and what remains if a
   changed slide does not evaluate -- which is why it is the light scheme,
   byte-for-byte, rather than anything hand-chosen.

   What each name means is documented where it is decided: the role groups in
   colors.hz, and the fan-out table in src/web/util/ColorConfiguration.re.
   See src/web/www/style/README.md for the whole dataflow.

   The first property is no color but a digest of the ones below. A cached
   theme from beside another digest is out of date. */
:root {
|}
  ++ Printf.sprintf("  --%s: %s;\n", CC.table_stamp_property, stamp)
  ++ decls
  ++ "}\n";
};

let theme_css_is_current = () => {
  let path = source_path(theme_css_rel);
  let update = Option.is_some(Stdlib.Sys.getenv_opt("UPDATE_CSS_DEFAULTS"));
  let light =
    QuickAndSlow.is_quick_run && !update
      ? golden_light() : scheme_vars(List.hd_exn(schemes));
  let wanted = render_theme_css(light);
  if (update) {
    let path = to_rewrite(~rel=theme_css_rel, path);
    Out_channel.write_all(path, ~data=wanted);
    check(bool, "theme stylesheet rewritten (" ++ path ++ ")", true, true);
  } else {
    /* The app does not evaluate the committed slide, but reads this table. */
    check(
      list(pair(string, string)),
      "the app's table matches the light scheme "
      ++ "(run `make update-css-defaults`)",
      List.sort(
        ~compare=Tuple2.compare(~cmp1=String.compare, ~cmp2=String.compare),
        light,
      ),
      Lazy.force(CC.committed_vars),
    );
    let split = t => String.split(t, ~on='\n');
    let (e, a) = (split(wanted), split(In_channel.read_all(path)));
    check(
      list(string),
      theme_css_rel ++ " is stale (missing; run `make update-css-defaults`)",
      [],
      List.filter(~f=l => !List.mem(a, l, ~equal=String.equal), e),
    );
    check(
      list(string),
      theme_css_rel ++ " is stale (extra)",
      [],
      List.filter(~f=l => !List.mem(e, l, ~equal=String.equal), a),
    );
  };
};

/* ExplainThis colors its links with the classes named after
   ColorSteps.child_colors, so a step without its rules, or whose variable no
   theme field writes, is a link that silently gets no color. */
let every_highlight_step_is_styled = () => {
  let css =
    In_channel.read_all(source_path("src/web/www/style/explainthis.css"))
    |> Str.global_replace(
         Str.regexp("/[*]\\([^*]\\|[*]+[^*/]\\)*[*]+/"),
         " ",
       );
  let is_styled = ((cls, property)) => {
    let rule =
      Str.regexp(
        Printf.sprintf(
          "\\.%s[ \n]*{[ \n]*%s: var(--\\([a-z0-9-]+\\))",
          cls,
          property,
        ),
      );
    switch (Str.search_forward(rule, css, 0)) {
    | _ =>
      List.mem(
        CC.all_targets,
        Str.matched_group(1, css),
        ~equal=String.equal,
      )
    | exception Stdlib.Not_found => false
    };
  };
  check(
    list(string),
    "every highlight step has a themed rule",
    [],
    Web.ColorSteps.child_colors
    |> List.concat_map(~f=c =>
         [
           ("highlight-" ++ c, "background-color"),
           ("highlight-code-" ++ c, "fill"),
         ]
       )
    |> List.filter(~f=rule => !is_styled(rule))
    |> List.map(~f=fst),
  );
};

let tests = [
  (
    "ColorConfiguration",
    [
      /* First on purpose: every case below parses the slide, so if the fast
         path is lost they all take the quadratic one and the suite runs for
         minutes before anything says why.

         Analyzing the slide is slow, so the cases that analyze it are Slow;
         the quick set keeps the ones that only parse it or read the table.
         The exception is the generated stylesheet: the app takes the
         committed slide's colors from it, so it must not go stale. */
      test_case(
        "takes the fast parse path",
        `Slow,
        slide_takes_the_fast_parse_path,
      ),
      test_case(
        "built-in source satisfies expected type",
        `Slow,
        source_satisfies_expected_type,
      ),
      test_case("analysis is engaged", `Slow, analysis_is_engaged),
      test_case(
        "expected type rejects a non-theme",
        `Quick,
        expected_type_rejects_non_theme,
      ),
      test_case("slide matches its contract", `Slow, slide_matches_contract),
      test_case("every value is valid CSS", `Slow, every_value_is_css),
      test_case("scheme flags read once", `Quick, flags_are_read_once),
      test_case(
        "one color for every field reaches every target or none",
        `Quick,
        uniform_theme,
      ),
      test_case(
        "every highlight step is styled",
        `Quick,
        every_highlight_step_is_styled,
      ),
      test_case("fan-out table is well formed", `Quick, table_is_well_formed),
      test_case(
        "a partial theme yields nothing",
        `Slow,
        a_partial_theme_yields_nothing,
      ),
      test_case("colors match golden", `Slow, colors_match_golden),
      test_case(
        "generated stylesheet is current",
        `Quick,
        theme_css_is_current,
      ),
      test_case(
        "a non-theme yields no colors",
        `Quick,
        a_non_theme_yields_no_colors,
      ),
      test_case(
        "every scheme is complete and valid CSS",
        `Slow,
        every_scheme_is_complete_and_css,
      ),
      test_case(
        "faint text is legible, and faint",
        `Slow,
        faint_text_is_legible_and_faint,
      ),
      test_case(
        "schemes are pairwise distinct",
        `Slow,
        schemes_are_pairwise_distinct,
      ),
    ],
  ),
];
