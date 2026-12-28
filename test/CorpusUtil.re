open Haz3lcore;
open Poly;

/* programs for tests: the corpora under hazel-programs (the mega programs
   and the slides), small edge cases, parsing, and edits as the editor
   makes them. paths resolve from the repo root (run_node.sh) or one level
   down (dune) */

let read_file = (path: string): option(string) =>
  switch (Stdlib.open_in_bin(path)) {
  | ic =>
    let n = Stdlib.in_channel_length(ic);
    let s = Stdlib.really_input_string(ic, n);
    Stdlib.close_in(ic);
    Some(s);
  | exception _ => None
  };

/* a file of the repository, whose tests are declared in test/dune; fails the
   test without it */
let repo_file = (path: string): string =>
  switch (List.find_map(~f=read_file, [path, "../" ++ path])) {
  | Some(text) => text
  | None => Alcotest.fail("no file " ++ path)
  };

/* a mega program; at a Mod root, its definitions end in `;` */
let mega_src = (~root: Sort.t=Exp, name: string): string => {
  let src = repo_file("hazel-programs/mega/" ++ name);
  Sort.equal(root, Mod)
    ? String.split_lines(src)
      |> List.map(~f=line =>
           Char.is_whitespace((line ++ " ").[0])
             ? line
             : Option.value_map(
                 String.chop_suffix(line, ~suffix=" in"),
                 ~default=line,
                 ~f=line =>
                 line ++ ";"
               )
         )
      |> String.concat(~sep="\n")
    : src;
};

let parse = (~root: Sort.t=Exp, src: string): option(Segment.t) =>
  FastParse.of_text(
    ~materialize=Triggers.invoked_projector,
    ~collect_refractors=true,
    ~root,
    src,
  );

/* as if typed: the text parser keeps unfinished forms and grout */
let typed_seg = (~root: Sort.t=Exp, src: string): option(Segment.t) =>
  Option.map(~f=Zipper.unselect_and_zip, MarkerParse.of_text(~root, src));

/* the fast parser, else the text parser (slow at mega scale); fails the
   test on text neither reads */
let seg_of = (~root: Sort.t=Exp, src: string): Segment.t =>
  switch (parse(~root, src)) {
  | Some(seg) => seg
  | None =>
    switch (typed_seg(~root, src)) {
    | Some(seg) => seg
    | None => Alcotest.fail("unparseable: " ++ src)
    }
  };

/* The editor loader restores a trailing hole where a fragment needs
   one. Keep even a final blank line and start the moves at the end. */
let load_at_end = (~root, ~source, src) =>
  PersistentZipper.parse_text(~root, ~source, src ++ "\n")
  |> Option.map(~f=z =>
       {
         ...Zipper.unzip(Zipper.zip(z)),
         refractors: z.refractors,
       }
     );

/* typed into an empty editor key by key, as the editor reads it */
let typed_zipper = (~root: Sort.t=Exp, src: string): Zipper.t =>
  switch (Parser.to_zipper(~root, src)) {
  | Some(z) => z
  | None => Alcotest.fail("untypeable: " ++ src)
  };

/* a program's text, holes as the text parser's markers */
let text_of = (seg: Segment.t): string =>
  MarkerParse.to_text(Zipper.unzip(seg));

/* a mega program, failing the test if it doesn't read */
let mega_seg = (~root: Sort.t=Exp, name: string): Segment.t =>
  switch (parse(~root, mega_src(~root, name))) {
  | Some(seg) => seg
  | None =>
    Alcotest.fail(
      name
      ++ " unparseable: "
      ++ Option.value(FastParse.bail_note^, ~default="?"),
    )
  };

/* every .hz program under hazel-programs outside mega/, as loaded:
   (path, text). Loaded the way a slide is (PersistentZipper.of_slide_text,
   then parse_text's final-newline strip), so committed indentation is
   kept and the item checks see non-zero indents */
let slide_corpus = (): list((string, string)) => {
  let root =
    Stdlib.Sys.file_exists("hazel-programs")
      ? "hazel-programs" : "../hazel-programs";
  switch (ParsedCorpus.find_hz(~skip=["mega"], root)) {
  | [] => Alcotest.fail("no programs in hazel-programs")
  | paths =>
    List.sort(paths, ~compare=String.compare)
    |> List.map(~f=path =>
         (
           path,
           PersistentZipper.of_slide_text(In_channel.read_all(path)).
             backup_text
           |> Util.StringUtil.strip_final_newline,
         )
       )
  };
};

/* two of the standard library's modules, each at a Mod root */
let stdlib_modules = (): list((string, string)) =>
  List.map(["List.hz", "Option.hz"], ~f=name =>
    (name, repo_file("test/programs/" ++ name))
  );

/* complete programs at the edges of per-item slicing: what sits between
   and around items, and lets off the binding-form spine */
let edge_programs = [
  ("two defs", "let a = 1 in\nlet b = 2 in\na + b"),
  ("same-line defs", "let a = 1 in let b = 2 in\na + b"),
  ("tail op tree", "let a = 1 in\na + 2 * 3 - 4"),
  ("continuation", "let a = 1 +\n2 +\n3 in\na"),
  ("type alias", "type t = Int in\nlet x: t = 1 in\nx"),
  ("test item", "let a = 1 in\ntest a == 1 end;\nlet b = a + 1 in\nb"),
  ("seq semis", "let f = fun x -> x in\nf(1); f(2); f(3)"),
  ("list adoption", "let xs = [1,\n2, 3] in\nxs"),
  ("multiline tuple", "let t = (1,\n2,\n3) in\nt"),
  (
    "case adoption",
    "let f = fun x ->\ncase x\n| 1 => 2\n| _ => 3\nend in\nf(0)",
  ),
  ("comments", "let a = 1 in\n# note #\nlet b = 2 in\na + b"),
  ("blank lines", "let a = 1 in\n\n\nlet b = 2 in\nb"),
  ("leading blank", "\nlet a = 1 in\na"),
  ("single expr", "1 + 2 * 3"),
  ("trailing lb", "let a = 1 in\na\n"),
  ("trailing blanks", "let a = 1 in\na\n\n"),
  ("tuple top", "let t = (1, 2) in\nt"),
  ("use", "use X in\nzz"),
  ("theorem", "theorem t = 1 in\nzz"),
  ("let under fun", "fun x ->\nlet y = x in\ny"),
  ("let under else", "if true then 1 else\nlet y = 2 in\ny"),
  ("let under operator", "1 +\nlet y = 2 in\ny"),
  ("let under fun under let", "let a = 1 in\nfun x ->\nlet y = x in\na"),
];

/* mid-typing states: unfinished forms, missing operands, open delimiters */
let incomplete_programs = [
  ("empty definition", "let x = in\nx"),
  ("unfinished last def", "let a = 1 in\nlet b ="),
  ("fun without a body", "let f = fun x -> in\nf(1)"),
  ("missing operand", "let a = 1 in\nlet b = a +\nin b"),
  ("unfinished case", "let a = 1 in\ncase a\n| 1 =>"),
  ("open paren", "let t = (1,\n2 in t"),
  ("open list", "let xs = [1, 2 in xs"),
  ("empty type", "type t = in 1"),
  ("bare keyword", "let a = 1 in\nlet"),
  ("unfinished member", "module M = {\n  let x = 1;\n  let y =\n} in M.x"),
  ("if without else", "let a = 1 in\nif a == 1 then 2"),
  ("def without body", "let a = 1 in\nlet b = 2"),
  /* body holes under use/theorem, or off the binding-form spine */
  ("use", "use X in\nzz"),
  ("theorem", "theorem t = 1 in\nzz"),
  ("operand above a let", "let a = 1 in\nx\nlet b = 2 in\nzz"),
  ("let under fun", "fun x ->\nlet y = x in\nzz"),
  ("let under else", "if true then 1 else\nlet y = 2 in\ny"),
  ("let under operator", "1 +\nlet y = 2 in\ny"),
];

/* retoken [needle] tiles to [repl], leaving untouched pieces physically
   shared as a real edit does: every match, or ~at the first or last in
   document order; under a fresh id, or ~keep_id as typing into a token
   does. returns whether any matched */
let edit_token =
    (
      ~at: [
         | `All
         | `First
         | `Last
       ]=`All,
      ~keep_id=false,
      ~needle: string,
      ~repl: string,
      seg: Segment.t,
    )
    : (Segment.t, bool) => {
  let is_match = (t: Tile.t) => Tile.label(t) == [needle];
  let rec matches = (seg: Segment.t): int =>
    List.fold_left(
      ~f=
        (n, p: Piece.t) =>
          switch (p) {
          | Tile(t) when is_match(t) => n + 1
          | Tile(t) =>
            List.fold_left(
              ~f=(n, kid) => n + matches(kid),
              ~init=n,
              t.children,
            )
          | _ => n
          },
      ~init=0,
      seg,
    );
  let chosen =
    switch (at) {
    | `All => (_ => true)
    | `First => (i => i == 0)
    | `Last =>
      let last = matches(seg) - 1;
      (i => i == last);
    };
  let seen = ref(0);
  /* in order, as the match count runs left to right */
  let map_in_order = (f, xs) =>
    List.rev(List.fold_left(~f=(acc, x) => [f(x), ...acc], ~init=[], xs));
  let shared = (old, xs) =>
    List.for_all2_exn(~f=phys_equal, old, xs) ? old : xs;
  let rec go = (seg: Segment.t): Segment.t =>
    shared(seg, map_in_order(piece, seg))
  and piece = (p: Piece.t): Piece.t =>
    switch (p) {
    | Tile(t) when is_match(t) =>
      let i = seen^;
      incr(seen);
      chosen(i)
        ? Tile({
            ...t,
            id: keep_id ? t.id : Id.mk(),
            form: Form.Tok(repl),
          })
        : p;
    | Tile(t) =>
      let children = shared(t.children, map_in_order(go, t.children));
      phys_equal(children, t.children)
        ? p
        : Tile({
            ...t,
            children,
          });
    | _ => p
    };
  let seg' = go(seg);
  (seg', !phys_equal(seg', seg));
};

let children = ItemSpans.children;

/* the level's items, in order */
let slices = (lv: ItemSpans.level): list(Segment.t) =>
  List.map(~f=snd, ItemSpans.keyed(lv));
