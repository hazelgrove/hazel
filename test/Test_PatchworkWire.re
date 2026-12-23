/* The Patchwork wire format (embed/src/types/flatdoc.d.ts and the bindings
 * generated from it) against Hazel's own types: what is sent must come back
 * as the same syntax. A failure here after changing sorts, forms, pieces or
 * projector kinds means the wire types have fallen behind; see "Keeping the
 * Types Current" in docs/patchwork-integration.md. */
open Alcotest;
open Haz3lcore;
module Js = Js_of_ocaml.Js;

/* Through a real message, copied as JSON: only plain data gets across. */
let over_the_wire = (doc: FlatConvert.Doc.t): FlatConvert.Doc.t => {
  let message = PatchworkComm.JsConvert.js_of_flatdoc(doc);
  let json = Js.Unsafe.js_expr("JSON");
  let text =
    Js.Unsafe.meth_call(json, "stringify", [|Js.Unsafe.inject(message)|]);
  Js.Unsafe.meth_call(json, "parse", [|text|])
  |> PatchworkMessages.EditorState.t_of_js
  |> PatchworkMessages.EditorState.get_state
  |> PatchworkComm.JsConvert.flatdoc_of_hazeldoc;
};

let round_trip = (seg: Segment.t): Segment.t =>
  seg |> FlatConvert.seg_to_doc |> over_the_wire |> FlatConvert.doc_to_seg;

let segment: testable(Segment.t) =
  testable(Fmt.using(Segment.show, Fmt.string), Segment.equal);

let check_survives = (name: string, piece: Piece.t): unit =>
  check(segment, name, [piece], round_trip([piece]));

let all_sorts: list(Sort.t) =
  [Sort.Any, Pat, Typ, TPat, Rul, Exp, Mod, Sig, MPat]
  @ List.map(~f=s => Sort.Drv(s), Language.DrvSort.all);

let mk_tile = (form: Form.t, sort: Sort.t): Piece.t => {
  let arity = List.length(Form.label_of(form));
  Tile({
    id: Util.Id.mk(),
    form,
    sort,
    shards: List.init(arity, ~f=Fn.id),
    children: List.init(arity - 1, ~f=_ => []),
  });
};

let sorts = () =>
  List.iter(
    all_sorts,
    ~f=sort => {
      let id = Util.Id.mk();
      let mold = Mold.mk_bin(5, sort, [sort]);
      let doc =
        FlatConvert.Doc.singleton(
          id,
          Tile({
            id,
            label: ["a", "b"],
            mold,
            shards: [0, 1],
            children: [[]],
          }),
        );
      check(
        testable(Fmt.using(FlatConvert.Doc.show, Fmt.string), (a, b) =>
          FlatConvert.Doc.equal(a, b)
        ),
        Sort.show(sort),
        doc,
        over_the_wire(doc),
      );
    },
  );

/* Every row of the form table, at the sort it is registered for. Misplaced
 * tiles (stored at a sort their form has no row for) are left out: the wire
 * does not carry the stored sort. See FlatConvert.form_of_label_mold. */
let compound_forms = () =>
  List.iter(Form.forms, ~f=((family, def)) =>
    check_survives(
      Form.show_family(family) ++ " at " ++ Sort.show(def.mold.out),
      mk_tile(Compound(family), def.mold.out),
    )
  );

let pieces = () => {
  let grout = (shape): Grout.t => {
    id: Util.Id.mk(),
    shape,
  };
  check_survives("convex grout", Grout(grout(Convex)));
  check_survives("concave grout", Grout(grout(Concave)));
  check_survives("space", Secondary(Secondary.mk_space(Util.Id.mk())));
  check_survives("newline", Secondary(Secondary.mk_newline(Util.Id.mk())));
  check_survives(
    "comment",
    Secondary({
      id: Util.Id.mk(),
      content: Comment("# \"quoted\" \\ é #"),
    }),
  );
  check_survives("token", mk_tile(Tok("foo"), Exp));
};

let projectors = () =>
  List.iter(
    Language.ProjectorKind.all,
    ~f=kind => {
      let name = Language.ProjectorKind.name(kind);
      check_survives(
        name,
        Projector(
          ProjectorCore.mk(kind, mk_tile(Tok("foo"), Exp), "(a \"b\")"),
        ),
      );
    },
  );

let tests = (
  "PatchworkWire",
  [
    test_case("every sort comes back", `Quick, sorts),
    test_case("every registered form comes back", `Quick, compound_forms),
    test_case("grout, secondary and tokens come back", `Quick, pieces),
    test_case("every projector kind comes back", `Quick, projectors),
  ],
);
