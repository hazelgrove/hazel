/* Round-trip tests for the live RichProbeRegistry.
 *
 * RichProbe packs renderer state existentially with a fresh Type.Id witness
 * allocated per `pack_renderer` call. Persisted state (localStorage / file
 * save) goes through the *registry* dispatchers in RichProbeRegistry, which
 * decode by re-binding to the witness held by the live registered renderer.
 *
 * The packed_renderer_tests in Test_TableTransforms cover a locally-allocated
 * pack_renderer with its own witness — they can't catch a registry/witness
 * mismatch. The tests here go through the live registry, then re-encode, and
 * verify the decoded value is usable with the registry's live renderer
 * (witness preserved). */
open Alcotest;
open Haz3lcore;
open Language;

module G = IdTagged.FreshGrammar.Exp;

let mk_table = (rows: list(list((string, Exp.t)))): Exp.t =>
  G.(
    list_lit(
      ~ty=Language.Typ.unsettled,
      List.map(rows, ~f=fields =>
        parens(
          tuple_entries(List.map(~f=((l, v)) => labeled(l, v), fields)),
        )
      ),
    )
  );

let live_renderer =
  switch (RichProbeRegistry.find("card")) {
  | Some(r) => r
  | None => failwith("card renderer not registered")
  };

let card_exp = CardSyntax.card_to_exp((Hearts, Ace));

let initial_pm =
  switch (live_renderer.init_model(Sort.Exp, card_exp)) {
  | Some(pm) => pm
  | None => failwith("init_model should succeed on a valid card")
  };

/* `update_model` only mutates if the cast succeeds — so an observed
   mode change after a roundtrip proves the witness survived. */
let mode_after = (pm, action): CardRenderer.mode =>
  live_renderer.update_model(pm, action)
  |> live_renderer.sexp_of_model_payload
  |> CardRenderer.model_of_sexp
  |> (m => m.mode);

let flip_action =
  SetMode(Flipped)
  |> CardRenderer.sexp_of_action
  |> live_renderer.action_payload_of_sexp;

let registry_tests = [
  test_case(
    "sexp model round-trip is idempotent",
    `Quick,
    () => {
      let s1 = RichProbeRegistry.sexp_of_packed_model(initial_pm);
      let pm2 = RichProbeRegistry.packed_model_of_sexp(s1);
      let s2 = RichProbeRegistry.sexp_of_packed_model(pm2);
      check(
        string,
        "sexp stable",
        Sexplib.Sexp.to_string(s1),
        Sexplib.Sexp.to_string(s2),
      );
    },
  ),
  test_case(
    "sexp model round-trip preserves renderer id",
    `Quick,
    () => {
      let pm2 =
        initial_pm
        |> RichProbeRegistry.sexp_of_packed_model
        |> RichProbeRegistry.packed_model_of_sexp;
      check(string, "id", "card", RichProbe.renderer_id_of_model(pm2));
    },
  ),
  test_case(
    "decoded model is usable by live renderer (sexp)",
    `Quick,
    () => {
      /* If the Type.Id witness is lost on decode, update_model's cast
         fails and ShowMenu is silently dropped. */
      let pm2 =
        initial_pm
        |> RichProbeRegistry.sexp_of_packed_model
        |> RichProbeRegistry.packed_model_of_sexp;
      check(
        bool,
        "flips the sexp-decoded model",
        true,
        Poly.equal(CardRenderer.Flipped, mode_after(pm2, flip_action)),
      );
    },
  ),
  test_case(
    "yojson model round-trip is idempotent",
    `Quick,
    () => {
      let j1 = RichProbeRegistry.yojson_of_packed_model(initial_pm);
      let pm2 = RichProbeRegistry.packed_model_of_yojson(j1);
      let j2 = RichProbeRegistry.yojson_of_packed_model(pm2);
      check(
        string,
        "yojson stable",
        Yojson.Safe.to_string(j1),
        Yojson.Safe.to_string(j2),
      );
    },
  ),
  test_case(
    "decoded model is usable by live renderer (yojson)",
    `Quick,
    () => {
      let pm2 =
        initial_pm
        |> RichProbeRegistry.yojson_of_packed_model
        |> RichProbeRegistry.packed_model_of_yojson;
      check(
        bool,
        "flips the yojson-decoded model",
        true,
        Poly.equal(CardRenderer.Flipped, mode_after(pm2, flip_action)),
      );
    },
  ),
  test_case(
    "sexp action round-trip is idempotent",
    `Quick,
    () => {
      let s1 = RichProbeRegistry.sexp_of_packed_action(flip_action);
      let pa2 = RichProbeRegistry.packed_action_of_sexp(s1);
      let s2 = RichProbeRegistry.sexp_of_packed_action(pa2);
      check(
        string,
        "sexp stable",
        Sexplib.Sexp.to_string(s1),
        Sexplib.Sexp.to_string(s2),
      );
    },
  ),
  test_case(
    "decoded action drives the live renderer (sexp)",
    `Quick,
    () => {
      let pa2 =
        flip_action
        |> RichProbeRegistry.sexp_of_packed_action
        |> RichProbeRegistry.packed_action_of_sexp;
      check(
        bool,
        "flips the sexp-decoded action",
        true,
        Poly.equal(CardRenderer.Flipped, mode_after(initial_pm, pa2)),
      );
    },
  ),
  test_case(
    "unknown renderer id raises Unknown_renderer",
    `Quick,
    () => {
      let bogus = Sexplib.Sexp.of_string("(does_not_exist (CloseMenu))");
      check_raises(
        "Unknown_renderer",
        RichProbeRegistry.Unknown_renderer("does_not_exist"),
        () =>
        ignore(RichProbeRegistry.packed_model_of_sexp(bogus))
      );
    },
  ),
  /* Tables › Rich Probes: a three-row table is four rows tall, within
     the inline cap, but its column menus and + respond only in the
     drawer (rich content in a sample chip is inert) */
  test_case(
    "a short table lives in the drawer",
    `Quick,
    () => {
      let table = Option.value_exn(RichProbeRegistry.find("table"));
      let three =
        mk_table([
          [("x", G.int(1))],
          [("x", G.int(2))],
          [("x", G.int(3))],
        ]);
      let rows = Option.value_exn(table.drawer_rows(Sort.Exp, three));
      check(bool, "fits the cap", true, rows <= ProbeProj.inline_rows_cap);
      check(bool, "the table", true, ProbeProj.in_drawer(table, rows));
      check(
        bool,
        "another view of that height",
        false,
        ProbeProj.in_drawer(
          Option.value_exn(RichProbeRegistry.find("card")),
          rows,
        ),
      );
    },
  ),
  /* The table applies to no value here (none was evaluated). Kept active
     with its drawer closed, it would draw nowhere once the value became a
     table, and the sample menu would offer `Hide table` */
  test_case(
    "closing the drawer drops the table even with no table to show",
    `Quick,
    () => {
      let info: ProjectorBase.info = {
        id: Id.mk(),
        syntax: [],
        statics: None,
        dynamics: None,
        elaborated: None,
        stepping: None,
        test_drawer: false,
        program_value: false,
        drawer_rows: Util.Id.Map.empty,
        utility: ProjectorInfo.utility_shown,
      };
      let after_closing = (rid: string): option(string) => {
        let model =
          ProbeProj.model_string_for_renderer(rid)
          |> Option.value_exn
          |> Sexplib.Sexp.of_string
          |> ProbeProj.M.model_of_sexp;
        let close =
          ProbeProj.M.action_of_sexp(
            ProbeProj.sexp_of_action(SetDrawerMode(false)),
          );
        ProbeProj.M.update(model, info, close)
        |> ProbeProj.M.sexp_of_model
        |> Sexplib.Sexp.to_string
        |> ProbeProj.renderer_of_model_string;
      };
      check(option(string), "table dropped", None, after_closing("table"));
      check(
        option(string),
        "a view that fits inline stays",
        Some("card"),
        after_closing("card"),
      );
    },
  ),
];

let tests = ("RichProbeRegistry", registry_tests);
