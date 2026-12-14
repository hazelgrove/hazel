/* W2a protocol loopback: drives WorkerServer.handle_sync directly (no
   postMessage), so the full sync→derive→summarize→verdict path runs
   headless. Plus a marshal round-trip on the new message shapes. */

open Alcotest;
open Haz3lcore;
open Language;
open Poly;

let settings = CoreSettings.on;

let src = "let a = 1 in
let b : String = a in
b";

let src' = "let a = 1 in
let b : String = \"s\" in
b";

let parse = src =>
  switch (CorpusUtil.parse(~root=Sort.Exp, src)) {
  | Some(seg) => seg
  | None => Alcotest.fail("parse failed")
  };

let full_sync = (~key="k", ~generation=1, seg): WorkerServer.SyncProgram.t => {
  version: WorkerServer.w2_protocol_version,
  key,
  generation,
  probe_ids: [],
  payload: Full(Sort.Exp, settings, seg),
};

let verdict_of = (msg: WorkerServer.ServerMessage.t) =>
  switch (msg) {
  | Summary({verdict, _}) => verdict
  | _ => Alcotest.fail("expected Summary message")
  };

let expect_ok = (msg): ResidentProgram.Summary.t =>
  switch (verdict_of(msg)) {
  | SyncOk(s) => s
  | NeedResync(r) => Alcotest.fail("unexpected NeedResync: " ++ r)
  };

let has_substr = (needle: string, hay: string): bool =>
  switch (Str.search_forward(Str.regexp_string(needle), hay, 0)) {
  | _ => true
  | exception Stdlib.Not_found => false
  };

let expect_resync = (name, expected_reason, msg) =>
  switch (verdict_of(msg)) {
  | NeedResync(r) => check(string, name, expected_reason, r)
  | SyncOk(_) => Alcotest.fail(name ++ ": expected NeedResync")
  };

module SR = Web.ShadowResidency;

/* the flip's client side looped through handle_sync: each sync lands
   in WorkerServer.resident_slot and its answer waits in [inbox] until
   [deliver]. Flip is on for [f], with fresh residency state */
let with_loopback = (f: ref(list(WorkerServer.ServerMessage.t)) => unit) => {
  let inbox = ref([]);
  let post = SR.post^;
  let fresh = () => {
    SR.mirror := None;
    SR.last_ds := None;
    SR.last_auth := None;
    SR.recovering := false;
    SR.pending := [];
    WorkerServer.resident_slot := None;
  };
  fresh();
  SR.post :=
    (
      sync => {
        let (resident, msg) =
          WorkerServer.handle_sync(WorkerServer.resident_slot^, sync);
        WorkerServer.resident_slot := resident;
        inbox := inbox^ @ [msg];
      }
    );
  SR.set_mode(Flip);
  Fun.protect(
    ~finally=
      () => {
        SR.set_mode(Off);
        SR.post := post;
        fresh();
      },
    () => f(inbox),
  );
};

let deliver = (inbox: ref(list(WorkerServer.ServerMessage.t))) => {
  let msgs = inbox^;
  inbox := [];
  List.iter(
    ~f=
      fun
      | WorkerServer.ServerMessage.Summary(s) => SR.on_summary(s)
      | _ => Alcotest.fail("the loopback answered a non-summary"),
    msgs,
  );
};

/* the master program as Workspace syncs it: clamped statics, then the
   sync */
let master = (seg: Segment.t): DefStatics.t => {
  let ds =
    DefStatics.calc_auto(~settings, ~propagate=false, MakeTerm.go(seg).term);
  SR.on_master_statics(
    ~key=SR.master_key,
    ~root=Sort.Exp,
    ~settings,
    seg,
    ds,
  );
  ds;
};

let resolves_now = () =>
  Result.is_ok(
    WorkerServer.resolve_resident(
      ~key=SR.master_key,
      {
        generation: SR.generation^,
        probe_all: false,
      },
    ),
  );

let all_errors = (t: DefStatics.t) =>
  List.concat_map(~f=(it: DefStatics.item) => it.d_error_ids, t.items);

/* the program an eval request for [statics] asks the worker for */
let requested = (statics: CachedStatics.t): WorkerServer.Request.program => {
  let got = ref(None);
  let _: Web.EvalResult.Model.t =
    Web.EvalResult.Update.calculate(
      ~settings,
      ~queue_worker=Some(v => got := Some(v)),
      ~is_edited=false,
      statics,
      Web.EvalResult.Model.init,
    );
  switch (got^) {
  | Some(v) => v.program
  | None => Alcotest.fail("no eval request")
  };
};

let tests = [
  (
    "W2Protocol",
    [
      test_case(
        "full sync answers a parity-true summary",
        `Quick,
        () => {
          let seg = parse(src);
          let (resident, msg) =
            WorkerServer.handle_sync(None, full_sync(seg));
          check(bool, "slot filled", true, Option.is_some(resident));
          let expected =
            ResidentProgram.Summary.of_def_statics(
              ~generation=1,
              ~piece_ids=ResidentProgram.piece_ids(seg),
              DefStatics.calc(~settings, MakeTerm.go(seg).term),
            );
          check(
            bool,
            "summary parity",
            true,
            ResidentProgram.Summary.equal(expected, expect_ok(msg)),
          );
        },
      ),
      test_case(
        "items before any resident demands resync",
        `Quick,
        () => {
          let (resident, msg) =
            WorkerServer.handle_sync(
              None,
              {
                version: WorkerServer.w2_protocol_version,
                key: "k",
                generation: 1,
                probe_ids: [],
                payload: Items([], []),
              },
            );
          check(bool, "slot untouched", true, Option.is_none(resident));
          expect_resync("no resident", "no-resident-program", msg);
        },
      ),
      test_case(
        "protocol version skew demands resync",
        `Quick,
        () => {
          let seg = parse(src);
          let sync = {
            ...full_sync(seg),
            WorkerServer.SyncProgram.version:
              WorkerServer.w2_protocol_version + 1,
          };
          let (_, msg) = WorkerServer.handle_sync(None, sync);
          expect_resync("version skew", "protocol-version-skew", msg);
        },
      ),
      test_case(
        "full then one-item delta round trip",
        `Quick,
        () => {
          let seg = parse(src);
          let (resident, _) =
            WorkerServer.handle_sync(None, full_sync(seg));
          let rp =
            switch (resident) {
            | Some((_, _, rp)) => rp
            | None => Alcotest.fail("no resident")
            };
          let items' =
            ResidentProgram.items_of_segment(~root=Exp, parse(src'));
          let changed =
            List.zip_exn(rp.items, items')
            |> List.filter_map(
                 ~f=((old: ResidentProgram.item, nu: ResidentProgram.item)) =>
                 CorpusUtil.same_text(old.i_seg, nu.i_seg)
                   ? None : Some((old.i_id, nu.i_seg, nu.i_print))
               );
          check(int, "one change", 1, List.length(changed));
          let roster =
            List.zip_exn(rp.items, items')
            |> List.map(
                 ~f=((old: ResidentProgram.item, nu: ResidentProgram.item)) =>
                 CorpusUtil.same_text(old.i_seg, nu.i_seg)
                   ? (old.i_id, old.i_print) : (nu.i_id, nu.i_print)
               );
          let (resident', msg) =
            WorkerServer.handle_sync(
              resident,
              {
                version: WorkerServer.w2_protocol_version,
                key: "k",
                generation: 2,
                probe_ids: [],
                payload: Items(changed, roster),
              },
            );
          let rp' =
            switch (resident') {
            | Some((_, _, rp')) => rp'
            | None => Alcotest.fail("no resident after delta")
            };
          let spliced = ResidentProgram.segment_of_items(rp'.items);
          let expected =
            ResidentProgram.Summary.of_def_statics(
              ~generation=2,
              ~piece_ids=ResidentProgram.piece_ids(spliced),
              DefStatics.calc(~settings, MakeTerm.go(spliced).term),
            );
          check(
            bool,
            "delta summary parity",
            true,
            ResidentProgram.Summary.equal(expected, expect_ok(msg)),
          );
        },
      ),
      test_case(
        "sync messages survive the marshal encoding",
        `Quick,
        () => {
          let seg = parse(src);
          let req =
            WorkerServer.ClientMessage.Sync(full_sync(seg))
            |> WorkerServer.MarshalEncoding.encode_request
            |> WorkerServer.MarshalEncoding.decode_request;
          check(
            bool,
            "client roundtrip",
            true,
            switch (req) {
            | Sync({generation: 1, key: "k", _}) => true
            | _ => false
            },
          );
          let (_, msg) = WorkerServer.handle_sync(None, full_sync(seg));
          let msg' =
            msg
            |> WorkerServer.MarshalEncoding.encode_response
            |> WorkerServer.MarshalEncoding.decode_response;
          check(
            bool,
            "server roundtrip",
            true,
            switch (msg') {
            | Summary({verdict: SyncOk(_), _}) => true
            | _ => false
            },
          );
        },
      ),
      test_case(
        "rejected delta: eval for its generation must not run the old program",
        `Quick,
        () => {
          /* production shape (codex review, #2480 P0-1): Full(g1) ok,
             Items(g2) rejected (roster mismatch) — Sync/Evaluate are
             FIFO, so the eval for g2 arrives next and must ERROR, not
             silently evaluate g1's program under g2's label */
          let seg = parse(src);
          let (resident, _) =
            WorkerServer.handle_sync(None, full_sync(seg));
          let (resident', msg) =
            WorkerServer.handle_sync(
              resident,
              {
                version: WorkerServer.w2_protocol_version,
                key: "k",
                generation: 2,
                probe_ids: [],
                payload: Items([], [(Id.mk(), 0)]),
              },
            );
          expect_resync("rejected delta", "roster-mismatch", msg);
          WorkerServer.resident_slot := resident';
          let resolve = g =>
            WorkerServer.resolve_resident(
              ~key="k",
              {
                generation: g,
                probe_all: false,
              },
            );
          switch (resolve(2)) {
          | Error(e) =>
            check(
              bool,
              "g2 errors with a generation mismatch",
              true,
              has_substr("generation mismatch", e),
            )
          | Ok(_) => Alcotest.fail("stale program evaluated as g2")
          };
          check(
            bool,
            "g1 still resolvable",
            true,
            Result.is_ok(resolve(1)),
          );
          WorkerServer.resident_slot := None;
          switch (resolve(1)) {
          | Error(e) =>
            check(
              bool,
              "blank worker (restart class) errors",
              true,
              has_substr("no resident program", e),
            )
          | Ok(_) => Alcotest.fail("resolved against an empty slot")
          };
        },
      ),
      test_case(
        "a Resident eval composes from the slot; a miss is refused, never resent",
        `Quick,
        () => {
          /* the per-piece request and the residency protocol stay
             apart: a Resident item names no pieces, so a worker
             without its program answers an error for it rather than
             a piece Resend (resending pieces can't help) */
          let (resident, _) =
            WorkerServer.handle_sync(None, full_sync(parse(src)));
          WorkerServer.resident_slot := resident;
          Stdlib.Hashtbl.reset(WorkerServer.held);
          Stdlib.Hashtbl.reset(Web.WorkerClient.held);
          let receive = generation => {
            let request: WorkerServer.Request.t = {
              request_id: generation,
              batch: [
                (
                  "k",
                  {
                    program: Resident({probe_all: false}),
                    prev: UseResident,
                    stream: Full,
                  },
                ),
              ],
            };
            /* as if this generation's sync went out last */
            Web.WorkerClient.synced_generation := generation;
            let posted = Web.WorkerClient.posted_of(~full=false, request);
            check(int, "no pieces posted", 0, List.length(posted.pieces));
            switch (
              WorkerServer.Active.decode_request(
                WorkerServer.Active.encode_request(Evaluate(posted)),
              )
            ) {
            | Evaluate(posted) => WorkerServer.receive(posted)
            | Sync(_) => Alcotest.fail("decoded as a sync")
            };
          };
          switch (receive(1)) {
          | Composed({batch: [("k", _)], refused: [], _}) => ()
          | _ => Alcotest.fail("generation 1 didn't compose")
          };
          switch (receive(2)) {
          | Composed({batch: [], refused: [("k", why)], _}) =>
            check(
              bool,
              "refused for its generation",
              true,
              has_substr("generation mismatch", why),
            )
          | Missing(_) => Alcotest.fail("a resident miss asked for pieces")
          | _ => Alcotest.fail("generation 2 wasn't refused")
          };
          WorkerServer.resident_slot := None;
        },
      ),
      test_case(
        "reset_caches busts the per-document slots table",
        `Quick,
        () => {
          /* codex review #2480 P1-4: set_flip cleared only the active
             slot while calc_auto reads the keyed table — a clamped
             chain survived toggle-off */
          let whole = MakeTerm.go(parse(src)).term;
          let _ = DefStatics.calc_auto(~settings, whole);
          let _ = DefStatics.calc_auto(~settings, whole);
          check(int, "second pass is warm", 0, DefStatics.last_analyzed^);
          DefStatics.reset_caches();
          let _ = DefStatics.calc_auto(~settings, whole);
          check(
            bool,
            "post-reset pass is cold (keyed entry really gone)",
            true,
            DefStatics.last_analyzed^ > 0,
          );
        },
      ),
      test_case(
        "grafted summary survives a warm calc_auto",
        `Quick,
        () => {
          /* codex review #2480 P1-5: a slot-only graft was reverted by
             the next ordinary calc_auto, whose prev comes from the
             keyed table */
          let seg = parse(src);
          let whole = MakeTerm.go(seg).term;
          let t = DefStatics.calc_auto(~settings, whole);
          let first =
            switch (t.items) {
            | [it, ..._] => it
            | [] => Alcotest.fail("no items")
            };
          let fake_err = Id.mk();
          let theirs =
            ResidentProgram.Summary.{
              s_generation: 5,
              s_items: [
                {
                  s_id: first.d_id,
                  s_errors: [fake_err],
                  s_warnings: [],
                  s_synth_errors: 0,
                  s_synth_warnings: 0,
                },
              ],
            };
          Web.ShadowResidency.generation := 5;
          /* the graft targets the shipped document's cache entry */
          Web.ShadowResidency.last_ds := Some(t);
          Web.ShadowResidency.last_piece_ids := ResidentProgram.piece_ids(seg);
          Web.ShadowResidency.graft_summary(
            {
              version: WorkerServer.w2_protocol_version,
              key: "",
              generation: 5,
              verdict: SyncOk(theirs),
            },
            theirs,
          );
          let has_fake = (t: DefStatics.t) =>
            List.exists(
              ~f=
                (it: DefStatics.item) =>
                  List.mem(it.d_error_ids, fake_err, ~equal=Poly.equal),
              t.items,
            );
          switch (DefStatics.cached(whole)) {
          | Some(t) =>
            check(
              bool,
              "graft visible in the cache entry",
              true,
              has_fake(t),
            )
          | None => Alcotest.fail("no cache entry after graft")
          };
          /* the fake error is no analysis' result: the runner's parity
             check against monolithic statics would reject it */
          let check_hook = DefStatics.after_calc^;
          DefStatics.after_calc := None;
          let t' =
            Fun.protect(
              ~finally=() => DefStatics.after_calc := check_hook,
              () => DefStatics.calc_auto(~settings, whole),
            );
          check(int, "recalc is warm", 0, DefStatics.last_analyzed^);
          check(bool, "graft survives the warm recalc", true, has_fake(t'));
        },
      ),
      test_case(
        "with the flip on, only clamped statics ask for the resident program",
        `Quick,
        () =>
        with_loopback(_ => {
          /* #2480 review B1: a tutorial or exercise cell has its own
             elaboration and no resident program under its key */
          let cell =
            CachedStatics.init(
              ~settings,
              ~is_dynamic_term=false,
              ~stitch=x => x,
              ~root=Sort.Exp,
              CorpusUtil.typed_zipper(src),
            );
          switch (requested(cell)) {
          | Pieces(_) => ()
          | Resident(_) => Alcotest.fail("a cell asked for residency")
          };
          let program =
            CachedStatics.init_compositional_term(
              ~settings,
              ~probe_ids=Id.Map.empty,
              MakeTerm.go(parse(src)).term,
            );
          switch (requested(program)) {
          | Resident(_) => ()
          | Pieces(_) => Alcotest.fail("the clamped master shipped pieces")
          };
        })
      ),
      test_case(
        "a recovery's SyncOk grafts, and re-asks a refused eval", `Quick, () =>
        with_loopback(inbox => {
          /* #2480 review B2 + B4 */
          let seg = parse(src);
          let ds = master(seg);
          deliver(inbox);
          let term = ds.term;
          let entry = () =>
            switch (DefStatics.cached(term)) {
            | Some(t) => t
            | None => Alcotest.fail("no cache entry")
            };
          check(
            bool,
            "the program has errors",
            true,
            all_errors(entry()) != [],
          );
          /* drop main's copy of them: only a graft brings them back */
          DefStatics.replace_slot_entry({
            ...entry(),
            items:
              List.map(
                ~f=
                  (it: DefStatics.item) =>
                    {
                      ...it,
                      d_error_ids: [],
                    },
                entry().items,
              ),
          });
          let gen = entry().gen;
          /* a blank worker: restart */
          WorkerServer.resident_slot := None;
          SR.on_restart();
          check(bool, "the restart re-ships", true, resolves_now());
          deliver(inbox);
          check(
            bool,
            "the recovery's summary grafted",
            true,
            all_errors(entry()) != [],
          );
          check(
            bool,
            "new statics generation, so a new sentinel and eval request",
            true,
            entry().gen != gen,
          );
        })
      ),
      test_case(
        "a restart mid-recovery still re-ships to the new worker", `Quick, () =>
        with_loopback(inbox => {
          /* #2480 review B3: the worker dies before answering the
             recovery; the latch must not outlive it */
          let _ = master(parse(src));
          deliver(inbox);
          SR.on_summary({
            version: WorkerServer.w2_protocol_version,
            key: SR.master_key,
            generation: SR.generation^,
            verdict: NeedResync("roster-mismatch"),
          });
          check(bool, "recovering", true, SR.recovering^);
          inbox := [];
          WorkerServer.resident_slot := None;
          SR.on_restart();
          check(bool, "the new worker has the program", true, resolves_now());
        })
      ),
      test_case("a superseded sync's NeedResync ships nothing", `Quick, () =>
        with_loopback(inbox => {
          let _ = master(parse(src));
          deliver(inbox);
          let resyncs = SR.resyncs^;
          SR.on_summary({
            version: WorkerServer.w2_protocol_version,
            key: SR.master_key,
            generation: SR.generation^ - 1,
            verdict: NeedResync("roster-mismatch"),
          });
          check(int, "no recovery", resyncs, SR.resyncs^);
          check(int, "nothing posted", 0, List.length(inbox^));
        })
      ),
      test_case(
        "a document's statics generation moves only with its own analysis",
        `Quick,
        () => {
          /* #2480 review: semantic_gen was process-global */
          let a = MakeTerm.go(parse(src)).term;
          let b = MakeTerm.go(parse(src')).term;
          let a1 = DefStatics.calc_auto(~settings, a);
          let _ = DefStatics.calc_auto(~settings, b);
          let a2 = DefStatics.calc_auto(~settings, a);
          check(int, "warm recalc keeps the generation", a1.gen, a2.gen);
          check(
            bool,
            "the sentinel is unchanged, so no eval request",
            true,
            Exp.fast_equal_with_lexemes(
              CachedStatics.resident_sentinel(a1),
              CachedStatics.resident_sentinel(a2),
            ),
          );
        },
      ),
      test_case(
        "an id-only change changes the fingerprint",
        `Quick,
        () => {
          /* #2480 review: the summary ships ids, so the roster check
             must see them */
          let (x, y) = (parse(src), parse(src));
          check(
            bool,
            "same text",
            true,
            Printer.of_segment(x) == Printer.of_segment(y),
          );
          check(
            bool,
            "different fingerprints",
            true,
            ResidentProgram.fingerprint(x) != ResidentProgram.fingerprint(y),
          );
        },
      ),
      test_case(
        "mode changes clamp, unclamp and recalculate",
        `Quick,
        () => {
          let recalcs = ref(0);
          let schedule = SR.schedule_recalc^;
          SR.schedule_recalc := (() => incr(recalcs));
          Fun.protect(
            ~finally=
              () => {
                SR.set_mode(Off);
                SR.schedule_recalc := schedule;
              },
            () => {
              SR.set_mode(Flip);
              check(bool, "flip clamps", true, DefStatics.clamp^);
              check(bool, "flip syncs", true, SR.enabled());
              SR.set_mode(Off);
              check(bool, "off unclamps", false, DefStatics.clamp^);
              check(bool, "off stops syncing", false, SR.enabled());
              check(int, "each change recalculates", 2, recalcs^);
            },
          );
        },
      ),
    ],
  ),
];
