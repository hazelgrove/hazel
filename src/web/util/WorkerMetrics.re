open Js_of_ocaml;

/* Data for the "Worker Messaging" debug panel: how the main thread talks to
 * the eval Web Worker. Per-request benchmarking of the candidate encodings
 * (WorkerServer.encoding / ENCODING) that pack payloads across the boundary.
 *
 * For every enabled encoding we encode the real payload, run it through the
 * browser's structuredClone (the same serializer postMessage uses, so an
 * encoding that overflows the clone stack — e.g. Direct on a deep result,
 * #2368 — surfaces here as a caught exception), then decode, timing each stage;
 * the encoded size is reported by the encoding itself. Results feed the Worker
 * Messaging table in DebugSidebar.
 *
 * Everything runs on the main thread; nothing crosses to the worker. Gating and
 * the bounded history come from Metrics.Make, so normal editing pays nothing and
 * no call site tests whether the panel is open. */

/* Encodings the user has turned on in the panel (WorkerServer.encoding). Only
   enabled encodings are measured, so e.g. the slow sexp encoding can be
   skipped. Synced from settings alongside `sync`, once per update cycle from
   Page.Update.calculate (the only place with the full app settings in scope). */
let enabled_encodings: ref(list(WorkerServer.encoding)) = ref([]);

let set_encodings = (encodings: list(WorkerServer.encoding)): unit =>
  enabled_encodings := encodings;

let active_encodings = (): list(WorkerServer.encoding) =>
  List.filter(
    ~f=e => List.mem(enabled_encodings^, e, ~equal=Poly.equal),
    WorkerServer.all_of_encoding,
  );

/* One encoding measured in one direction. A stage's duration/size is None if it
 * didn't complete; `error` holds the message of the stage that threw (if any),
 * so a failure reads as an absence rather than a misleading 0. */
type dir_metric = {
  encoding: WorkerServer.encoding,
  encode: option(Core.Time_ns.Span.t),
  clone: option(Core.Time_ns.Span.t),
  decode: option(Core.Time_ns.Span.t),
  size: option(Core.Byte_units.t),
  error: option(string),
};

type record = {
  id: int, /* the request id, shared with the Evaluation panel */
  entries: int, /* length of the original request/response list */
  request: list(dir_metric),
  response: list(dir_metric),
};

include Metrics.Make({
  type t = record;
  let limit = 10;
});

/* structuredClone: the serializer postMessage applies to its argument. */
let clone_fn =
  Js.Unsafe.pure_js_expr("(function (x) { return structuredClone(x); })");
let structured_clone: 'a. 'a => 'a = x =>
  Js.Unsafe.fun_call(clone_fn, [|Js.Unsafe.inject(x)|]);

let timed = Util.TimeUtil.timed;

/* Measure encode -> size -> structuredClone -> decode for one direction. Each
 * stage that completes records its value; the first stage to throw sets `error`
 * and leaves it and later stages None (never a misleading 0). Size is asked of
 * the encoding via `size`. */
let measure
    :
        'w 'a.
        (
          ~encoding: WorkerServer.encoding,
          ~encode: unit => 'w,
          ~size: 'w => Core.Byte_units.t,
          ~decode: 'w => 'a
        ) =>
        dir_metric
       =
    (~encoding, ~encode, ~size, ~decode) => {
  let enc = ref(None)
  and cln = ref(None)
  and dec = ref(None)
  and sz = ref(None);
  let error =
    switch (
      {
        let (e, encoded) = timed(encode);
        enc := Some(e);
        sz := Some(size(encoded));
        let (c, cloned) = timed(() => structured_clone(encoded));
        cln := Some(c);
        let (d, _) = timed(() => decode(cloned));
        dec := Some(d);
      }
    ) {
    | () => None
    | exception exn => Some(Exn.to_string(exn))
    };
  {
    encoding,
    encode: enc^,
    clone: cln^,
    decode: dec^,
    size: sz^,
    error,
  };
};

let record_request = (id: int, msg: WorkerServer.ClientMessage.t): unit =>
  when_enabled(() => {
    let request =
      List.map(
        ~f=
          (e: WorkerServer.encoding) => {
            module M = (val WorkerServer.module_of_encoding(e));
            measure(
              ~encoding=e,
              ~encode=() => M.encode_request(msg),
              ~size=M.size_request,
              ~decode=M.decode_request,
            );
          },
        active_encodings(),
      );
    let batch =
      switch (msg) {
      | WorkerServer.ClientMessage.Evaluate({ batch, _ })
      | WorkerServer.ClientMessage.EvaluateShared(_, { batch, _ }) => batch
      | WorkerServer.ClientMessage.ResetResponses => []
      };
    push({
      id,
      entries: List.length(batch),
      request,
      response: [],
    });
  });

let record_response = (id: int, resp: WorkerServer.ServerMessage.t): unit =>
  when_enabled(() => {
    let response =
      List.map(
        ~f=
          (e: WorkerServer.encoding) => {
            module M = (val WorkerServer.module_of_encoding(e));
            measure(
              ~encoding=e,
              ~encode=() => M.encode_response(resp),
              ~size=M.size_response,
              ~decode=M.decode_response,
            );
          },
        active_encodings(),
      );
    update(
      (r: record) => r.id == id,
      (r: record) =>
        {
          ...r,
          response,
        },
    );
  });
