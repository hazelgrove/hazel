open Util;

/* A request identity must outlive Undo and be distinct across slides.
   Keep the non-serializable abort handles outside page snapshots. */
let next = ref(0);
let fresh = () => {
  next := next^ + 1;
  next^;
};
type work =
  | Stream(API.streaming_handle)
  | Deferred;

let flights: Hashtbl.t(int, work) = Hashtbl.create((module Int));
let register = (seq, handle) =>
  Hashtbl.set(flights, ~key=seq, ~data=Stream(handle));
let live = seq => Hashtbl.mem(flights, seq);
let finish = seq => Hashtbl.remove(flights, seq);

/* A timer owns the request during dispatch and retry gaps. Stop can
   invalidate the callback before the browser runs it. */
let deferred = (seq, callback) => {
  Hashtbl.set(flights, ~key=seq, ~data=Deferred);
  () =>
    if (live(seq)) {
      finish(seq);
      callback();
    };
};

let abort = seq =>
  switch (Hashtbl.find_and_remove(flights, seq)) {
  | None
  | Some(Deferred) => ()
  | Some(Stream(handle)) => handle.abort()
  };
