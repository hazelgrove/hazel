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

let mark_deferred = seq => Hashtbl.set(flights, ~key=seq, ~data=Deferred);

/* Stop can invalidate a timer before it fires. Otherwise the queued
   action still owns the request until History takes it. */
let deferred = (seq, callback) => {
  mark_deferred(seq);
  () =>
    if (live(seq)) {
      callback();
    };
};

let abort = seq =>
  switch (Hashtbl.find_and_remove(flights, seq)) {
  | None
  | Some(Deferred) => ()
  | Some(Stream(handle)) => handle.abort()
  };
