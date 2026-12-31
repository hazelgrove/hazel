open Util;

/* A request identity must outlive Undo and be distinct across slides.
   Keep the non-serializable abort handles outside page snapshots. */
let next = ref(0);
let fresh = () => {
  next := next^ + 1;
  next^;
};
let handles: Hashtbl.t(int, API.streaming_handle) =
  Hashtbl.create((module Int));
let register = (seq, handle) => Hashtbl.set(handles, ~key=seq, ~data=handle);
let finish = seq => Hashtbl.remove(handles, seq);
let abort = seq =>
  switch (Hashtbl.find(handles, seq)) {
  | None => ()
  | Some(handle) =>
    finish(seq);
    handle.abort();
  };
