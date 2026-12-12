/* (^ticket(1006), the profile branch only) what one page load spends in the type check and in parsing text: each
   call that missed Statics' own cache, with its time and size, and each text parse, with its time, its length and a
   hash of its text, so the load profile can tell a repeated check or parse from a new one. Read as
   globalThis.hazelLoadCounts. */
open Js_of_ocaml;

let now = (): float => Js.Unsafe.js_expr("performance.now()");

let entries: ref(list((string, float, float, int, int))) = ref([]);

let publish = () => {
  let arr =
    Js.array(
      Array.of_list(
        List.rev_map(
          ((kind, t0, ms, size, hash)) =>
            Js.Unsafe.obj([|
              ("kind", Js.Unsafe.inject(Js.string(kind))),
              ("t", Js.Unsafe.inject(t0)),
              ("ms", Js.Unsafe.inject(ms)),
              ("size", Js.Unsafe.inject(size)),
              ("hash", Js.Unsafe.inject(hash)),
            |]),
          entries^,
        ),
      ),
    );
  Js.Unsafe.set(Js.Unsafe.global, "hazelLoadCounts", arr);
};

let record = (kind, t0, size, hash) => {
  let t1 = now();
  if (List.length(entries^) < 5000) {
    entries := [(kind, t0, t1 -. t0, size, hash), ...entries^];
    publish();
  };
};
