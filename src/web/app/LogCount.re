/* Cached log entry count to avoid async queries on every render */

let count = ref(0);

let get = (): int => count^;

let notify = ref(() => ());
let on_change = callback => notify := callback;

let set = (n: int): unit =>
  if (n != count^) {
    count := n;
    notify^();
  };

let increment = () => set(count^ + 1);
let clear = () => set(0);
