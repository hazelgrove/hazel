/* The evaluator advertises its own system integer range. A JS page may
   elaborate and step for a worker whose ints are narrower than its own. */
let maximum = ref(Int.max_value);
let max_value = () => maximum^;
let min_value = () => lnot(maximum^);
let set_max_value = max => {
  if (max <= 0 || max land (max + 1) != 0) {
    invalid_arg("Invalid evaluator integer range");
  };
  maximum := max;
};

let contains = n => n >= min_value() && n <= max_value();
let of_bigint = n => Util.Bigint.to_int(n) |> Option.filter(~f=contains);

/* An operation on host ints already wraps at the host word size. Keep
   just the evaluator's low bits and sign bit for local stepping. */
let wrap = n => {
  let max = max_value();
  max == Int.max_value ? n : (n land max) - (n land (max + 1));
};
