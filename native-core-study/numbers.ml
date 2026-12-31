let show z = Bigint.to_string z
let optional f = function Some a -> f a | None -> "None"
let bits x =
  if Float.is_nan x then "NaN"
  else sprintf "%016Lx" (FloatUtil.bits x)
let row cols = print_endline (String.concat ~sep:"\t" cols)
let attempt f = try f () with
  | Failure _ -> "Failure" | Invalid_argument _ -> "Invalid_argument"
  | Division_by_zero -> "Division_by_zero"

let bigint a b =
  let x, y = Bigint.of_string a, Bigint.of_string b in
  row [show x; show y; attempt (fun () -> show Bigint.(x / y));
       attempt (fun () -> show (Bigint.rem x y));
       attempt (fun () -> show Bigint.(x % y));
       bits (Bigint.to_float x);
       optional Int.to_string (Bigint.to_int x);
       Bool.to_string (Bigint.(x < y)); Bool.to_string Poly.(x < y)]

let fp raw text =
  let f = Int64.float_of_bits (Int64.of_string ("0x" ^ raw)) in
  let printed = attempt (fun () -> Atom.string_of_float f) in
  let read s = optional bits (float_of_string_opt s) in
  let bigint = if Float.is_finite f then attempt (fun () -> show (Bigint.of_float f)) else "guard" in
  row [bits f; printed; read printed; read text; bigint;
       attempt (fun () -> Int.to_string (int_of_float f));
       bits (HazelFloat.round f); bits (Float.round_down f); bits (Float.round_up f);
       bits (HazelFloat.min f 0.); bits (HazelFloat.max f 0.);
       Bool.to_string Float.(f = f)]

let math text =
  let x = float_of_string text in
  row (List.map [Float.exp; Float.log; Float.log10; Float.sqrt;
                 Float.sin; Float.cos; Float.tan; Float.asin; Float.acos; Float.atan;
                 (fun v -> Float.abs v ** 1.125)]
         ~f:(fun fn -> bits (fn x)))

let machine () =
  let module R = Stdlib.Random.State in
  let rng = R.make [|2320|] in
  let default = attempt (fun () -> ignore (Ids.minter () () : Ids.t); "ok") in
  let next =
    try
      let f = Ids.minter ~lo:1073741822 ~hi:1 () in
      fun () -> String.prefix (Uuidm.to_string (f ())) 18
    with Invalid_argument s -> fun () -> s
  in
  printf "int_size=%d min=%d max=%d after_max=%d default_minter=%s\n"
    Stdlib.Sys.int_size Int.min_value Int.max_value (Int.max_value + 1) default;
  for _ = 1 to 10000 do
    let n = R.bits rng in
    let a,b,c = Lanes.of_int n in
    let key = Int.to_string n in
    let id = Ids.derive ~salt:"pad1" (Ids.mk_str key) in
    let prefix = next () in
    row (List.map [n;a;b;c;String.hash key;Hashtbl.hash (n,key);
                   Hashtbl.hash_param 64 256 (2,key,[key;key]); Ids.hash id] ~f:Int.to_string @ [Uuidm.to_string id; prefix])
  done
