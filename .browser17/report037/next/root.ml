(* Fixed flat scope diagnostic. No timing. Only the oracle walks the result. *)
open Adapton
type answer = Leaf of int * string * int | Pair of answer * answer | Empty
let run n count =
  reset ();
  let name = Symbol.nat in
  let src = Array.init n (fun i -> if i=0 then "a" else if i=1 then "a0" else "b") in
  let cells = Array.mapi (fun i v -> cell (name i) v) src in
  let users = Array.make n false in
  for j=1 to count do users.(j*n/count-1) <- true done;
  let leaves = ref 0 and joins = ref 0 in
  let leaf i =
    incr leaves;
    let v = get cells.(i) in
    (* Only the first two positions may bind a in this fixture. *)
    let target = if not users.(i) then -1 else if get cells.(1)="a" then 1
      else if get cells.(0)="a" then 0 else -1 in
    Leaf(i,v,target)
  in
  let root = Reduction.make ~name:(Symbol.text "answers") ~empty:Empty ~leaf
    ~combine:(fun l r -> incr joins; Pair(l,r)) (Array.init n (fun i -> name i,i)) in
  let check tree =
    let pos = ref 0 and last = ref (-1) in
    let rec visit = function
      | Empty -> assert false
      | Pair(l,r) -> visit l; visit r
      | Leaf(i,v,t) ->
        assert(i= !pos && v=src.(i) && t=(if users.(i) then !last else -1));
        if v="a" then last:=i;
        incr pos
    in visit tree; assert(!pos=n)
  in
  check (Reduction.run root);
  assert(!leaves=n && !joins=n-1);
  Stdlib.List.iter (fun (i,v) ->
    leaves:=0; joins:=0; reset_stats ();
    put cells.(i) v;
    let result=Reduction.run root in
    let s=stats () in
    src.(i)<-v; check result;
    assert(!leaves<=count+1 && s.puts=1);
    Printf.printf "%d,%d,%d,%s,%d,%d,%d,%d,%d\n" n count i v !leaves !joins s.forces s.readers_scanned s.repair_checks
  ) [1,"a";0,"z";1,"ax";0,"a";1,"a";1,"a0";1,"a0"]
let () =
  print_endline "size,users,index,value,leaves,joins,forces,readers,checks";
  Stdlib.List.iter (fun n -> run n 1; run n 50) [400;1600;6400]
