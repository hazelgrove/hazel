let rec layers = function
  | AST.ParenExp e -> 1 + layers e
  | AST.Var _ -> 0
  | _ -> failwith "unexpected shape"

let rec length = function [] -> 0 | _ :: rest -> 1 + length rest

let rec bounced n =
  if n = 0 then Trampoline.Done 0
  else
    Trampoline.Bind
      ( Trampoline.Next (fun () -> bounced (n - 1)),
        fun n -> Trampoline.Done (n + 1) )

let run task n =
  let open Stdlib in
  let parse s =
    match Parser_work.parse (ref 0) s with
    | Ok t -> t
    | Error _ -> failwith "failed to parse"
  in
  let result =
    match task with
    | "layers" -> layers (parse (String.make n '(' ^ "x" ^ String.make n ')'))
    | "list" | "flat" -> (
        let s = "[" ^ String.concat "," (List.init n (fun _ -> "x")) ^ "]" in
        match parse s with
        | AST.ListExp xs -> if task = "flat" then List.length xs else length xs
        | _ -> failwith "expected list")
    | "bounce" -> Trampoline.run (bounced n)
    | _ -> failwith task
  in
  if result <> n then failwith "depth";
  Printf.printf "ok %s %d\n" task n
