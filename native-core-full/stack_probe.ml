let () =
  Depth.run Stdlib.Sys.argv.(1) (Int.of_string Stdlib.Sys.argv.(2))
