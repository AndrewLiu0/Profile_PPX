(* The light smoke test: one fast binding, one quick trace.
   PROFILE_TRACE=$PWD/babel_trace.json dune exec demo/light.exe *)

let%profile fast_sum a b = a + b

let () = Printf.printf "fast_sum = %d\n" (fast_sum 2 3)
