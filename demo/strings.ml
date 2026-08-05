(* A second profiled file: its bindings record under demo/strings.ml, so the
   trace grows a second wall and the room's passages have somewhere to go.
   String/list workloads to contrast with demo.ml's numeric ones. *)

let%profile join_words n = String.concat ", " (List.init n string_of_int)
let%profile rev_range n = List.rev (List.init n Fun.id)

let%profile explode_implode s =
  String.init (String.length s) (fun i ->
    String.get s (String.length s - 1 - i))
;;
