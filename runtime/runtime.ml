type t = {
  file : string;
  line : int;
  function_name : string;
  start_time : float;
  memory_prof: Memprof.t
}
(** Type definition subject to change *)
type t =
  { file : string
  ; line : int
  ; function_name : string
  ; start_time : float
  }

let initialize ~file ~line ~function_name : t =
  let start_time = Unix.gettimeofday () in
  let memory_prof = Memprof.start_gc_tracker() in 
  { file; line; function_name; start_time; memory_prof }

let finalize (runtime_data : t) =
  let _stats = Memprof.stop_gc_tracker runtime_data.memory_prof in 
  Printf.eprintf "[profile] %s (%s: %d): %.12fs\n%!" runtime_data.function_name
    runtime_data.file runtime_data.line
    (Unix.gettimeofday () -. runtime_data.start_time)
;;
