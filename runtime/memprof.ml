type t = Gc.Memprof.t option


module Stat = struct
  module Counts = struct
    type t = { mutable allocs : int; mutable words : int }

    let zero () = { allocs = 0; words = 0 }
    let copy (c : t) : t = { allocs = c.allocs; words = c.words }

    let bump (c : t) (allocation : Gc.Memprof.allocation) =
      c.allocs <- c.allocs + 1;
      c.words <- c.words + allocation.size
  end

  type t = { minor : Counts.t; major : Counts.t }

  let copy (other : t) : t =
    { minor = Counts.copy other.minor; major = Counts.copy other.major }

  let zero () : t = 
    {minor = Counts.zero () ; major = Counts.zero ()}
end

let count = ref 0
let global_stats = ref
  { Stat.minor = Stat.Counts.zero (); major = Stat.Counts.zero () }

let alloc_minor_impl (allocation : Gc.Memprof.allocation) : unit option =
  Stat.Counts.bump !global_stats.minor allocation;
  None

let alloc_major_impl (allocation : Gc.Memprof.allocation) : unit option =
  Stat.Counts.bump !global_stats.major allocation;
  None

let start_gc_tracker () =
  count := !count + 1;
  if !count == 1 then
    let tracker =
      {
        Gc.Memprof.null_tracker with
        alloc_minor = alloc_minor_impl;
        alloc_major = alloc_major_impl;
      }
    in
    Some (Gc.Memprof.start ~sampling_rate:1.0 tracker)
  else None

let stop_gc_tracker (profiler : t) : Stat.t =
  count := !count - 1;
  let copy = Stat.copy !global_stats in 
  (match profiler with
  | None -> ()
  | Some tracker ->
      Printf.printf "[profile] minor allocations: %d (%d words)\n%!"
        !global_stats.minor.allocs !global_stats.minor.words;
      Gc.Memprof.stop ();
      Gc.Memprof.discard tracker;
      global_stats := Stat.zero ()
      );
  copy
