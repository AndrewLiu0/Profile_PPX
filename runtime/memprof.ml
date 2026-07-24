module Stat = struct
  module Counts = struct
    type t = { mutable allocs : int; mutable words : int }

    let zero () = { allocs = 0; words = 0 }
    let copy (c : t) : t = { allocs = c.allocs; words = c.words }

    let bump (c : t) (allocation : Gc.Memprof.allocation) =
      c.allocs <- c.allocs + 1;
      c.words <- c.words + allocation.size

    let diff (current : t) (smaller : t) : t =
      {
        allocs = current.allocs - smaller.allocs;
        words = current.allocs - smaller.allocs;
      }
  end

  type t = { minor : Counts.t; major : Counts.t }

  let copy (other : t) : t =
    { minor = Counts.copy other.minor; major = Counts.copy other.major }

  let zero () : t = { minor = Counts.zero (); major = Counts.zero () }

  let diff (current : t) (smaller : t) : t =
    {
      minor = Counts.diff current.minor smaller.minor;
      major = Counts.diff current.major smaller.major;
    }
end

type t = { memprof : Gc.Memprof.t option; baseline_stats : Stat.t }

let active = ref false

let global_stats =
  ref { Stat.minor = Stat.Counts.zero (); major = Stat.Counts.zero () }

let alloc_minor_impl (allocation : Gc.Memprof.allocation) : unit option =
  Stat.Counts.bump !global_stats.minor allocation;
  None

let alloc_major_impl (allocation : Gc.Memprof.allocation) : unit option =
  Stat.Counts.bump !global_stats.major allocation;
  None

let start_gc_tracker () : t =
  let current_stats = Stat.copy !global_stats in 
  if not !active then (
    let tracker =
      {
        Gc.Memprof.null_tracker with
        alloc_minor = alloc_minor_impl;
        alloc_major = alloc_major_impl;
      }
    in
    active := true;
    {
      memprof = Some (Gc.Memprof.start ~sampling_rate:1.0 tracker);
      baseline_stats = current_stats
    })
  else { memprof = None; baseline_stats = current_stats}

let stop_gc_tracker (input : t) : Stat.t =
  let { memprof = profiler; baseline_stats } = input in
  (match profiler with
  | None -> ()
  | Some tracker ->
      Printf.printf "[profile] minor allocations: %d (%d words)\n%!"
        !global_stats.minor.allocs !global_stats.minor.words;
      Gc.Memprof.stop ();
      Gc.Memprof.discard tracker;
      active := false;
      global_stats := Stat.zero ());
  Stat.diff !global_stats baseline_stats
