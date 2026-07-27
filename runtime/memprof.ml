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
        words = current.words - smaller.words;
      }
  end

  (* Read directly from the runtime's own counters *)
  module Gc_counters = struct
    type t = {
      peak_major_heap_words : int;
      minor_collections : int;
      major_collections : int;
    }

    let snapshot () : t =
      let s = Gc.quick_stat () in
      {
        peak_major_heap_words = s.top_heap_words;
        minor_collections = s.minor_collections;
        major_collections = s.major_collections;
      }

    (* peak_major_heap_words is a running max, diff is usually 0 *)
    let diff (current : t) (smaller : t) : t =
      {
        peak_major_heap_words =
          current.peak_major_heap_words - smaller.peak_major_heap_words;
        minor_collections =
          current.minor_collections - smaller.minor_collections;
        major_collections =
          current.major_collections - smaller.major_collections;
      }
  end

  type t = { minor : Counts.t; major : Counts.t; gc : Gc_counters.t }

  let diff (current : t) (smaller : t) : t =
    {
      minor = Counts.diff current.minor smaller.minor;
      major = Counts.diff current.major smaller.major;
      gc = Gc_counters.diff current.gc smaller.gc;
    }
end

type t = { memprof : Gc.Memprof.t option; baseline_stats : Stat.t }

let active = ref false
let global_minor = ref (Stat.Counts.zero ())
let global_major = ref (Stat.Counts.zero ())

let alloc_minor_impl (allocation : Gc.Memprof.allocation) : unit option =
  Stat.Counts.bump !global_minor allocation;
  None

let alloc_major_impl (allocation : Gc.Memprof.allocation) : unit option =
  Stat.Counts.bump !global_major allocation;
  None

let current_stat () : Stat.t =
  {
    Stat.minor = Stat.Counts.copy !global_minor;
    major = Stat.Counts.copy !global_major;
    gc = Stat.Gc_counters.snapshot ();
  }

let start_gc_tracker () : t =
  let current_stats = current_stat () in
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
      baseline_stats = current_stats;
    })
  else { memprof = None; baseline_stats = current_stats }

let stop_gc_tracker (input : t) : Stat.t =
  let { memprof = profiler; baseline_stats } = input in
  let final_stats = Stat.diff (current_stat ()) baseline_stats in
  Printf.printf
    "[profile] minor allocations: %d (%d words) | major heap growth: %d \
     words | GC cycles: %d minor, %d major\n\
     %!"
    final_stats.minor.allocs final_stats.minor.words
    final_stats.gc.peak_major_heap_words final_stats.gc.minor_collections
    final_stats.gc.major_collections;
  (match profiler with
  | None -> ()
  | Some tracker ->
      Gc.Memprof.stop ();
      Gc.Memprof.discard tracker;
      active := false;
      global_minor := Stat.Counts.zero ();
      global_major := Stat.Counts.zero ());
  final_stats
