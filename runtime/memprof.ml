module Stat = struct
  module Counts = struct
    (* Contract for allocation size histograms, in-case of different
       implementation maybe hashtables? *)
    module type Sizes_interface = sig
      type t

      val zero : unit -> t
      val copy : t -> t
      val bump : t -> int -> unit
      val diff : t -> t -> t
      val to_string : t -> string
    end

    (* Fixed-size, log2-bucketed histogram: bucket 0 is size <= 1, bucket k
       (k >= 1) covers sizes in (2^(k-1), 2^k] *)
    module Log2_sizes : Sizes_interface = struct
      let num_buckets = 32

      type t = int array

      let zero () : t = Array.make num_buckets 0
      let copy (t : t) : t = Array.copy t

      let bucket_index (size : int) : int =
        if size <= 1
        then 0
        else (
          let rec log2_ceil n acc =
            if n <= 1 then acc else log2_ceil ((n + 1) / 2) (acc + 1)
          in
          min (log2_ceil size 0) (num_buckets - 1))
      ;;

      let bump (t : t) (size : int) =
        let i = bucket_index size in
        t.(i) <- t.(i) + 1
      ;;

      let diff (current : t) (smaller : t) : t =
        (* Requires both arrays to be same length c[i] = f(a[i], b[i]) *)
        Array.map2
          (fun curr_ele smaller_ele -> curr_ele - smaller_ele)
          current
          smaller
      ;;


      let bucket_label (k : int) : string =
        if k = 0
        then "1w"
        else Printf.sprintf "%d-%dw" ((1 lsl (k - 1)) + 1) (1 lsl k)
      ;;

      let to_string (t : t) : string =
        let parts = ref [] in
        for i = num_buckets - 1 downto 0 do
          if t.(i) <> 0
          then
            parts := Printf.sprintf "%s:%d" (bucket_label i) t.(i) :: !parts
        done;
        String.concat ", " !parts
      ;;
    end
      

    module Sizes = Log2_sizes

    type t =
      { mutable allocs : int
      ; mutable words : int
      ; sizes : Sizes.t
      }

    let zero () = { allocs = 0; words = 0; sizes = Sizes.zero () }

    let copy (c : t) : t =
      { allocs = c.allocs; words = c.words; sizes = Sizes.copy c.sizes }
    ;;

    let bump (c : t) (allocation : Gc.Memprof.allocation) =
      c.allocs <- c.allocs + 1;
      c.words <- c.words + allocation.size;
      Sizes.bump c.sizes allocation.size
    ;;

    let diff (current : t) (smaller : t) : t =
      { allocs = current.allocs - smaller.allocs
      ; words = current.words - smaller.words
      ; sizes = Sizes.diff current.sizes smaller.sizes
      }
    ;;
  end

  (* Read directly from the runtime's own counters *)
  module Gc_counters = struct
    type t =
      { peak_major_heap_words : int
      ; minor_collections : int
      ; major_collections : int
      }

    let snapshot () : t =
      let s = Gc.quick_stat () in
      { peak_major_heap_words = s.top_heap_words
      ; minor_collections = s.minor_collections
      ; major_collections = s.major_collections
      }
    ;;

    (* peak_major_heap_words is a running max, not a counter: subtracting
       gives a meaningless (usually 0) number, so the window's "diff"
       keeps the max as of its end. *)
    let diff (current : t) (smaller : t) : t =
      { peak_major_heap_words = current.peak_major_heap_words
      ; minor_collections =
          current.minor_collections - smaller.minor_collections
      ; major_collections =
          current.major_collections - smaller.major_collections
      }
    ;;
  end

  type t =
    { minor : Counts.t
    ; major : Counts.t
    ; gc : Gc_counters.t
    }

  let zero () =
    { minor = Counts.zero ()
    ; major = Counts.zero ()
    ; gc = Gc_counters.snapshot ()
    }
  ;;

  let diff (current : t) (smaller : t) : t =
    { minor = Counts.diff current.minor smaller.minor
    ; major = Counts.diff current.major smaller.major
    ; gc = Gc_counters.diff current.gc smaller.gc
    }
  ;;

  (* Additive counters only (see the .mli): peak_major_heap_words is a
     running max, so it reports through [summary_metrics] instead. *)
  let metrics (t : t) : (string * float) list =
    [ "minor_allocs", float_of_int t.minor.allocs
    ; "minor_words", float_of_int t.minor.words
    ; "major_allocs", float_of_int t.major.allocs
    ; "major_words", float_of_int t.major.words
    ; "minor_gcs", float_of_int t.gc.minor_collections
    ; "major_gcs", float_of_int t.gc.major_collections
    ]
  ;;

  let summary_metrics (t : t) : (string * float) list =
    [ "peak_heap_words", float_of_int t.gc.peak_major_heap_words ]
  ;;
end

type t =
  { memprof : Gc.Memprof.t option
  ; baseline_stats : Stat.t
  }

let active = ref false
let global_minor = ref (Stat.Counts.zero ())
let global_major = ref (Stat.Counts.zero ())
let print_stats = ref true
let set_print_stats b = print_stats := b

let alloc_minor_impl (allocation : Gc.Memprof.allocation) : unit option =
  Stat.Counts.bump !global_minor allocation;
  None
;;

let alloc_major_impl (allocation : Gc.Memprof.allocation) : unit option =
  Stat.Counts.bump !global_major allocation;
  None
;;

let current_stat () : Stat.t =
  { Stat.minor = Stat.Counts.copy !global_minor
  ; major = Stat.Counts.copy !global_major
  ; gc = Stat.Gc_counters.snapshot ()
  }
;;

let start_gc_tracker () : t =
  let current_stats = current_stat () in
  if not !active
  then (
    let tracker =
      { Gc.Memprof.null_tracker with
        alloc_minor = alloc_minor_impl
      ; alloc_major = alloc_major_impl
      }
    in
    active := true;
    { memprof = Some (Gc.Memprof.start ~sampling_rate:1.0 tracker)
    ; baseline_stats = current_stats
    })
  else { memprof = None; baseline_stats = current_stats }
;;

let stop_gc_tracker (input : t) : Stat.t =
  set_print_stats false;
  let { memprof = profiler; baseline_stats } = input in
  let final_stats = Stat.diff (current_stat ()) baseline_stats in
  if !print_stats
  then
    Printf.printf
      "[profile] minor allocations: %d (%d words) \n\
      \ minor\n\
      \     sizes: %s \n\
      \ major  allocations: %d (%d words) \n\
      \ major sizes: %s \n\n\
      \     major heap growth: %d  words \n\
      \ GC cycles: %d minor, %d major\n\
      \ %!"
      final_stats.minor.allocs
      final_stats.minor.words
      (Stat.Counts.Sizes.to_string final_stats.minor.sizes)
      final_stats.major.allocs
      final_stats.major.words
      (Stat.Counts.Sizes.to_string final_stats.major.sizes)
      final_stats.gc.peak_major_heap_words
      final_stats.gc.minor_collections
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
;;
