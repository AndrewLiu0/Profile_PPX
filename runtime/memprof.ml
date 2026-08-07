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
      val merge : t -> t -> t

      (** Non-empty buckets as [(label, count)], smallest first. Labels are
          opaque strings, so this stays implementation-agnostic: a
          hashtable version would return exact sizes as labels and satisfy
          the same signature. *)
      val to_buckets : t -> (string * int) list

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


      (* Histograms of the same shape add bucket-wise: summing a batch's
         worth of samples gives the distribution over all of them. *)
      let merge (a : t) (b : t) : t = Array.map2 ( + ) a b

      let bucket_label (k : int) : string =
        if k = 0
        then "1w"
        else Printf.sprintf "%d-%dw" ((1 lsl (k - 1)) + 1) (1 lsl k)
      ;;

      (* Descending loop with a prepend, so the result comes out ascending
         by bucket - the order a reader (and a chart) wants. *)
      let to_buckets (t : t) : (string * int) list =
        let acc = ref [] in
        for i = num_buckets - 1 downto 0 do
          if t.(i) <> 0 then acc := (bucket_label i, t.(i)) :: !acc
        done;
        !acc
      ;;

      let to_string (t : t) : string =
        to_buckets t
        |> List.map (fun (label, count) -> Printf.sprintf "%s:%d" label count)
        |> String.concat ", "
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
       gives a meaningless (usually 0) number, so the window's "diff" keeps
       the max as of its end. *)
    let diff (current : t) (smaller : t) : t =
      { peak_major_heap_words = current.peak_major_heap_words
      ; minor_collections =
          current.minor_collections - smaller.minor_collections
      ; major_collections =
          current.major_collections - smaller.major_collections
      }
    ;;
  end

  module Live = struct
    type t =
      { live_words : int
      ; live_allocs : int
      }

    let zero () = { live_words = 0; live_allocs = 0 }

    let diff (current : t) (smaller : t) : t =
      { live_words = current.live_words - smaller.live_words
      ; live_allocs = current.live_allocs - smaller.live_allocs
      }
    ;;
  end

  type t =
    { minor : Counts.t
    ; major : Counts.t
    ; gc : Gc_counters.t
    ; live : Live.t
    ; outstanding_by_site : (string * int) list
      (* per-site outstanding words as of this stat's capture - a LEVEL,
         not a window delta like every other field: [diff] carries the
         current snapshot through unchanged. Levels are the point: one
         per batch, and the slope of a site's level against cumulative
         runs is its per-call leak rate, which no single window can
         give. The site key is the symbolicated display string
         [Leak_report] uses, so consumers can match rows across the
         two. *)
    }

  let zero () =
    { minor = Counts.zero ()
    ; major = Counts.zero ()
    ; gc = Gc_counters.snapshot ()
    ; live = Live.zero ()
    ; outstanding_by_site = []
    }
  ;;

  let diff (current : t) (smaller : t) : t =
    { minor = Counts.diff current.minor smaller.minor
    ; major = Counts.diff current.major smaller.major
    ; gc = Gc_counters.diff current.gc smaller.gc
    ; live = Live.diff current.live smaller.live
    ; outstanding_by_site =
        (* a snapshot, not a counter: subtracting levels would turn a
           leak-rate series back into the windowed view it exists to
           escape *)
        current.outstanding_by_site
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
      (* Net, unlike every other row here: [live] counts births minus the
         deaths the GC has actually reported, so a batch that frees what it
         allocates contributes ~0 no matter how large its gross counts are.
         That is what makes it worth fitting - the regression solves
         [value = slope * runs], so this slope reads as words (and blocks)
         left behind per call: a leak rate. Additive in the sense the fit
         needs, since N calls each retaining W words leave ~N*W outstanding.
         Expect noise: a block already unreachable still counts as live
         until a collection observes it, so a nonzero slope is evidence of
         retention rather than proof of a leak. It also says nothing about
         which line is responsible - [Leak_report] answers that. *)
    ; "live_words", float_of_int t.live.live_words
    ; "live_allocs", float_of_int t.live.live_allocs
    ]
  ;;

  let to_string (t : t) : string =
    Printf.sprintf
      "minor allocations: %d (%d words) \n\
      \ minor\n\
      \     sizes: %s \n\
      \ major  allocations: %d (%d words) \n\
      \ major sizes: %s \n\n\
      \     major heap growth: %d  words \n\
      \ GC cycles: %d minor, %d major\n\
      \ live: %d allocations (%d words) not yet proven dead\n"
      t.minor.allocs
      t.minor.words
      (Counts.Sizes.to_string t.minor.sizes)
      t.major.allocs
      t.major.words
      (Counts.Sizes.to_string t.major.sizes)
      t.gc.peak_major_heap_words
      t.gc.minor_collections
      t.gc.major_collections
      t.live.live_allocs
      t.live.live_words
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
let global_minor_counts = ref (Stat.Counts.zero ())
let global_major_counts = ref (Stat.Counts.zero ())
let global_live_words = ref 0
let global_live_allocs = ref 0

(* The tag carried by a tracked block from birth to death: its size (to undo
   at dealloc time) plus the call site that allocated it. Field is named
   [site] here (fine, namespaced under Tag); local variables that hold one
   are named [call_site]/[call_site_opt] below specifically to avoid
   colliding with this field name in the same scope. *)
module Tag = struct
  type t =
    { size : int
    ; site : Printexc.raw_backtrace_entry option
    }
end

(* Everything under runtime/ is profiling/benchmarking infrastructure
   (memprof.ml itself, benchmark.ml's batching loop, etc.) - never the
   program actually being profiled. Their bookkeeping allocations are real,
   sampled allocations, but showing them in the leak report would describe
   the profiler observing itself instead of the profiled program. *)
let infrastructure_source_prefix = "runtime/"

(* True if [filename] looks like one of our own project files rather than a
   stdlib one or this profiler's own infrastructure. Every file this project
   compiles lives at least one directory below the project root
   (demo/demo.ml, runtime/memprof.ml, lib/x/src/...), so dune passes the
   compiler a path containing '/'; the installed stdlib is compiled with bare
   filenames (array.ml, buffer.ml, camlinternalFormat.ml - confirmed by
   inspecting real leak-report output), so this is a real distinguishing
   signal rather than a guess. *)
let is_own_source_file (filename : string) : bool =
  String.contains filename '/'
  && not (String.starts_with ~prefix:infrastructure_source_prefix filename)
;;

(* [entries.(0)] is the innermost frame - the exact instruction that
   allocated - which is frequently inside a stdlib function written in OCaml
   (e.g. [Array.init]'s internal loop lands in array.ml, not the caller's own
   line). Walk outward through entries.(1), entries.(2), ... until finding
   the first frame that resolves to one of our own source files, so different
   callers of the same stdlib function are attributed separately instead of
   collapsing into one shared library-internal bucket.

   This walk pays real symbolication cost on the sampling hot path - the
   thing call_site_to_string's laziness was built to avoid - because the site
   key must be fixed once, at alloc time, so the matching dealloc can find
   the same entry; there's no way to defer "which frame is the real call
   site" to print time the way pretty-printing it is deferred. *)
(* True when any of the entry's slots sits in the profiler's own
   runtime/ - the frames [is_own_source_file] refuses to claim. *)
let is_infrastructure_entry entry =
  match Printexc.backtrace_slots_of_raw_entry entry with
  | None -> false
  | Some slots ->
    Array.exists
      (fun slot ->
        match Printexc.Slot.location slot with
        | Some loc ->
          String.starts_with
            ~prefix:infrastructure_source_prefix
            loc.filename
        | None -> false)
      slots
;;

let call_site_of (allocation : Gc.Memprof.allocation)
  : Printexc.raw_backtrace_entry option
  =
  let entries = Printexc.raw_backtrace_entries allocation.callstack in
  (* Walking outward, whichever comes first decides the allocation's
     owner. A frame of the profiled program -> attribute there. An
     infrastructure frame FIRST -> this is the harness's own allocation
     (e.g. [Benchmark.analysis] boxing its batch timestamps inside the
     tracked window, still reachable at the moment the ledger freezes,
     dead microseconds later) -> attribute nowhere, rather than billing
     ~3 phantom words per bracket to whatever caller line sits outside
     runtime/ in the backtrace. Without this rule every profiled
     function grew a small fake leak ledger. *)
  let rec first_owner i =
    if i >= Array.length entries
    then None
    else (
      match Printexc.backtrace_slots_of_raw_entry entries.(i) with
      | Some slots
        when Array.exists
               (fun slot ->
                 match Printexc.Slot.location slot with
                 | Some loc -> is_own_source_file loc.filename
                 | None -> false)
               slots ->
        Some entries.(i)
      | Some _ | None ->
        if is_infrastructure_entry entries.(i)
        then None
        else first_owner (i + 1))
  in
  first_owner 0
;;

(* Whole-program, per-call-site tracking of what's still outstanding -
   deliberately NOT part of Stat.t and NOT reset in stop_gc_tracker (unlike
   global_live_words/global_live_allocs below, which ARE reset per bracket).
   Named "outstanding", not "live", specifically to avoid looking like the
   same counter as Stat.Live/global_live_words: this one answers "across the
   whole program's life so far, which call site is cumulatively responsible
   for the most still-outstanding memory" - a genuinely different,
   never-reset question. This is the actual leak-detector; Stat.live is just
   the per-call observation. *)
module Site_stats = struct
  type t =
    { mutable outstanding_words : int
    ; mutable outstanding_allocs : int
    }
end

let outstanding_by_site
  : (Printexc.raw_backtrace_entry, Site_stats.t) Hashtbl.t
  =
  Hashtbl.create 97
;;

let bump_site
  (call_site : Printexc.raw_backtrace_entry)
  ~(words : int)
  ~(allocs : int)
  =
  match Hashtbl.find_opt outstanding_by_site call_site with
  | Some entry ->
    entry.outstanding_words <- entry.outstanding_words + words;
    entry.outstanding_allocs <- entry.outstanding_allocs + allocs
  | None ->
    Hashtbl.add
      outstanding_by_site
      call_site
      { Site_stats.outstanding_words = words; outstanding_allocs = allocs }
;;

let alloc_minor_impl (allocation : Gc.Memprof.allocation) : Tag.t option =
  Stat.Counts.bump !global_minor_counts allocation;
  global_live_words := !global_live_words + allocation.size;
  incr global_live_allocs;
  let call_site_opt = call_site_of allocation in
  (match call_site_opt with
   | None -> ()
   | Some call_site -> bump_site call_site ~words:allocation.size ~allocs:1);
  Some { Tag.size = allocation.size; site = call_site_opt }
;;

let alloc_major_impl (allocation : Gc.Memprof.allocation) : Tag.t option =
  Stat.Counts.bump !global_major_counts allocation;
  global_live_words := !global_live_words + allocation.size;
  incr global_live_allocs;
  let call_site_opt = call_site_of allocation in
  (match call_site_opt with
   | None -> ()
   | Some call_site -> bump_site call_site ~words:allocation.size ~allocs:1);
  Some { Tag.size = allocation.size; site = call_site_opt }
;;

(* a relocation (minor heap -> major heap) - pass the whole tag through
   unchanged, same reasoning as before, just a richer tag now. *)
let promote_impl (block_tag : Tag.t) : Tag.t option = Some block_tag

(* A block's death is a death regardless of which heap it died in *)
let dealloc_impl (block_tag : Tag.t) : unit =
  global_live_words := !global_live_words - block_tag.size;
  decr global_live_allocs;
  match block_tag.site with
  | None -> ()
  | Some call_site ->
    (match Hashtbl.find_opt outstanding_by_site call_site with
     | Some entry ->
       entry.outstanding_words <- entry.outstanding_words - block_tag.size;
       entry.outstanding_allocs <- entry.outstanding_allocs - 1
     | None -> ())
;;

(* Symbolication is deliberately lazy: only ever called once per distinct
   call site, when print_leak_report runs - never on the sampling hot path.

   One raw_backtrace_entry can resolve to several slots, not just one: when
   the compiler inlines a call (e.g. Array.init's internals into its caller),
   the two source locations collapse into a single entry, and
   [backtrace_slots_of_raw_entry] returns both as separate slots - innermost
   (where the allocation instruction itself sits, often a stdlib file) first,
   outermost (the actual caller) later. Prefer the first slot in one of our
   own source files, since that's the line a reader actually wrote; only
   fall back to the innermost slot with any debug info (the old behavior) if
   none of them are ours - e.g. a call site that never leaves the stdlib. *)
(* A call site's resolved source position, kept as components rather than
   only as the formatted string [call_site_to_string] builds from them.
   Consumers that need to match on file or line - the JSON export, and any
   UI grouping leak entries by file the way it groups shelves into walls -
   would otherwise have to parse that display string back apart. *)
module Site_location = struct
  type t =
    { file : string
    ; line : int
    ; function_name : string
    }
end

let call_site_location (site : Printexc.raw_backtrace_entry) : Site_location.t option =
  match Printexc.backtrace_slots_of_raw_entry site with
  | None -> None
  | Some slots ->
    let describe i =
      match Printexc.Slot.location slots.(i) with
      | None -> None
      | Some loc ->
        let name =
          match Printexc.Slot.name slots.(i) with Some n -> n | None -> "?"
        in
        Some
          { Site_location.file = loc.filename
          ; line = loc.line_number
          ; function_name = name
          }
    in
    let rec find_own i =
      if i >= Array.length slots
      then None
      else (
        match Printexc.Slot.location slots.(i) with
        | Some loc when is_own_source_file loc.filename -> describe i
        | Some _ | None -> find_own (i + 1))
    in
    let rec find_any i =
      if i >= Array.length slots
      then None
      else (
        match describe i with
        | Some l -> Some l
        | None -> find_any (i + 1))
    in
    (match find_own 0 with
     | Some l -> Some l
     | None -> find_any 0)
;;

(* Note this collapses what used to be two distinct fallback strings
   ("<no debug info>" when the entry had no slots at all, "<unknown
   location>" when it had slots but none carried a location) into one:
   both mean the same thing to a reader, and keeping them apart would mean
   symbolicating twice just to tell which flavour of unresolved it was. *)
let call_site_to_string (site : Printexc.raw_backtrace_entry) : string =
  match call_site_location site with
  | None -> "<unknown location>"
  | Some l -> Printf.sprintf "%s:%d (%s)" l.file l.line l.function_name
;;

(* Defined here rather than beside [Stat] because it symbolicates: the
   per-site levels are keyed by display string so they line up with
   [Leak_report]'s rows. Only ever called outside a tracker bracket
   ([start_gc_tracker] before starting, [stop_gc_tracker] after
   discarding), so neither the allocation nor the symbolication cost is
   sampled as the profiled function's work. *)
let current_stat () : Stat.t =
  let site_levels =
    (* merged by display string, same reasoning as [Leak_report.create]:
       distinct raw entries can resolve to one location, and a consumer
       looking a site up by name must see one summed row, not the first
       of several *)
    let merged : (string, int) Hashtbl.t = Hashtbl.create 97 in
    Hashtbl.iter
      (fun site (entry : Site_stats.t) ->
        match entry.outstanding_words with
        | 0 -> ()
        | words ->
          let key = call_site_to_string site in
          (match Hashtbl.find_opt merged key with
           | None -> Hashtbl.add merged key words
           | Some existing -> Hashtbl.replace merged key (existing + words)))
      outstanding_by_site;
    Hashtbl.fold (fun site words acc -> (site, words) :: acc) merged []
  in
  { Stat.minor = Stat.Counts.copy !global_minor_counts
  ; major = Stat.Counts.copy !global_major_counts
  ; gc = Stat.Gc_counters.snapshot ()
  ; live =
      { Stat.Live.live_words = !global_live_words
      ; live_allocs = !global_live_allocs
      }
  ; outstanding_by_site = site_levels
  }
;;

(* Structured leak-report data, kept separate from how it's displayed: a
   list of already-symbolicated entries, sorted by outstanding words
   descending. [to_string] is one way to read it (today's console/demo use);
   a future UI component reads [Entry.t]/[t] directly instead of parsing
   printed text. *)
module Leak_report = struct
  module Entry = struct
    type t =
      { call_site : string (* formatted for display *)
      ; location : Site_location.t option
        (* the same position in parts, for consumers that group by file or
           line; [None] when the site could not be symbolicated at all, the
           case [call_site] renders as "<unknown location>" *)
      ; outstanding_allocs : int
      ; outstanding_words : int
      }
  end

  type t = Entry.t list

  (* Merged by symbolicated location, not by raw backtrace entry: several
     distinct raw entries can resolve to the same source location (different
     call paths reaching one line, or inlining collapsing frames), and
     emitting them as separate rows splits one site's totals across
     duplicate lines. That is not merely cosmetic: anything keying off the
     displayed location - comparing two snapshots to see how a site grew,
     say - would otherwise see one site twice per snapshot and read the
     second row as a sudden shrink. *)
  let create () : t =
    let merged : (string, Entry.t) Hashtbl.t = Hashtbl.create 97 in
    Hashtbl.iter
      (fun call_site (entry : Site_stats.t) ->
        if entry.outstanding_words <> 0 || entry.outstanding_allocs <> 0
        then (
          let location = call_site_to_string call_site in
          match Hashtbl.find_opt merged location with
          | None ->
            Hashtbl.add
              merged
              location
              { Entry.call_site = location
              ; location = call_site_location call_site
              ; outstanding_allocs = entry.outstanding_allocs
              ; outstanding_words = entry.outstanding_words
              }
          | Some existing ->
            Hashtbl.replace
              merged
              location
              { existing with
                Entry.outstanding_allocs =
                  existing.outstanding_allocs + entry.outstanding_allocs
              ; outstanding_words =
                  existing.outstanding_words + entry.outstanding_words
              }))
      outstanding_by_site;
    let entries = Hashtbl.fold (fun _ entry acc -> entry :: acc) merged [] in
    List.sort
      (fun (a : Entry.t) (b : Entry.t) ->
        Int.compare b.outstanding_words a.outstanding_words)
      entries
  ;;

  (* What a window of execution left behind, by call site: [current] minus
     [baseline], keeping only sites that grew.

     The table this reads is global and never reset, but every mutation to
     it happens inside a start/stop bracket - [bump_site] runs only from the
     tracker callbacks, and a tracker only exists between those calls - so
     the running totals decompose exactly into per-window deltas. Bracketing
     a snapshot around one [let%profile] call therefore attributes retention
     to the binding that caused it, and summing every window's delta returns
     the whole-program total.

     Sites that shrank or held steady are dropped rather than reported
     negative: the question here is what this window retained, and a
     decrease means it collected blocks an earlier window had allocated,
     which is not this window's doing. *)
  let diff ~(baseline : t) ~(current : t) : t =
    let before : (string, Entry.t) Hashtbl.t = Hashtbl.create 97 in
    List.iter (fun (e : Entry.t) -> Hashtbl.replace before e.call_site e) baseline;
    let grown =
      List.filter_map
        (fun (e : Entry.t) ->
          let was_allocs, was_words =
            match Hashtbl.find_opt before e.call_site with
            | None -> 0, 0
            | Some (b : Entry.t) -> b.outstanding_allocs, b.outstanding_words
          in
          let allocs = e.outstanding_allocs - was_allocs in
          let words = e.outstanding_words - was_words in
          if allocs > 0 || words > 0
          then Some { e with Entry.outstanding_allocs = allocs; outstanding_words = words }
          else None)
        current
    in
    List.sort
      (fun (a : Entry.t) (b : Entry.t) -> Int.compare b.outstanding_words a.outstanding_words)
      grown
  ;;

  let to_string (t : t) : string =
    let buf = Buffer.create 256 in
    Buffer.add_string
      buf
      "[profile] leak report - live allocations by call site (whole program)\n";
    List.iter
      (fun (e : Entry.t) ->
        Buffer.add_string
          buf
          (Printf.sprintf
             "  %-50s %8d allocs %10d words\n"
             e.call_site
             e.outstanding_allocs
             e.outstanding_words))
      t;
    Buffer.contents buf
  ;;
end

let start_gc_tracker () : t =
  let current_stats = current_stat () in
  if not !active
  then (
    let tracker =
      { Gc.Memprof.alloc_minor = alloc_minor_impl
      ; alloc_major = alloc_major_impl
      ; promote = promote_impl
      ; dealloc_minor = dealloc_impl
      ; dealloc_major = dealloc_impl
      }
    in
    active := true;
    (* callstack_size defaults to max_int (the whole stack) if unspecified.
       call_site_of now walks outward from the innermost frame looking for
       the first one in our own source, so it genuinely needs the full
       backtrace available, not just the top couple of frames - left at the
       default deliberately, rather than an arbitrary cap that could hide a
       call site buried behind several stdlib combinator layers. *)
    { memprof = Some (Gc.Memprof.start ~sampling_rate:1.0 tracker)
    ; baseline_stats = current_stats
    })
  else { memprof = None; baseline_stats = current_stats }
;;

let stop_gc_tracker (input : t) : Stat.t =
  let { memprof = profiler; baseline_stats } = input in
  (* Deactivate the tracker BEFORE computing anything below. current_stat
     ()'s own bookkeeping (Gc.quick_stat (), the Sizes.copy array copies)
     allocates - and until this moved above it, it ran while this exact
     tracker was still active, sampling its own bookkeeping as if it were the
     profiled function's work. Confirmed by measurement: every bracket added
     ~314 words of self-observation (most of it building the printed report
     this function used to produce itself), landing (after walking past
     runtime/'s own frames) on whichever call site sat just outside runtime/
     in the backtrace - entirely unrelated to what the profiled function
     itself allocated. Discarding first, before any of that bookkeeping runs,
     removes the self-observation at the source instead of filtering it out
     after the fact. *)
  (match profiler with
   | Some tracker ->
     (* Observe every pending death BEFORE the ledger freezes. [discard]
        makes this tracker's callbacks never fire again, so any block
        that is garbage-in-principle but not yet collected when the
        bracket closes would stay "outstanding" forever - and since a
        short batch rarely contains a natural collection, every bracket
        ratcheted every site's level up by its uncollected garbage:
        every chart rose, every program appeared to leak. A minor
        collection alone was tried first and only half-worked - bigger
        batches trigger natural minor GCs mid-run that PROMOTE transient
        data, which then dies as major-heap garbage a minor flush cannot
        see, so garbage-heavy functions kept their phantom rates.

        The full collection changes what "outstanding" means, from "not
        yet observed dead" (an artifact of collection timing) to "still
        REACHABLE at the bracket's end" (the thing a leak actually is).
        It runs after the caller's timer stopped ([Benchmark.analysis]
        takes [end_time] before calling here) and collection allocates
        nothing, so neither timing nor counts are polluted; the visible
        traces are gc-cycle counters gaining a constant per bracket
        (the fits' intercept absorbs it) and the real cost of walking
        the heap once per sample bracket - the price of an exact
        answer, paid outside the measured window. *)
     Gc.full_major ();
     Gc.Memprof.stop ();
     Gc.Memprof.discard tracker
   | None -> ());
  let final_stats = Stat.diff (current_stat ()) baseline_stats in
  (match profiler with
   | None -> ()
   | Some _ ->
     active := false;
     global_minor_counts := Stat.Counts.zero ();
     global_major_counts := Stat.Counts.zero ();
     global_live_words := 0;
     global_live_allocs := 0);
  final_stats
;;
