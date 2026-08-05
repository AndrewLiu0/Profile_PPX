module Stat : sig
  module Counts : sig
    (** Allocation-size histogram. Kept opaque - deliberately swappable
        implementation (log2-bucketed today, could be a hashtable later) - so
        only [to_string] is exposed, not the underlying buckets. *)
    module Sizes : sig
      type t

      val to_string : t -> string
    end

    type t =
      { mutable allocs : int
      ; mutable words : int
      ; sizes : Sizes.t
      }
  end

  module Gc_counters : sig
    type t =
      { peak_major_heap_words : int
      (** A running max: usually 0 when diffed. *)
      ; minor_collections : int
      ; major_collections : int
      }
  end

  module Live : sig
    type t =
      { live_words : int
      (** Allocated but not yet observed dead - not the same as reachable. *)
      ; live_allocs : int
      }
  end

  type t =
    { minor : Counts.t
    ; major : Counts.t
    ; gc : Gc_counters.t
    ; live : Live.t
    }

  val zero : unit -> t

  (** The profiler's additive counters, as [(name, value)] rows. This list is
      the single point of extension: a counter added here flows into the
      per-call regression, the printed report and the JSON export without
      touching [Measurement].

      Only counters that accumulate per call belong here — the regression
      fits [value = slope * runs], so running maxima like
      [peak_major_heap_words] would produce a meaningless slope and go in
      [summary_metrics] instead. *)
  val metrics : t -> (string * float) list

  (** Human-readable rendering of one bracket's counts ([minor]/[major]
      allocations and their size histograms, GC cycle counts, [live]
      allocations not yet proven dead). {!stop_gc_tracker} never prints - it
      just returns a [Stat.t] - so a caller renders it with this, however and
      whenever it likes (a console line today, structured data for a future
      UI, or not at all). *)
  val to_string : t -> string

  (** The stats no regression fits, as [(name, value)] rows: values that
      summarize a window rather than accumulate over calls. Today that is
      ["peak_heap_words"] — the process's peak major-heap size as of the
      window's end (the GC reports it as a running max, so it cannot be
      windowed). Aggregate across samples with max, never sum; new
      non-additive stats extend this list. *)
  val summary_metrics : t -> (string * float) list
end

type t

val start_gc_tracker : unit -> t

(** Never prints. Returns the bracket's stats as data; call {!Stat.to_string}
    if you want a console line. *)
val stop_gc_tracker : t -> Stat.t

module Leak_report : sig
  module Entry : sig
    type t =
      { call_site : string
      (** already symbolicated, e.g. ["demo/demo.ml:50 (Foo.bar)"] *)
      ; outstanding_allocs : int
      ; outstanding_words : int
      }
  end

  type t = Entry.t list

  (** Snapshots the current whole-program leak table. *)
  val create : unit -> t

  (** One line per entry, in the order [create] returned them. *)
  val to_string : t -> string
end
