module Stat : sig
  module Counts : sig
    (** Allocation-size histogram: how many blocks fell in each size band,
        the one profiler output that is a distribution rather than a
        scalar - which is why it has no place in {!metrics} and travels its
        own way to the export.

        The representation stays opaque (log2-bucketed today, could be a
        hashtable later). [to_buckets] does not change that: bucket labels
        are strings, so a hashtable version would report exact sizes as
        labels and satisfy the same signature. *)
    module Sizes : sig
      type t

      val zero : unit -> t

      val merge : t -> t -> t
      (** Bucket-wise sum, for totalling a run's samples into one
          distribution. *)

      val to_buckets : t -> (string * int) list
      (** Non-empty buckets as [(label, count)], smallest first. *)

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
    ; outstanding_by_site : (string * int) list
      (** Per-site outstanding words as of this stat's capture — a
          {e level}, not a window delta: [diff] passes the current
          snapshot through unchanged. One level per batch is what turns
          the leak table's totals into a per-site {e rate}: the slope of
          a site's level against cumulative runs is words retained per
          call, the signal a single snapshot cannot carry. Keys are
          {!Leak_report}'s display strings, so rows match across the
          two. *)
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

(** A call site's source position in parts. Exposed so consumers can group
    leak entries by file or line without parsing {!Leak_report.Entry.call_site}
    back apart. *)
module Site_location : sig
  type t =
    { file : string
    ; line : int
    ; function_name : string
    }
end

module Leak_report : sig
  module Entry : sig
    type t =
      { call_site : string (** already symbolicated, e.g. ["demo/demo.ml:50 (Foo.bar)"] *)
      ; location : Site_location.t option
        (** the same position in parts; [None] only when the site could not
            be symbolicated, which [call_site] renders as
            ["<unknown location>"] *)
      ; outstanding_allocs : int
      ; outstanding_words : int
      }
  end

  type t = Entry.t list

  (** Snapshots the current whole-program leak table. *)
  val create : unit -> t

  val diff : baseline:t -> current:t -> t
  (** What happened between two {!create} snapshots, keeping only call sites
      that grew. Every change to the underlying table happens inside a
      {!start_gc_tracker}/{!stop_gc_tracker} bracket, so bracketing a pair of
      snapshots around one profiled call attributes retention to that call,
      and summing every window's delta returns the whole-program totals.

      Sites that shrank are dropped, not reported negative: a decrease means
      this window collected blocks an earlier one allocated. *)

  val to_string : t -> string
  (** One line per entry, in the order [create] returned them. *)
end
