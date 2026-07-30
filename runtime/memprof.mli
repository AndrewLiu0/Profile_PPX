module Stat : sig
  type t

  val zero : unit -> t

  (** The profiler's additive counters, as [(name, value)] rows. This list
      is the single point of extension: a counter added here flows into the
      per-call regression, the printed report and the JSON export without
      touching [Measurement].

      Only counters that accumulate per call belong here — the regression
      fits [value = slope * runs], so running maxima like
      [peak_major_heap_words] would produce a meaningless slope and must be
      reported separately. *)
  val metrics : t -> (string * float) list
end

type t

val set_print_stats : bool -> unit
val start_gc_tracker : unit -> t
val stop_gc_tracker : t -> Stat.t
