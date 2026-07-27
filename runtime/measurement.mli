(** One benchmarked function's results: the samples produced by
    [Time_benchmark.time_analysis] plus the name to report them under.
    Measurement and analysis stay decoupled — this type is the only thing
    that crosses the boundary. *)
type t =
  { name : string
  ; samples : Sample_structure.t array
  }

(** Run [f] in geometrically growing batches until [quota] is used up and
    package the samples. *)
val measure : ?quota:Quota.t -> name:string -> (unit -> unit) -> t

val sample_count : t -> int

(** The estimated cost of one call, in nanoseconds. This is the regression:
    the slope of the least-squares line (through the origin) fitted to the
    samples' (calls-in-batch, batch-nanos) points. *)
val ns_per_call : t -> float

(** The per-call cost in an auto-scaled unit, e.g.
    ["fib: 1.36us/call (750 samples)"] — this is [ns_per_run], the fitted
    slope, never a total. *)
val to_string_hum : t -> string

(** For the visualization pipeline:
    [{"name": ..., "ns_per_run": ...,
      "samples": [{"runs": 0, "nanos": 41}, ...]}]
    [samples] are the raw scatter points; [ns_per_run] is the slope of the
    fitted line through them. *)
val to_yojson : t -> Yojson.Safe.t

val save_json : t -> filename:string -> unit
