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

(** Every metric fitted per call: ["nanos"] then the memory counters from
    [Memprof.Stat.metrics]. Samples are rows of named columns keyed by
    these names — adding a counter to [Memprof.Stat.metrics] adds a column
    (and a fitted slope, report line and JSON field) with no change here. *)
val metric_names : t -> string list

module Model : sig
  (** Which columns play which role in a least-squares fit:
      [response = sum (coeff_i * predictor_i)]. A model is data, so growing
      the analysis means listing more column names, not new fitting code. *)
  type t =
    { response : string
    ; predictors : string list
    }

  (** [per_call ~response] is the model every metric uses today:
      [response = slope * runs], so the fitted slope is the per-call cost. *)
  val per_call : response:string -> t
end

(** Least-squares fit of [model], returning one coefficient per predictor.
    Single-predictor models use the through-the-origin closed form
    [sum (x * y) / sum (x * x)]; multi-predictor models are not implemented
    yet and raise. *)
val fit : t -> Model.t -> (string * float) list

(** [Model.per_call] fitted for every metric in [metric_names]:
    [("nanos", ns/call); ("minor_words", words/call); ...] *)
val per_call_slopes : t -> (string * float) list

(** The estimated time cost of one call in nanoseconds —
    [per_call_slopes]' ["nanos"] entry. *)
val ns_per_call : t -> float

(** One line per fitted slope, time first; the metric name is the unit,
    large counts get k/M/G suffixes, and metrics whose slope rounds to
    0.00 are omitted:
    {v
     fib: 1.36us/call (750 samples)
     fib: 4.00 minor_allocs/call
     fib: 12.04 minor_words/call
    v} *)
val to_string_hum : t -> string

(** For the visualization pipeline:
    [{"name": ..., "per_call": {"nanos": ..., "minor_words": ..., ...},
      "samples": [{"runs": 3, "nanos": 41.0, "minor_words": 12.0, ...}]}]
    [samples] are the raw scatter points; [per_call] holds each metric's
    fitted slope. *)
val to_yojson : t -> Yojson.Safe.t

val save_json : t -> filename:string -> unit
