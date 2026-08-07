(** One benchmarked function's results: the samples produced by
    [Time_benchmark.time_analysis] plus the name to report them under.
    Measurement and analysis stay decoupled — this type is the only thing
    that crosses the boundary. *)
type t =
  { name : string
  ; samples : Sample_structure.t array
  }

(** Run [f] in geometrically growing batches until [quota] is used up and
    package the samples. Each batch size runs twice back to back: bare for
    the time column (a live memprof tracker taxes every loop iteration of the
    timed code ~20ns), then under the tracker for the memory columns. Both
    halves spend from the one quota, so it bounds the whole measurement's
    wall clock. *)
val measure : ?quota:Quota.t -> name:string -> (unit -> unit) -> t

val sample_count : t -> int

(** Every metric fitted per call: ["nanos"] then the memory counters from
    [Memprof.Stat.metrics]. Samples are rows of named columns keyed by these
    names — adding a counter to [Memprof.Stat.metrics] adds a column (and a
    fitted slope, report line and JSON field) with no change here. The
    constant predictor ["one"] is a valid column in {!Model} predictors but
    is never a response, so it does not appear here. *)
val metric_names : t -> string list

module Model : sig
  (** Which columns play which role in a least-squares fit:
      [response = sum (coeff_i * predictor_i)]. A model is data, so growing
      the analysis means listing more column names, not new fitting code. The
      pseudo-column ["one"] (always 1.) makes an intercept just another
      predictor. *)
  type t =
    { response : string
    ; predictors : string list
    }

  (** [per_call ~response] is the default per-call model:
      [response = a * one + slope * runs]. The intercept [a] absorbs
      per-batch harness overhead — identified by the runs = 0 first batch,
      which runs the harness and the thunk zero times — so [slope] is the
      honest per-call cost rather than overhead smeared into the slope. *)
  val per_call : response:string -> t
end

(** Least-squares fit of [model], returning one coefficient per predictor, in
    predictor order. Single-predictor models use the through-the-origin
    closed form [sum (x * y) / sum (x * x)] (the documented legacy model); it
    never raises, but a degenerate design ([sum (x * x) = 0], e.g. every
    sample has runs = 0) yields [nan]. Multi-predictor models solve the
    normal equations and raise when the design is singular or has fewer
    samples than predictors — callers who need totality go through
    {!selected_models}, which never raises. *)
val fit : t -> Model.t -> (string * float) list

module Fitted_model : sig
  (** One model together with the result of fitting it — what
      {!selected_models} chose for a metric and what the trace's ["models"]
      JSON records. *)
  type t =
    { model : Model.t
    ; coefficients : (string * float) list
    (** In predictor order, paired with predictor names. *)
    ; bic : float
    (** [n * ln (RSS/n) + k * ln n]; [neg_infinity] when RSS = 0 (an exact
        fit), [nan] only for the degenerate no-fit fallback. *)
    }
end

(** The winning model per metric, one entry per {!metric_names} name in that
    order. Each response is fitted as [one + runs] plus every subset of at
    most two whitelisted nuisance predictors (for ["nanos"]: GC counts, which
    consume time; allocation metrics take none — causality the data cannot
    know), scored by BIC; within 2 BIC points of the best, the smaller model
    wins. Falls back to the legacy through-origin [runs] fit when
    [one + runs] is singular; never raises. *)
val selected_models : t -> (string * Fitted_model.t) list

(** Each metric's per-call cost: the ["runs"] coefficient of its
    {!selected_models} entry,
    [("nanos", ns/call); ("minor_words", words/call); ...] *)
val per_call_slopes : t -> (string * float) list

(** The estimated time cost of one call in nanoseconds — [per_call_slopes]'
    ["nanos"] entry. *)
val ns_per_call : t -> float

(** [Memprof.Stat.summary_metrics] aggregated across samples by max (they are
    running maxima, e.g. peak heap size). Reported beside the fitted slopes,
    never fed to [fit]. *)
val summary : t -> (string * float) list

(** One line per fitted slope, time first; the metric name is the unit, large
    counts get k/M/G suffixes, and metrics whose slope rounds to 0.00 are
    omitted. When a line's {!selected_models} entry carries an intercept with
    magnitude at least 0.005, the line gains a [" + <value> overhead/batch"]
    term ([" - "] when negative); each nuisance predictor appends a terse
    [" (+ <value>/<predictor>)"] term. The summary metrics follow, one line
    each:
    {v
     fib: 1.36us/call + 12.40ns overhead/batch (750 samples) (+ 84.00ns/minor_gc)
     fib: 4.00 minor_allocs/call
     fib: 12.04 minor_words/call
     fib: 2.61M peak_heap_words
    v} *)
val to_string_hum : t -> string

(** [{"nanos": 1960.0, "minor_words": 12.04, ...}] — each metric's fitted
    slope. One half of [to_yojson], exposed so [Trace] can assemble
    babel_trace.json shelves from the same encoding. *)
val per_call_to_yojson : t -> Yojson.Safe.t

(** The {!selected_models}, keyed by metric:
    [{"nanos": {"predictors": ["one", "runs", "minor_gcs"], "coefficients": [12.1, 1953.2, 84.0], "bic": 812.4}, ...}]
    with [coefficients] in predictor order. The ["bic"] key is omitted when
    the value is not finite (JSON cannot represent an exact fit's -inf). *)
val models_to_yojson : t -> Yojson.Safe.t

(** [[{"runs": 3, "nanos": 6198.0, "minor_words": 66.0, ...}, ...]] — the raw
    scatter points, one row per sample. *)
val samples_to_yojson : t -> Yojson.Safe.t

(** [{"peak_heap_words": 2611200.0}] — [summary]'s rows, the metrics that
    live outside the regression. *)
val summary_to_yojson : t -> Yojson.Safe.t

(** For the visualization pipeline:
    [{"name": ..., "per_call": {"nanos": ..., "minor_words": ..., ...}, "models": {"nanos": {"predictors": [...], ...}, ...}, "summary": {"peak_heap_words": ...}, "samples": [{"runs": 3, "nanos": 41.0, "minor_words": 12.0, ...}]}]
    [samples] are the raw scatter points; [per_call] holds each metric's
    fitted slope; [models] the model that produced it; [summary] the unfitted
    metrics. *)
val to_yojson : t -> Yojson.Safe.t

val save_json : t -> filename:string -> unit

module For_testing : sig
  (** [measurement ~name rows] fabricates a measurement from
      [(runs, nanos, minor_gcs)] rows, every other counter zero — tests need
      exact sample columns, and [Sample_structure] is not reachable through
      the [Babel_bench_runtime] library interface. *)
  val measurement : name:string -> (int * int * int) list -> t
end
