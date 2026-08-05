(** Accumulates every [let%profile] measurement of the running program and,
    when the [PROFILE_TRACE] environment variable names a file, writes them
    at exit as babel_trace.json — the Babel Bench viewer's data contract:

    {v
     { "walls": [
         { "file": "demo/demo.ml",
           "shelves": [
             { "function": "fib",
               "line": 1,
               "per_call": { "nanos": 1960.0, "minor_words": 12.04 },
               "models": {
                 "nanos": { "predictors": ["one", "runs", "minor_gcs"],
                            "coefficients": [12.1, 1953.2, 84.0],
                            "bic": 812.4 }, ... },
               "summary": { "peak_heap_words": 2611200.0 },
               "samples": [ { "runs": 3, "nanos": 6198.0, ... } ],
               "baseline":
                 { "per_call": { "nanos": 3841.0, ... },
                   "samples": [ ... ] } } ] } ] }
    v}

    A wall per source file (first-measured order), a shelf per profiled
    binding (sorted by line); metric names inside [per_call], [models],
    [summary] and the sample rows are data discovered from the measurements,
    not schema. [per_call] holds the fitted slopes; [models] the selected
    model behind each slope ({!Measurement.models_to_yojson}) — optional for
    readers: traces written before it existed lack the field, and [bic] is
    omitted when not finite; [summary] the metrics no regression fits
    (running maxima like peak heap size).

    [baseline] appears when [PROFILE_TRACE] named an existing trace: {!save}
    merges the fresh run into the file, moving each re-measured shelf's
    previous [per_call] + [samples] into its [baseline] (one deep — the run
    before last is dropped) and keeping every shelf the run did not measure
    verbatim. With the {!Runtime.Profile_only} filter this is the
    edit-compare loop: a [PROFILE_ONLY=fib] rerun re-measures only [fib], so
    its shelf carries both measurements and every other shelf is untouched.
    Deleting the trace file gives a fresh, baseline-free run. *)

(** Called by [Runtime.bench] after each top-level measurement. A binding
    recorded again (re-entered from the top level) replaces its earlier
    measurement in the export. *)
val record
  :  file:string
  -> line:int
  -> function_name:string
  -> Measurement.t
  -> unit

(** The environment variable consulted at exit: ["PROFILE_TRACE"]. *)
val env_var : string

(** Write the trace to [filename] now, regardless of the environment.

    If [filename] already holds a trace, the fresh run merges into it (see
    the module comment): re-measured shelves gain a [baseline], everything
    else — shelves, walls, fields written by other versions — survives
    verbatim. A file that exists but won't parse as a trace is replaced by
    the fresh run, with a warning on stderr. *)
val save : filename:string -> unit

module For_testing : sig
  (** The pure half of [save]'s merge, on raw trace JSON. *)
  val merge : previous:Yojson.Safe.t -> fresh:Yojson.Safe.t -> Yojson.Safe.t
end
