(** Accumulates every [let%profile] measurement of the running program and,
    when the [PROFILE_TRACE] environment variable names a file, writes them
    at exit as babel_trace.json — the Babel Visualizer's data contract:

    {v
     { "walls": [
         { "file": "demo/demo.ml",
           "shelves": [
             { "function": "fib",
               "line": 1,
               "per_call": { "nanos": 1960.0, "minor_words": 12.04 },
               "summary": { "peak_heap_words": 2611200.0 },
               "samples": [ { "runs": 3, "nanos": 6198.0, ... } ] } ] } ] }
    v}

    A wall per source file (first-measured order), a shelf per profiled
    binding (sorted by line); metric names inside [per_call], [summary]
    and the sample rows are data discovered from the measurements, not
    schema. [per_call] holds the fitted slopes; [summary] the metrics no
    regression fits (running maxima like peak heap size). *)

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

(** Write the trace to [filename] now, regardless of the environment. *)
val save : filename:string -> unit
