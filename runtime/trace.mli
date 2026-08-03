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
               "samples": [ { "runs": 3, "nanos": 6198.0, ... } ],
               "leaks": [
                 { "site": "demo/demo.ml:42 (Demo.log_event.(fun))",
                   "file": "demo/demo.ml", "line": 42,
                   "function": "Demo.log_event.(fun)",
                   "allocs": 6, "words": 30006 } ] } ] } ] }
    v}

    A wall per source file (first-measured order), a shelf per profiled
    binding (sorted by line); metric names inside [per_call], [summary]
    and the sample rows are data discovered from the measurements, not
    schema. [per_call] holds the fitted slopes; [summary] the metrics no
    regression fits (running maxima like peak heap size).

    [leaks] lists the allocating call sites this binding left outstanding,
    biggest first, already narrowed by [Runtime.bench] to the window of
    that binding's own call. Where [per_call]'s [live_words] says how much
    a call retains, this says which line it was retained at - so the two
    answer different halves of the same question. A site is not itself a
    profiled binding: it is wherever the allocation happened, which may be
    a caller's line, and one binding usually owns several. *)

(** Called by [Runtime.bench] after each top-level measurement. A binding
    recorded again (re-entered from the top level) replaces its earlier
    measurement in the export. *)
val record
  :  file:string
  -> line:int
  -> function_name:string
  -> leaks:Memprof.Leak_report.t
  -> Measurement.t
  -> unit

(** The environment variable consulted at exit: ["PROFILE_TRACE"]. *)
val env_var : string

(** Write the trace to [filename] now, regardless of the environment. *)
val save : filename:string -> unit
