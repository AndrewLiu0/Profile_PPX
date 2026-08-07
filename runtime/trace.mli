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
                   "samples": [ ... ] },
               "leaks": [
                 { "site": "demo/demo.ml:42 (Demo.log_event.(fun))",
                   "file": "demo/demo.ml", "line": 42,
                   "function": "Demo.log_event.(fun)",
                   "allocs": 6, "words": 30006 } ] } ] } ] }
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
    Deleting the trace file gives a fresh, baseline-free run.

    [leaks] lists the allocating call sites this binding left
    outstanding, already narrowed by [Runtime.bench] to the window of
    that binding's own call — sorted by [rate], not size, because the
    slope is the leak signal and the biggest level is routinely the most
    innocent row. Each entry also carries that evidence: [series], the
    site's outstanding level at the end of each measured batch against
    cumulative runs (from {!Memprof.Stat.t}'s per-batch snapshots), and
    [rate], its fitted slope in words retained per call — an intercept
    absorbs whatever was already outstanding before the window, and
    [rate] is null with fewer than two observations. [series] covers
    only the stored sample batches, so its last level can sit well below
    the whole-call [words] total. Where [per_call]'s [live_words] says how much
    a call retains, this says which line it was retained at - so the two
    answer different halves of the same question. A site is not itself a
    profiled binding: it is wherever the allocation happened, which may be
    a caller's line, and one binding usually owns several.

    Each shelf also carries [types]: what the window's record
    constructions were made of, from {!Type_counts}'s site counters
    joined against the table the [type_table/] tool derived from the
    build's [.cmt] files (pointed at by [PROFILE_TYPE_TABLE]) and summed
    per resolved type, fattest first:

    {v
     "types": [ { "type": "Demo.point", "allocs": 100000, "words": 200000 },
                { "type": "<demo/demo.ml:88:2>", "allocs": 7, "words": null } ]
    v}

    A site the table cannot name is exported as itself in angle brackets
    with null [words] - the count is real even when its identity is
    missing. A site the ppx tagged as a constant literal is dropped when
    the table proves its type immutable (the compiler lifted that block
    to static data); a constant-looking literal of a mutable-field type
    allocates fresh every time and stays.

    Totals are gross for the window (every run [bench] made), the same
    basis as [sizes], and the same header-free words as every other
    counter here. The counter is heap-blind, so rows compare against
    the minor and major books TOGETHER: the usual shortfall against
    their sum is the unattributed remainder (arrays, closures, boxing),
    while rows EXCEEDING it mean the optimizer stack-allocated
    constructions that never reached either heap. *)

(** Called by [Runtime.bench] after each top-level measurement. A binding
    recorded again (re-entered from the top level) replaces its earlier
    measurement in the export. *)
val record
  :  file:string
  -> line:int
  -> function_name:string
  -> leaks:Memprof.Leak_report.t
  -> types:Type_counts.t
  -> Measurement.t
  -> unit

(** The environment variable consulted at exit: ["PROFILE_TRACE"]. *)
val env_var : string

(** The environment variable naming the site→type table used to resolve
    [types] rows at export: ["PROFILE_TYPE_TABLE"]. Unset, sites export
    unresolved; unreadable, one stderr warning and likewise. *)
val type_table_env_var : string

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
