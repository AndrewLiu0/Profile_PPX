(** Whole-program tally of record constructions, one counter per source
    position, bumped by the call the ppx inserts in front of every
    non-constant record literal.

    Keyed by {e site}, not by type, and that is the whole design: the ppx
    runs before the type checker, so at instrumentation time the literal it
    is wrapping does not have a type yet — only a position. The position is
    the join key. A separate tool ([type_table/]) reads the compiler's [.cmt]
    files — the serialized typedtree, written after type checking — and
    resolves each site to its record type and exact per-allocation size in
    words; {!Trace} joins the two at export time.

    Counters are cumulative for the life of the program and never reset, like
    [Memprof]'s [outstanding_by_site]: every bump happens between one
    {!create} snapshot and the next, so windows recovered with {!diff}
    decompose the running totals exactly. [Babel_bench_runtime.bench]
    brackets each profiled call with such a pair, the same way it brackets
    {!Memprof.Leak_report}.

    {!incr}/{!incr_constant} are unconditional in the SOURCE — the ppx
    inserts one in front of every record literal in every file it
    preprocesses, whether or not that file has a [%profile] binding — but a
    no-op at RUN TIME unless {!set_active} has most recently been called with
    [true]. [Babel_bench_runtime.bench] is the only caller: it flips the flag
    on for the dynamic extent of a profiled call (direct run through every
    measured batch) and off when the call returns. This is what confines
    counting to "while a profiled call is running" rather than "written
    inside one" — a plain helper function a profiled call happens to invoke
    is covered too, because the flag travels with the call stack, not with
    lexical position; a record built at module init or from a call with no
    [%profile] anywhere on its stack is never counted at all.

    {!incr} runs on the allocation fast path — once per record construction,
    typically while a [Memprof] tracker is sampling at rate 1.0 — so its
    steady state must allocate {e nothing}: a stray [Some] here would be
    sampled and attributed to the profiled function, the same
    self-observation trap [stop_gc_tracker] once hit. Reading {!active} is an
    unboxed bool read, so the gate itself costs nothing; when inactive,
    [incr] returns before touching the hashtable at all. Only a site's
    first-ever bump while active allocates (its counter cell). *)

module Entry : sig
  type t =
    { site : string (** ["file:line:col"], e.g. ["demo/demo.ml:42:14"] *)
    ; count : int (** constructions observed at that site *)
    ; constant : bool
    (** the ppx judged the literal syntactically constant. Such a site's
        blocks are statically allocated by the compiler — {e unless} the
        record type has a mutable field, which forces a fresh block per
        evaluation and which only the type checker can see. The export
        therefore drops constant sites only after the type table confirms the
        type immutable; here they are just counted and tagged. *)
    }
end

type t = Entry.t list

(** Called by [Babel_bench_runtime.bench] to open and close the window in
    which {!incr}/{!incr_constant} actually count anything; not intended for
    hand-written calls outside it (tests that want to exercise {!incr}
    directly must bracket their own calls with this). *)
val set_active : bool -> unit

(** Whether {!set_active} [true] is currently in effect — lets
    [Benchmark.analysis] suspend counting for its time-only pass and restore
    whatever state the caller had, so the counts keep covering exactly the
    window the memory pass observes. *)
val is_active : unit -> bool

(** Called by ppx-generated code; not intended for hand-written calls. A
    no-op unless {!set_active} [true] is currently in effect. The [site]
    argument the ppx passes is a string literal, so the key itself is
    statically allocated. Steady state allocates nothing, active or not. *)
val incr : site:string -> unit

(** [incr] for a site whose literal the ppx judged syntactically constant —
    same counting, same active-gated, zero-allocation contract, tagged so the
    export can decide the site's fate against the type table. *)
val incr_constant : site:string -> unit

(** Snapshots the whole-program table, biggest count first. Allocates freely
    — callers ([Babel_bench_runtime.bench]) only snapshot outside tracker
    brackets, where allocation is not being sampled. *)
val create : unit -> t

(** What one window constructed: [current] minus [baseline], dropping sites
    that did not move. Counts are monotonic, so no entry can be negative; a
    site absent from [baseline] is treated as zero. *)
val diff : baseline:t -> current:t -> t

(** One line per entry, in the order {!create} returned them. *)
val to_string : t -> string
