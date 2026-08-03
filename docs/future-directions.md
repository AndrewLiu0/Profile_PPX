# Future Directions

Backlog of ideas surfaced while building the memory profiler, parked to
finish current work first.

## Memory profiler (`runtime/memprof.ml`)

- **Leak detection.** Live/net tracking (the observation) is **done**:
  `alloc_minor_impl`/`alloc_major_impl` tag each block with `Some
  allocation.size`; `promote_impl` passes the tag through unchanged on
  relocation; `dealloc_impl` (shared by both `dealloc_minor`/`dealloc_major`)
  decrements `global_live_words`/`global_live_allocs`. `Stat.Live.t` sits
  alongside `minor`/`major`/`gc` in `Stat.t`, reset on discard same lifecycle
  as `global_minor`/`global_major` — "live" is per top-level call, not
  tracked indefinitely across unrelated future calls. Verified in
  `demo.ml`'s `alloc_then_collect` (forces `Gc.full_major ()` after dropping
  the only reference): `major.words` stays ~5,000,000 (gross, monotonic)
  while `live.words` drops to ~0 (net) — cross-confirmed independently by
  `Os_counters` showing negative RSS growth in the same bracket.
- **Leak *detector* (diagnosis, not just observation).** Still open. A
  single `Leak_report` snapshot cannot tell a leak from a large one-time
  allocation — at one instant both read as "allocated, not freed", and
  sorting by size points at the wrong one (`alloc_large`'s 5,000,000 words
  dwarf `log_event`'s and are not a bug). The separating signal is growth
  over time, which needs repeated observation plus per-site history.
  Prototyped once as a `Detector` module (streak of consecutive positive
  word deltas per site, `suspects ?min_streak`) and reverted: it worked —
  flagged `log_event`, never flagged `alloc_large` — but had no entry
  point. Observations only happened where `demo.ml` manually called
  `observe`, so the detector saw whatever checkpoints it was handed and
  nothing else, unlike `%profile` which the ppx wires up automatically.
  Two better homes to weigh before retrying:
  - **`Runtime.bench`** — already brackets every outermost profiled call,
    so one observation per call would make every `%profile` function an
    automatic checkpoint. Needs a decision on where detector state lives
    (module-level global, as `outstanding_by_site` already is, vs. threaded
    explicitly) and whether every call observes or every Nth, since each
    observation costs a full symbolicated snapshot.
  - **`Benchmark.analysis`'s batches** — already runs the thunk in
    geometrically growing batches and already collects a `Stat.t` per
    batch, i.e. already repeated observation over time, just discarding the
    leak dimension. Note `Stat.metrics` (the generalized regression
    columns) omits `live_words`; adding it would fit "words left behind per
    call" as a slope — a per-call leak *rate* rather than a yes/no flag,
    complementary to per-site attribution, which the rate alone cannot give.
  Also unresolved from the prototype: a flat streak count has no notion of
  rate, so a site growing 1 word per observation ranks with one growing
  10,000.
- **Call-site attribution.** Done: `Tag.t` carries `Printexc.raw_backtrace_entry
  option` alongside size; `outstanding_by_site` (never reset, whole-program)
  tracks live words/allocs per site; `print_leak_report` symbolicates lazily,
  only at print time. Verified against `demo.ml`'s `log_event` (a top-level
  `ref` accumulator — a genuine leak: never collected despite `Gc.full_major
  ()` on every call, unlike `alloc_large`/`alloc_then_collect`'s allocations).
  Two follow-ups surfaced by that verification, both real but minor:
  - **Attribution landed one frame too deep. Fixed.** `call_site_of` used to
    take `entries.(0)`, the innermost frame — often a library-internal one
    (e.g. `array.ml:74` inside `Array.init`) rather than the caller's own
    line, conflating different call sites through the same stdlib function.
    Now walks both across entries and across each entry's slots (inlining
    can collapse two source locations - e.g. `Array.init`'s own line and its
    caller's - into slots of a single entry) for the first frame in one of
    our own source files (`is_own_source_file`), falling back to the
    innermost frame if the whole backtrace is stdlib. Verified: `alloc_large`
    now attributes to `demo/demo.ml:25`, not `array.ml:74`.
  - **Self-attribution noise from the profiler's own infrastructure. Fixed
    twice, at two different levels.** First: `is_own_source_file` originally
    treated any path containing `/` as "ours," which included
    `runtime/memprof.ml` and `runtime/benchmark.ml` themselves - excluded via
    `infrastructure_source_prefix = "runtime/"`. Second, deeper bug found
    while verifying the first fix: even after excluding `runtime/`, ~314
    words of unrelated allocations still showed up per bracket, attributed
    to whatever call site sat just outside `runtime/` in the backtrace.
    Root cause, confirmed by disabling suspects one at a time (`Os_counters`/
    `Vma_snapshot`, `Defaults.max_samples`, the report `Printf.eprintf` -
    none changed it; disabling `print_stats` dropped 314 to 40; the
    remaining 40 was `current_stat ()`'s own `Gc.quick_stat ()` and
    `Sizes.copy` array copies): `stop_gc_tracker` computed `current_stat ()`
    and printed the report *before* calling `Gc.Memprof.stop ()` - so the
    tracker was sampling its own bookkeeping and reporting allocations as if
    they were the profiled function's work. Fixed by moving
    `Gc.Memprof.stop (); Gc.Memprof.discard tracker` to the top of
    `stop_gc_tracker`, before any of that runs - removes the self-observation
    at the source rather than filtering it out afterward. Verified: the
    residual per-bracket noise dropped from ~314 to ~4 words.
  - **Same displayed site printed as two report lines. Fixed — and it was
    not cosmetic.** The report grouped by raw `backtrace_entry`, not by
    symbolicated string, so two call paths reaching one source line (e.g.
    `log_event` invoked directly vs. through `Runtime.bench`'s batched
    closure), or inlining collapsing frames, produced separate rows that
    symbolicated identically. Filed as a display wart, but it breaks any
    consumer keying off the displayed location: the detector prototype
    above read the second row of a pair as the same site suddenly
    shrinking, which reset the growth streak every observation and made it
    report "no sites growing consistently" for a site that had quadrupled.
    Fixed in `Leak_report.create` by merging into a `(location, Entry.t)`
    table before sorting, so a location appears exactly once with summed
    totals — verified on `demo.ml`'s `log_event`, previously two rows
    (`3 allocs/30000 words` + `3 allocs/6 words`), now one
    (`6 allocs/30006 words`).
- **Lifetime histogram** — same metadata channel as live tracking, tag
  carries a birth timestamp instead of size.
- **Time-series snapshots** — for growth-over-time/steady-state questions;
  needs periodic sampling, not just start/stop brackets.
- **Cross-run diffing** — `Stat.diff` works within a run; needs `Stat.t`
  serialized to disk to compare across runs.
- **Domain/multicore safety** — `active`/`global_minor`/`global_major`/
  `Log2_sizes` are all unsynchronized; `Gc.mli` confirms callbacks must be
  re-entrant across domains. `Domain.DLS` (no sharing, merge on read) is the
  right fix, not just `Atomic`/`Mutex`.
- **Configurable sampling rate** — hardcoded `~sampling_rate:1.0`.

## PPX (`ppx/ppx_profile.ml`)

- Attribute-based config, e.g. `[@sampling 0.1]` (`Attribute`/`Ast_pattern`).
- Blanket whole-module instrumentation (`Ast_traverse.map`, opt-out attr).
- Unhandled binding shapes: non-`Ppat_var` patterns, curried partial
  application (only the innermost body ever gets wrapped).
- Compile-time on/off switch (`Driver.add_arg`, true zero-cost when off).
- Golden/corpus testing for the ppx itself — nothing like this exists yet.

## OS/systems

- **`pagemap` VA→PA visualization** — confirmed: unprivileged reads show
  `present=1`, PFN masked to 0; root reveals a real PFN. Even then it's only
  *guest*-physical (EPT/NPT hides true host-physical) — hard ceiling on a
  VM, not a permissions problem.
- **Hardware perf counters** — confirmed blocked on this VM (no vPMU;
  `cache-misses`/`dTLB-load-misses`/`cycles` all `<not supported>`).
  Software events (`page-faults`, `perf record -e cpu-clock`) work fine.
  Revisit only on hardware/instances with real vPMU support.
- **`bpftrace`/eBPF** — installed, confirmed working (live-traced real
  `handle_mm_fault` system-wide). Next: scope a script to `demo.exe` only,
  correlate with `Os_counters`/`Vma_snapshot`.
- **`ftrace`/tracefs** — populated on this machine, lighter alternative.
- **More passive `/proc` sources**, all confirmed readable: `/proc/buddyinfo`
  (real buddy-allocator free lists), `/proc/vmstat` (`pgfault`,
  `pgsteal_kswapd`/`_direct`), `/proc/zoneinfo`. `/proc/slabinfo` needs root.
- **Custom kernel module** — headers present, kernel untainted, looks
  viable; not attempted yet.
- **`Dynlink`-based plugin system** — load a reporting backend as a
  separate `.cmxs` at runtime. Real risk is ABI/compiler-version coupling.
- **SIGPROF/`ITIMER_PROF` profiler** — fully spec'd, deprioritized (CPU-time,
  not memory). `perf record -e cpu-clock` covers this need for now.

## Type-attributed allocation profiling (novel — not just consuming an existing hook)

Instead of sampling at the allocator (`Gc.Memprof`), where type information is
already erased, instrument at the source: for fixed-shape types (records,
tuples, variant constructors, list cons cells), the compiler already knows
the exact word size at compile time, so no sampling or size histogram is
needed — a `(type_name, count)` hashtable suffices, and the key space is
provably bounded (number of type declarations in the program), unlike
`Sizes`. Report shape: a per-type breakdown sorted by total words, e.g.
`Point.t  2,048 allocs  6,144 words  27.7%` — answers "what is this
program's memory actually made of," a question no size- or backtrace-based
tool can answer, since none retain type identity past compilation. Out of
scope for this mechanism: variable-length types (`string`/`array`/`bytes`)
have no compile-time-fixed size — stays on the existing `Gc.Memprof`/
`Log2_sizes` path.

Real design fork, in increasing difficulty/depth:
- **Untyped-tree heuristic** — `ppxlib` sees `{ x = 1; y = 2 }` without
  knowing which record type it is (real type checking runs after the ppx).
  Disambiguate by matching the literal's field-label *set* against
  registered types, only attributing on a unique match — reimplementing a
  simplified version of OCaml's own label-based disambiguation.
- **Typed-tree ppx** — sidesteps disambiguation entirely by hooking in
  *after* the real type checker, via `compiler-libs`'s `Typedtree` directly
  instead of `ppxlib`'s `Parsetree`. Much rarer, far less documented; the
  harder, more genuinely deep-compiler-engineering option.
- **Cross-module registration** — a single ppx invocation only sees one
  file; attributing a construction in `demo.ml` to a type declared in
  `point.ml` needs either a shared on-disk registry written/read as each
  module compiles, or accepting a single-file limitation. Touches how dune
  actually orders compilation across the dependency graph — a real
  build-system problem, not an AST one.
- **Real correctness trap**: nullary constructors (`None`, `[]`, a bare `A`)
  are unboxed integers, not heap blocks — allocate nothing. Instrumenting
  them as if they were a 1-word allocation would silently corrupt every
  count.

## Aggregation/reporting

- No cross-call aggregation yet — just per-call stderr lines. Proposed:
  accumulate per-function totals, emit Chrome Tracing JSON at exit (free
  flame graph via `chrome://tracing`/Perfetto, no UI code needed).
