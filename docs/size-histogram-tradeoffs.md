# Design Postmortem: Allocation Size Histogram

**Context:** part of `runtime/memprof.ml`'s memory profiler. The goal was to
distinguish allocation *shape*, not just volume — e.g. "1,000,000 allocations
of 8 words" vs. "10 allocations of 800,000 words" can produce the same total
word count but represent completely different performance stories. A flat
`(allocs, words)` counter can't tell them apart; some kind of size
distribution can.

This document is a writeup of the tradeoff discussion between two candidate
designs, why the first recommendation was one-sided, and where the reasoning
landed.

## Option A: Log2 (power-of-2) bucket histogram

A fixed-size `int array`, indexed by `log2(allocation size)`. Bucket *k*
covers sizes `2^(k-1)+1` through `2^k`. ~32–64 buckets cover the entire
range of representable block sizes.

**Pros**
- **Hard, unconditional bound on the profiler's own memory usage.** The
  array size is fixed at creation time and never grows, regardless of what
  the profiled program does. This is a safety property of the tool itself,
  not a property that depends on the target program's behavior.
- **O(1) per-sample cost with a tiny constant.** Computing a bucket index is
  a few bit operations (e.g. count-leading-zeros); writing to an array slot
  is a single memory write. No allocation, no hashing, no resizing.
- **Zero allocation inside the sampling callback.** This matters
  specifically because the histogram is updated from *inside*
  `alloc_minor`/`alloc_major` — the very callback that's tracking
  allocations. A data structure that allocates internally, inside that
  callback, adds real (if hidden) overhead to the exact path being measured.
- **Precedent in real allocators.** jemalloc and tcmalloc organize their own
  internal size classes in roughly this shape, so bucketing this way also
  lines up with how allocator overhead/fragmentation is usually reasoned
  about.

**Cons**
- **Lossy.** Two allocations in the same bucket (e.g. "16–31 words") are
  indistinguishable, even if they come from unrelated types with
  meaningfully different sizes.
- **Requires a bucket-boundary design decision** (how many buckets, where
  the cutoffs are) — a degree of freedom that a dictionary sidesteps
  entirely.
- **Less directly actionable.** "16–31 words: 5,000 allocations" doesn't
  tell you which type or call site that is; exact size is a stronger clue
  toward "which record/variant is this."

## Option B: Exact dictionary (size → count)

A hashtable keyed by exact allocation size in words.

**Pros**
- **No precision loss at all.** Every distinct size is tracked exactly.
- **Simpler mental model.** No bucket-boundary decisions to make.
- **A real structural argument for OCaml specifically:** block size for
  records, tuples, and each individual variant constructor is fixed by the
  *type definition*, not by runtime data — a record with N fields is always
  N+1 words, no matter what's stored in it. A cons cell is always 3 words,
  regardless of how long the overall list is (a list of a million elements
  is a million separate fixed-size blocks, not one big variable-size block).
  So for the common case of OCaml code built from records/tuples/variants/
  lists/trees, the number of *distinct* sizes is bounded by how many
  distinct type shapes exist in the program — not by how many allocations
  happen. That's a genuinely different situation from a language where
  allocation size is an arbitrary runtime integer.

**Cons**
- **The structural guarantee is not universal.** Arrays, strings, `Bytes.t`,
  and Bigarrays are the explicit exception: `Array.make n x` allocates one
  block of size proportional to `n`, and `n` can be any runtime-computed
  value — exactly like C's `malloc(n)`. Numeric and data-processing OCaml
  code leans on this pattern constantly; it is not a rare edge case. A
  profiler whose own safety depends on the target program avoiding this
  pattern is depending on an assumption about *what code someone runs it
  on*, which is an uncomfortable property for a general-purpose diagnostic
  tool to have.
- **`Hashtbl` operations allocate.** Insert/resize/rehash all allocate
  internally — and this happens inside the same `alloc_minor`/`alloc_major`
  callback the histogram is meant to observe. Even if `Gc.Memprof`
  suppresses reentrant sampling during its own callback (believed but not
  verified here), the Hashtbl's internal work still adds real, hidden cost
  in the exact hot path being measured.
- **Reducing the sampling rate does not fix the unbounded-growth problem.**
  This was an early misstep in the discussion: sampling rate controls *how
  often* a sample is taken, not *how many distinct sizes* eventually get
  observed. A profiler sampling at 1% instead of 100% still adds a new
  hashtable entry every time it happens to sample a genuinely new size —
  it just takes longer to get there. Over a long-running or
  allocation-diverse program, the hashtable can still grow without bound;
  a lower sampling rate only slows the rate of arrival, it doesn't change
  the shape of the worst case. Per-operation cost and worst-case memory
  safety are separate axes, and conflating them was a real error in the
  early framing of this tradeoff.

## Real-world precedent cuts both ways

General-purpose C/C++ profilers (`heaptrack`, jemalloc's/tcmalloc's builtin
stats) universally use bucketed histograms, not exact dictionaries — but not
because precision doesn't matter or because their workloads never repeat
sizes. It's because:

1. They must handle the *union* of all possible C/C++ usage. Idiomatic
   `std::vector`/`std::string` growth reallocates through a geometric
   sequence of buffer sizes (1, 2, 4, 8, 16, 32, ... elements) as a
   collection grows — meaning a *single* growing vector contributes
   ~log2(final size) distinct allocation sizes on its own, before even
   considering that a real program has many vectors of many different
   final sizes. This is structurally different from OCaml's idiomatic
   collections (lists, trees, immutable maps), which grow by adding more
   small fixed-size nodes rather than reallocating one variable-size
   buffer.
2. They must guarantee their own overhead is bounded *regardless* of the
   target program, because they're designed to be dropped into arbitrary,
   sometimes production, workloads they know nothing about in advance.
3. Some of them track every single allocation, not a sampled subset — the
   same full-fidelity regime this profiler is currently in
   (`~sampling_rate:1.0`).

At the same time, real allocators also **hybridize**: fine-grained, exact
size classes for small objects (where cardinality is naturally low and
precision is valuable for slab reuse), and coarser handling for large
objects (often routed to `mmap` directly, or bucketed much more coarsely).
That pattern — exact for small, bucketed for large — is not a compromise
invented for this discussion; it's how real allocators already split the
problem.

## Resolution: hybrid, split by size

- **Below a threshold (proposed: 64–128 words):** exact dictionary. This
  range covers essentially all record/tuple/variant/cons-cell allocations,
  where precision is cheap (few distinct shapes) and useful (an exact size
  is a strong hint toward an exact type).
- **At or above the threshold:** fixed log2 buckets. This range is where
  array/bytes/bigarray-style allocations with runtime-computed sizes live —
  exactly the regime that can't be trusted to stay bounded, so it gets a
  hard, unconditional cap instead.

**Caveat, stated plainly rather than overclaimed:** even the small-size
dictionary side is not a mathematically airtight bound — it's bounded by
how many distinct record/variant *shapes* exist in the compiled program,
which is finite and normally small, but isn't literally impossible to
inflate (e.g. heavily code-generated types). It is categorically safer than
the large-allocation side, because it's bounded by a property of the
*source code* rather than by arbitrary runtime integers — not because it's
mathematically guaranteed.

## The meta-lesson

Two axes were repeatedly conflated during this discussion and are worth
naming explicitly for future design decisions on this profiler:

1. **Per-operation performance cost** — addressed by sampling rate, array
   vs. hashtable write cost, allocation-inside-the-callback concerns.
2. **Worst-case bound on the profiler's own resource usage** — addressed
   only by the data structure's own design, completely independent of
   sampling rate. A tool can be arbitrarily rare-sampling and still have an
   unbounded worst case; the two properties don't imply each other.

Any future addition to this profiler (backtraces, lifetime histograms,
live/net tracking) should be evaluated against both axes separately, not as
a single "is this expensive" question.
