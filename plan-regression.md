# Plan — multi-predictor regression (feature #2)

Today every metric is fitted as `total = slope · runs`, through the
origin. The alloc_large screenshot shows the failure mode: minor words is
3 per batch *including the runs = 0 batch*, so the 3 words are harness
overhead, not the function's cost (large arrays allocate straight to the
major heap — the true per-run minor cost is 0). Forced through the
origin, OLS smears that overhead into a fake 1.8 w/run slope, and the
zero-variance R² convention displays it as a perfect fit.

The fix is layered: an intercept fixes overhead-shaped books; extra
predictors (GC events, à la core_bench's `variable.ml`) fix metrics with
real covarying noise; and a selection rule decides per book which
predictors earned their place. The reported coefficient is the product —
attribution, not just prediction — so selection is biased hard toward
small, stable models.

## Model family

- Predictors are per-sample columns the runtime already records
  (`Sample_structure` / `Memprof.Stat.metrics`): `runs`, `nanos`,
  minor/major allocs, words, GC counts — plus `one`, the constant
  predictor (core_bench's `One`, "measurement overhead").
- Every model contains `one + runs`. The search only chooses which ≤2
  *nuisance* covariates to add. The headline number stays "per-run cost,
  net of overhead and covariates" — nuisances clean the runs coefficient
  rather than compete with it (this is core_bench's framing too, and it
  sidesteps the worst of multicollinearity between predictors that all
  grow with runs).
- Causal-direction whitelist per response family, because data can't know
  direction: time (`nanos`) may be explained by GC events (collections
  consume time); allocation metrics by `runs` alone (collections are
  *caused* by allocation — never a co-response as predictor).

## Selection rule

1. Whitelist the candidate nuisances for the response's family.
2. Drop zero-variance columns (mandatory anyway — constant columns make
   the design matrix singular; this is also what makes fast_sum skip all
   memory predictors for free).
3. Exhaustively fit every subset of ≤2 remaining nuisances on top of
   `one + runs` (≲ a few dozen tiny OLS fits per book).
4. Pick the lowest BIC = `n·ln(RSS/n) + k·ln(n)`; within 2 BIC points of
   the minimum, prefer the smaller model. Never raw RSS — it always picks
   the biggest model.

## Phase A — honesty fixes (no new machinery)

- Viewer R²: zero-variance response shows "R² —", never 1.000
  (`r_squared` in `viewer/screen_book.ml`).
- Runtime: implement the two-column `one + runs` fit (closed form) and
  make it the default `per_call` model. Consequence to embrace: books
  that were pure overhead (alloc_large · minor_words) get slope ≈ 0 and
  fall under `book_epsilon` — they disappear from shelves. That's the
  honest outcome, but it changes what users see; the release notes should
  say so.
- Keep the runs = 0 first batch in `Benchmark.analysis` — it's what
  identifies the intercept. Document that it's load-bearing.

Estimate: ~1 day. Files: `viewer/screen_book.ml`, `runtime/measurement.ml`.

## Phase B — general OLS in the runtime

- Fill the existing `Measurement.Model` stub (`fit` currently raises on
  multi-predictor models): k ≤ 4 normal equations via Gaussian
  elimination, ~50 lines, no dependencies. Drop zero-variance columns
  here.
- `per_call_slopes` reports the `runs` coefficient of whatever model was
  fitted; console report lines gain the overhead term when it's nonzero.

Estimate: ~1 day. Files: `runtime/measurement.ml`, `runtime/measurement.mli`.

## Phase C — selection + schema

- Implement the selection rule above in the runtime; the winning model is
  what lands in the trace.
- Schema (coordinates with plan.md Phase 4 — **must be designed before
  the version-1 freeze**): `per_call` keeps its `metric → slope` shape
  (the runs coefficient, so thickness and existing viewer code are
  untouched), plus an optional per-metric `model` field:
  `{ "predictors": ["one", "runs", "minor_gcs"], "coefficients": [...],
  "bic": ... }`. v1 may ship without the runtime writing it; reserving it
  is what matters.

Estimate: 1–2 days. Files: `runtime/measurement.ml`, `runtime/trace.ml`,
schema doc.

## Phase D — viewer rendering

A k-predictor fit is not a line in runs-space; rendering decisions:

- Book chart keeps the runs scatter and threads the model's *per-sample
  predictions* through the dots as ghost markers — shows tracking without
  pretending to be a line.
- Card gains a contribution breakdown, which is where attribution pays
  off: "3.0 w/batch overhead + 0.0 w/run" tells the alloc_large story the
  current chart inverts.
- Optional second panel: predicted-vs-actual with a 45° line (the
  standard multivariate fit picture). Nice-to-have.

Estimate: ~1–2 days. Files: `viewer/screen_book.ml`, `viewer/trace_data.ml`.

## Phase E — interactive predictor picker (viewer-side refit)

Samples ship complete in the JSON, so the viewer can refit client-side —
no server, fits the static-hosting product. In the book dialog: a
checkbox per candidate predictor, live refit on toggle, BIC shown next to
the auto-selected model so users can see why the default won. Needs the
same small OLS mirrored in the viewer (jsoo-compiled OCaml; ~50 lines).

Estimate: ~1–2 days, after A–D.

## Open questions

- Whitelist contents: exact nuisance sets per response family (start:
  `nanos` ← {minor_gcs, major_gcs, compactions}; allocation metrics ← {}).
  Compactions aren't recorded per sample yet — add to
  `Memprof.Stat.metrics` or drop from the list.
- `os_counters` columns (page faults, ctx switches?) as future
  predictors — same machinery, decide after the core set proves out.
- Does the shelf/spine drawing ever want to reflect the overhead term, or
  is thickness-by-runs-coefficient always right?

## Sequencing

A is standalone and fixes the screenshot's lie this week if wanted. B → C
→ D build on each other; C's schema reservation is the only piece coupled
to the opam release timeline (plan.md Phase 4). E is independent polish
once D exists.
