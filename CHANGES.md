# 0.1.0 (unreleased)

Initial release.

- `let%profile` ppx (`babel-bench`): wraps a let binding so each
  outermost call is measured — per-call time and allocation slopes
  fitted over geometrically growing batches, OS counters, outstanding
  allocation sites, and per-record-type construction counts.
- Runtime library (`babel-bench.runtime`), linked automatically by the
  rewriter: `PROFILE_TRACE` exports `babel_trace.json` (schema
  version 1), `PROFILE_ONLY` re-benchmarks named bindings and merges the
  previous measurement into a `baseline` field, `PROFILE_QUIET` silences
  the per-call stderr report.
- Hosted drag-and-drop viewer at
  https://andrewliu0.github.io/Profile_PPX/ — traces are parsed in the
  browser and never uploaded.
