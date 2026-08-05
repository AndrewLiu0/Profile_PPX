# Plan — re-bench loop + hosted viewer

What ships to other people: install `babel-bench` from opam, run your
program with `PROFILE_TRACE`, drag the resulting `babel_trace.json` onto
the **hosted viewer page**. That page plus the opam runtime *is* the
product. The local `serve.sh` flow is ours alone — the dev harness for
building the viewer itself — and end users never see it.

Two invariants keep the local-dev and hosted stories from forking:

- **One viewer bundle.** The hosted page and local serving use the same
  static artifact; they differ only in how the trace gets in
  (drag-and-drop vs XHR from the directory the page is served from).
- **One trace file.** A filtered rerun (`PROFILE_ONLY`) merges into the
  existing `babel_trace.json`, tucking the previous measurement into a
  `baseline` field *inside the same file*. Comparison never involves a
  second file, so the hosted page renders it from a single drop.

`babel_trace.json` is the only contract between runtime and viewer —
that's what lets the two ship separately (opam vs static hosting).

## User flows we're building toward

**Edit-compare (any user, on their machine):**

1. `PROFILE_TRACE=$PWD/babel_trace.json dune exec ./my_program.exe` —
   baseline.
2. Edit `fib` in your editor.
3. `PROFILE_ONLY=fib PROFILE_TRACE=... dune exec ./my_program.exe` — only
   `fib` is re-benchmarked; its old measurement becomes the baseline, every
   other shelf is untouched. The file now contains both measurements.
4. Drag the file onto the hosted page: `fib`'s book shows both fit lines
   and a delta card. (During development we do the same loop against
   `demo/demo.exe` with `serve.sh` and a browser refresh.)

**First look (anyone with a trace):** open the hosted page, drag
`babel_trace.json` onto it, browse. No install, no upload to a server —
the file is parsed in the browser.

**A/B without any new machinery:** profile both variants in one run
(`let%profile fib` and `let%profile fib_v2`) — same process, same machine
conditions, two books side by side.

## Phase 1 — baseline compare in the viewer

The `per_call` slopes and `samples` a shelf carries today gain an optional
`baseline` sibling holding the previous measurement (same shape:
`per_call` + `samples`). Schema design matters now: once published, the
JSON format is API.

- `viewer/trace_data.ml` — parse the optional `baseline` field.
- `viewer/screen_book.ml` — second scatter + fit line in a muted color,
  delta card ("slope 43.8 ms → 12.1 ms, −72%").
- `viewer/screen_lens.ml` / `screen_case.ml` — small "changed" marker on
  books that carry a baseline (nice-to-have, not blocking).

Standalone value: even without Phase 2, a hand-merged file renders a
comparison. Estimate: ~1 day.

## Phase 2 — runtime: filtered re-bench + merge-on-save

- `PROFILE_ONLY=<function_name>` checked in `Runtime.bench`: matching
  bindings are benchmarked, everything else runs un-instrumented (skipping
  each function's full sampling quota is where the time savings are —
  dune's incremental build already handles the compile side).
- `Trace.save` merge semantics: when `PROFILE_TRACE` names an existing
  file, load it; for each re-measured shelf, move the old `per_call` +
  `samples` into `baseline` and write the new measurement; keep all other
  shelves. No `PROFILE_ONLY` + fresh file = today's behavior, unchanged.
- Decide matching semantics for duplicate function names across files
  (probably `file:function` accepted as well as bare `function`).

Estimate: ~1 day. Files: `runtime/runtime.ml`, `runtime/trace.ml`,
`runtime/trace.mli`.

## Phase 3 — hosted static viewer (the page users get)

- `viewer/main.ml` / `app.ml`: when the XHR for `babel_trace.json` 404s,
  show a drop zone / file input instead of the dark-library empty state;
  parse client-side (FileReader) into the same `App.Loaded` state. The
  XHR path stays only so `serve.sh` keeps working during development.
  Estimate: ~half a day.
- CI deploy: a `.github/workflows/` job (none exist yet) that runs
  `dune build --profile release viewer/main.bc.js`, stages like `serve.sh`
  does, and publishes `_site/` to GitHub Pages. The jsoo release build is
  memory-hungry (needs `--effects=double-translation`); verify it fits on
  standard runners. Estimate: ~half a day.
- README: link the hosted page; note that traces never leave the browser.

## Phase 4 — opam release (light package only)

- Publish `babel-bench` = ppx + runtime only. The viewer does **not** go
  to opam — users would pay the bonsai/js_of_ocaml dependency solve and a
  heavy jsoo build from source for something the hosted page gives them
  free. Repo keeps building the viewer for CI/Pages.
- Ensure the dune `public_name`s / `babel-bench.opam` cover exactly the
  ppx and runtime libraries; the viewer stays a private executable.
- The trace schema (including `baseline`) is now versioned surface: add a
  top-level `"version": 1` field and a one-page schema doc, and keep the
  hosted viewer accepting version-1 traces indefinitely.
- Reserve the optional per-metric `model` field before the freeze — the
  multi-predictor regression feature needs it (see `plan-regression.md`,
  Phase C).

## Decided against — local exec integration

One distribution path: static hosting. No `babel-bench view` CLI, no
`--exec` re-bench server, no viewer button that triggers builds.
Re-benchmarking is always the user rerunning their program (step 3 of the
edit-compare flow) and re-dropping the file. Anything exec-shaped would be
a second distribution path to build, document, and keep working — that
cost is the reason it's out, so revisit only if the manual loop proves
painful in practice.

## Open questions

- Where multiple baselines go: keep just one (last run) or a history?
  Start with one; history changes the schema, decide before Phase 4.
- Two-trace diff on the hosted page (drop a second file, or compare a
  colleague's trace): natural Phase 3 follow-up, not scheduled.
- Cross-run noise: temporal comparisons carry machine-state noise; the
  delta card should show both R² values, and the docs should point at the
  same-run A/B pattern for small effects.

## Sequencing

Phase 1 → 2 → 3 are independent of each other in code but land in this
order so each is demoable; Phase 4 gates the opam publish later this
week.
