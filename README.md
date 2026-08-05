# Babel Bench

Profile OCaml functions by annotating their `let` bindings, then browse
the results as a library — a wall per source file, a shelf per function,
a book per metric, thickness the fitted per-call cost.

```ocaml
let%profile fib = fun n -> ...
```

Run your program with the trace turned on:

```sh
PROFILE_TRACE=$PWD/babel_trace.json dune exec ./my_program.exe
```

then drag `babel_trace.json` onto the **[hosted viewer]** — no install,
no upload: the file is parsed in your browser and never leaves your
machine.

[hosted viewer]: https://andrewliu0.github.io/Profile_PPX/

## Install

Babel Bench targets the [OxCaml] toolchain and Linux (the runtime reads
`/proc` for OS counters and VMA snapshots). In a `5.2.0+ox` switch:

```sh
opam install babel-bench    # or, before the release lands:
opam pin add babel-bench git+https://github.com/AndrewLiu0/Profile_PPX.git
```

then preprocess with the rewriter — the runtime library is linked
automatically:

```
(executable
 (name my_program)
 (preprocess
  (pps babel-bench)))
```

[OxCaml]: https://oxcaml.org/

## The edit-compare loop

1. Profile once — that run is your baseline.
2. Edit the function.
3. Rerun with the filter pointed at the same trace file:

   ```sh
   PROFILE_ONLY=fib PROFILE_TRACE=$PWD/babel_trace.json dune exec ./my_program.exe
   ```

   Only `fib` is re-benchmarked (everything else runs un-instrumented);
   its previous measurement moves into a `baseline` field inside the same
   file, and every other shelf is untouched.
4. Drop the file on the viewer again: `fib`'s book draws both fits and a
   delta card ("43.8 ms → 12.1 ms, down 72%").

`PROFILE_ONLY` takes comma-separated names, and `file.ml:name` pins a
name to one file. Deleting the trace file starts a fresh, baseline-free
run.

Cross-run comparisons carry machine-state noise — the delta card shows
both fits' R² so a wobbly comparison is visible as one. For small
effects, prefer same-run A/B: profile both variants in one program
(`let%profile fib` and `let%profile fib_v2`) and read the two books side
by side.

## Development

```sh
dune build                 # compile
dune runtest               # run all tests
./demo.sh                  # profile the demo and serve the viewer locally
viewer/serve.sh            # stage + serve the viewer on an existing trace
```

The hosted page is `_site/` staged by `viewer/stage.sh` and published by
`.github/workflows/pages.yml`; `serve.sh` serves the same artifact
locally with a trace beside it.
