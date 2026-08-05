(lang dune 3.17)

(name babel-bench)

(generate_opam_files true)

(license MIT)

(authors
 "Andrew Liu <an6reww@gmail.com>"
 "Kenny Frias <kf2792@columbia.edu>")

(maintainers
 "Andrew Liu <an6reww@gmail.com>"
 "Kenny Frias <kf2792@columbia.edu>")

(source
 (github AndrewLiu0/Profile_PPX))

(documentation "https://andrewliu0.github.io/Profile_PPX/")

(package
 (name babel-bench)
 (synopsis
  "Per-function time and memory profiling for let bindings, with a hosted drag-and-drop viewer")
 (description
  "Annotate a let binding with [%profile] and the call is measured in place: per-call time and allocation slopes fitted over geometrically growing batches, OS counters (RSS, page faults, context switches), outstanding allocation sites, and per-record-type construction counts. Runs with PROFILE_TRACE set export a single babel_trace.json; drag it onto the hosted viewer (https://andrewliu0.github.io/Profile_PPX/) to browse the results entirely in the browser. A PROFILE_ONLY rerun re-benchmarks only the named bindings and merges into the same file, so before/after comparison is a single drop. Requires the OxCaml toolchain (ocaml-variants 5.2.0+ox, from the oxcaml opam repository) and Linux (the runtime reads /proc for OS counters and VMA snapshots).")
 (tags
  (profiling benchmarking memory ppx))
 (depends
  (ocaml
   (>= 5.2.0))
  ppxlib
  core
  yojson
  ppx_jane
  (expect_test_helpers_core :with-test)))
