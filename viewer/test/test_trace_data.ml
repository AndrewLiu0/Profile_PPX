open! Core
open Expect_test_helpers_core

(* The viewer's half of the babel_trace.json contract, on the shapes the
   runtime writes: with and without the [baseline] a merge-on-save adds. *)

let parse text =
  match Trace_data.parse text with
  | Ok t -> print_s [%sexp (t : Trace_data.t)]
  | Error e -> print_endline ("parse error: " ^ e)
;;

let%expect_test "a shelf without baseline parses to None (traces from \
                 before the merge, and fresh runs)"
  =
  parse
    {|{ "walls": [
         { "file": "demo/demo.ml",
           "shelves": [
             { "function": "fib", "line": 4,
               "per_call": { "nanos": 1960.0, "minor_words": 12.04 },
               "summary": { "peak_heap_words": 2611200.0 },
               "samples": [ { "runs": 3, "nanos": 6198.0 } ] } ] } ] }|};
  [%expect
    {|
    ((
      walls ((
        (file demo/demo.ml)
        (shelves ((
          (function_name fib)
          (line          4)
          (per_call (
            (nanos       1960)
            (minor_words 12.04)))
          (models ())
          (summary ((peak_heap_words 2611200)))
          (samples (((runs 3) (metrics ((nanos 6198))))))
          (baseline ())
          (leaks    ())
          (sizes    ())
          (types    ()))))))))
    |}]
;;

let%expect_test "a merged shelf carries its previous per_call and samples" =
  parse
    {|{ "walls": [
         { "file": "demo/demo.ml",
           "shelves": [
             { "function": "fib", "line": 4,
               "per_call": { "nanos": 490.0 },
               "samples": [ { "runs": 3, "nanos": 1470.0 } ],
               "baseline":
                 { "per_call": { "nanos": 1960.0 },
                   "samples": [ { "runs": 3, "nanos": 6198.0 } ] } } ] } ] }|};
  [%expect
    {|
    ((
      walls ((
        (file demo/demo.ml)
        (shelves ((
          (function_name fib)
          (line          4)
          (per_call ((nanos 490)))
          (models  ())
          (summary ())
          (samples (((runs 3) (metrics ((nanos 1470))))))
          (baseline ((
            (per_call ((nanos 1960)))
            (samples (((runs 3) (metrics ((nanos 6198))))))
            (models ()))))
          (leaks ())
          (sizes ())
          (types ()))))))))
    |}]
;;

let%expect_test "baseline_slope finds the previous slope for a metric the \
                 baseline measured, and nothing otherwise"
  =
  let shelf =
    { Trace_data.Shelf.function_name = "fib"
    ; line = 4
    ; per_call = [ "nanos", 490. ]
    ; models = []
    ; summary = []
    ; samples = []
    ; baseline =
        Some
          { Trace_data.Baseline.per_call = [ "nanos", 1960. ]
          ; samples = []
          ; models = []
          }
    ; leaks = []
    ; sizes = []
    ; types = []
    }
  in
  print_s
    [%sexp
      (Trace_data.Shelf.baseline_slope shelf ~metric:"nanos" : float option)];
  print_s
    [%sexp
      (Trace_data.Shelf.baseline_slope shelf ~metric:"minor_words"
       : float option)];
  print_s
    [%sexp
      (Trace_data.Shelf.baseline_slope
         { shelf with baseline = None }
         ~metric:"nanos"
       : float option)];
  [%expect {|
    (1960)
    ()
    ()
    |}]
;;

let%expect_test "a hand-merged baseline may omit samples or per_call; both \
                 read as empty rather than failing the whole trace"
  =
  parse
    {|{ "walls": [
         { "file": "demo/demo.ml",
           "shelves": [
             { "function": "fib", "line": 4,
               "per_call": { "nanos": 490.0 },
               "samples": [],
               "baseline": { "per_call": { "nanos": 1960.0 } } } ] } ] }|};
  [%expect
    {|
    ((
      walls ((
        (file demo/demo.ml)
        (shelves ((
          (function_name fib)
          (line          4)
          (per_call ((nanos 490)))
          (models  ())
          (summary ())
          (samples ())
          (baseline ((
            (per_call ((nanos 1960)))
            (samples ())
            (models  ()))))
          (leaks ())
          (sizes ())
          (types ()))))))))
    |}]
;;
