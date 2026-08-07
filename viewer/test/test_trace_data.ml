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
          (harness_floor ())
          (models        ())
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
          (harness_floor ())
          (models        ())
          (summary       ())
          (samples (((runs 3) (metrics ((nanos 1470))))))
          (baseline ((
            (per_call ((nanos 1960)))
            (samples (((runs 3) (metrics ((nanos 6198))))))
            (models        ())
            (harness_floor ()))))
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
    ; harness_floor = None
    ; models = []
    ; summary = []
    ; samples = []
    ; baseline =
        Some
          { Trace_data.Baseline.per_call = [ "nanos", 1960. ]
          ; samples = []
          ; models = []
          ; harness_floor = None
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

let%expect_test "harness_floor parses from shelf and baseline; \
                 at_harness_floor fires only within proximity of the floor"
  =
  parse
    {|{ "walls": [
         { "file": "demo/demo.ml",
           "shelves": [
             { "function": "literally_just_adding", "line": 22,
               "per_call": { "nanos": 26.1 },
               "harness_floor": { "nanos": 24.8 },
               "samples": [],
               "baseline":
                 { "per_call": { "nanos": 30.0 },
                   "harness_floor": { "nanos": 31.5 } } } ] } ] }|};
  [%expect
    {|
    ((
      walls ((
        (file demo/demo.ml)
        (shelves ((
          (function_name literally_just_adding)
          (line          22)
          (per_call ((nanos 26.1)))
          (harness_floor (24.8))
          (models  ())
          (summary ())
          (samples ())
          (baseline ((
            (per_call ((nanos 30)))
            (samples ())
            (models  ())
            (harness_floor (31.5)))))
          (leaks ())
          (sizes ())
          (types ()))))))))
    |}];
  let shelf floor nanos =
    { Trace_data.Shelf.function_name = "f"
    ; line = 1
    ; per_call = [ "nanos", nanos ]
    ; harness_floor = floor
    ; models = []
    ; summary = []
    ; samples = []
    ; baseline = None
    ; leaks = []
    ; sizes = []
    ; types = []
    }
  in
  (* within 2x the floor: harness; well above it: signal; no floor in the
     trace: never accused *)
  List.iter
    [ shelf (Some 24.8) 26.1; shelf (Some 24.8) 1960.; shelf None 26.1 ]
    ~f:(fun s ->
      print_s [%sexp (Trace_data.Shelf.at_harness_floor s : bool)]);
  [%expect {|
    true
    false
    false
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
          (harness_floor ())
          (models        ())
          (summary       ())
          (samples       ())
          (baseline ((
            (per_call ((nanos 1960)))
            (samples       ())
            (models        ())
            (harness_floor ()))))
          (leaks ())
          (sizes ())
          (types ()))))))))
    |}]
;;
