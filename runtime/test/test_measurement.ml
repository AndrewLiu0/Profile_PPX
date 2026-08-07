open! Core
module Measurement = Babel_bench_runtime.Measurement

(* Fabricated measurements: each row is one sample's (runs, nanos, minor_gcs)
   columns, every other counter zero. Exact small integers keep the linear
   algebra reproducible down to the printed digit. *)
let measurement rows = Measurement.For_testing.measurement ~name:"test" rows

let print_coefficients coefficients =
  List.iter coefficients ~f:(fun (name, c) -> printf "%s = %.2f\n" name c)
;;

let print_selected m ~metric =
  let fitted : Measurement.Fitted_model.t =
    List.Assoc.find_exn
      (Measurement.selected_models m)
      metric
      ~equal:String.equal
  in
  printf "predictors: %s\n" (String.concat fitted.model.predictors ~sep:" ");
  print_coefficients fitted.coefficients
;;

let%expect_test "legacy single-predictor fit is the through-origin closed \
                 form"
  =
  (* slope = sum (x * y) / sum (x * x) = (1*2 + 2*3 + 3*5) / (1 + 4 + 9) =
     23/14. No intercept: that is the documented legacy model. *)
  let m = measurement [ 1, 2, 0; 2, 3, 0; 3, 5, 0 ] in
  let coefficients =
    Measurement.fit m { response = "nanos"; predictors = [ "runs" ] }
  in
  List.iter coefficients ~f:(fun (name, c) -> printf "%s = %.4f\n" name c);
  [%expect {| runs = 1.6429 |}]
;;

let%expect_test "one + runs on pure overhead: intercept takes it all" =
  (* The alloc_large shape: y is 3 at runs 0, 1 and 2 — including the runs =
     0 batch, so the 3 is per-batch overhead, not per-call cost.
     Through-origin OLS used to smear this into a fake slope. *)
  let m = measurement [ 0, 3, 0; 1, 3, 0; 2, 3, 0 ] in
  print_coefficients
    (Measurement.fit m (Measurement.Model.per_call ~response:"nanos"));
  printf "per-call nanos = %.2f\n" (Measurement.ns_per_call m);
  [%expect
    {|
    one = 3.00
    runs = 0.00
    per-call nanos = 0.00
    |}]
;;

let%expect_test "one + runs recovers an exact affine law" =
  (* y = 5 + 2 * runs, exactly. *)
  let m = measurement [ 0, 5, 0; 1, 7, 0; 3, 11, 0 ] in
  print_coefficients
    (Measurement.fit m (Measurement.Model.per_call ~response:"nanos"));
  [%expect {|
    one = 5.00
    runs = 2.00
    |}]
;;

let%expect_test "three predictors recover an exact three-term law" =
  (* y = 1 * one + 2 * runs + 10 * minor_gcs, with the gcs column not
     collinear with runs. *)
  let m = measurement [ 0, 1, 0; 1, 3, 0; 2, 15, 1; 3, 17, 1; 4, 39, 3 ] in
  print_coefficients
    (Measurement.fit
       m
       { response = "nanos"; predictors = [ "one"; "runs"; "minor_gcs" ] });
  [%expect {|
    one = 1.00
    runs = 2.00
    minor_gcs = 10.00
    |}]
;;

let%expect_test "selection skips a collinear nuisance instead of crashing" =
  (* minor_gcs duplicates runs exactly, so one + runs + minor_gcs is
     singular; the candidate is skipped and one + runs wins. *)
  let m = measurement [ 0, 3, 0; 1, 5, 1; 2, 7, 2; 3, 9, 3; 4, 11, 4 ] in
  print_selected m ~metric:"nanos";
  [%expect {|
    predictors: one runs
    one = 3.00
    runs = 2.00
    |}]
;;

let%expect_test "selection rejects a nuisance that explains nothing" =
  (* y = 300 + 200 * runs + fixed small noise; the minor_gcs column has a
     pattern but no relationship to y, so BIC's penalty throws it out. *)
  let rows =
    [ 0, 301, 0
    ; 1, 499, 1
    ; 2, 702, 0
    ; 3, 898, 2
    ; 4, 1100, 1
    ; 5, 1301, 0
    ; 6, 1499, 2
    ; 7, 1702, 1
    ; 8, 1898, 0
    ; 9, 2100, 2
    ]
  in
  print_selected (measurement rows) ~metric:"nanos";
  [%expect
    {|
    predictors: one runs
    one = 300.33
    runs = 199.93
    |}]
;;

let%expect_test "selection accepts a nuisance that really explains time" =
  (* y = 3 + 2 * runs + 50 * minor_gcs, exactly: the model with the gcs term
     fits perfectly and the runs coefficient stays the honest 2. *)
  let rows =
    [ 0, 3, 0
    ; 1, 55, 1
    ; 2, 7, 0
    ; 3, 109, 2
    ; 4, 61, 1
    ; 5, 13, 0
    ; 6, 115, 2
    ; 7, 67, 1
    ; 8, 19, 0
    ; 9, 121, 2
    ]
  in
  print_selected (measurement rows) ~metric:"nanos";
  [%expect
    {|
    predictors: one runs minor_gcs
    one = 3.00
    runs = 2.00
    minor_gcs = 50.00
    |}]
;;

(* Mirror of the runtime's BIC, so the tie test can show both raw scores next
   to the choice it is asserting about. *)
let bic rows coefficients =
  let column (runs, _, minor_gcs) name =
    match name with
    | "one" -> 1.
    | "runs" -> Float.of_int runs
    | "minor_gcs" -> Float.of_int minor_gcs
    | _ -> failwith name
  in
  let rss =
    List.fold rows ~init:0. ~f:(fun acc ((_, nanos, _) as row) ->
      let predicted =
        List.fold coefficients ~init:0. ~f:(fun acc (name, c) ->
          acc +. (c *. column row name))
      in
      let residual = Float.of_int nanos -. predicted in
      acc +. (residual *. residual))
  in
  let n = Float.of_int (List.length rows) in
  let k = Float.of_int (List.length coefficients) in
  (n *. Float.log (rss /. n)) +. (k *. Float.log n)
;;

let%expect_test "within 2 BIC of the minimum, the smaller model wins" =
  (* The gcs term buys a slightly better raw BIC — but by less than 2 points,
     so selection keeps the smaller one + runs model. *)
  let rows =
    [ 0, 6, 0
    ; 1, 4, 1
    ; 2, 8, 0
    ; 3, 8, 2
    ; 4, 14, 1
    ; 5, 16, 0
    ; 6, 16, 2
    ; 7, 15, 1
    ; 8, 21, 0
    ; 9, 21, 2
    ]
  in
  let m = measurement rows in
  let small =
    Measurement.fit m { response = "nanos"; predictors = [ "one"; "runs" ] }
  in
  let big =
    Measurement.fit
      m
      { response = "nanos"; predictors = [ "one"; "runs"; "minor_gcs" ] }
  in
  printf "bic one+runs           = %.2f\n" (bic rows small);
  printf "bic one+runs+minor_gcs = %.2f\n" (bic rows big);
  print_selected m ~metric:"nanos";
  [%expect
    {|
    bic one+runs           = 15.66
    bic one+runs+minor_gcs = 14.50
    predictors: one runs
    one = 4.31
    runs = 1.91
    |}]
;;

let%expect_test "models_to_yojson: every metric gets its model; an exact \
                 fit omits bic"
  =
  (* y = 5 + 2 * runs exactly, all memory counters zero: every RSS is 0, so
     no metric may carry a "bic" key (JSON cannot spell -inf). *)
  let m = measurement [ 0, 5, 0; 1, 7, 0; 3, 11, 0 ] in
  print_endline
    (Yojson.Safe.pretty_to_string (Measurement.models_to_yojson m));
  [%expect
    {|
    {
      "nanos": { "predictors": [ "one", "runs" ], "coefficients": [ 5.0, 2.0 ] },
      "minor_allocs": {
        "predictors": [ "one", "runs" ],
        "coefficients": [ 0.0, -0.0 ]
      },
      "minor_words": {
        "predictors": [ "one", "runs" ],
        "coefficients": [ 0.0, -0.0 ]
      },
      "major_allocs": {
        "predictors": [ "one", "runs" ],
        "coefficients": [ 0.0, -0.0 ]
      },
      "major_words": {
        "predictors": [ "one", "runs" ],
        "coefficients": [ 0.0, -0.0 ]
      },
      "minor_gcs": {
        "predictors": [ "one", "runs" ],
        "coefficients": [ 0.0, -0.0 ]
      },
      "major_gcs": {
        "predictors": [ "one", "runs" ],
        "coefficients": [ 0.0, -0.0 ]
      },
      "live_words": {
        "predictors": [ "one", "runs" ],
        "coefficients": [ 0.0, -0.0 ]
      },
      "live_allocs": {
        "predictors": [ "one", "runs" ],
        "coefficients": [ 0.0, -0.0 ]
      }
    }
    |}]
;;

let%expect_test "the report carries overhead and nuisance terms" =
  let overhead_only = measurement [ 0, 3, 0; 1, 3, 0; 2, 3, 0 ] in
  print_endline (Measurement.to_string_hum overhead_only);
  let with_nuisance =
    measurement
      [ 0, 3, 0
      ; 1, 55, 1
      ; 2, 7, 0
      ; 3, 109, 2
      ; 4, 61, 1
      ; 5, 13, 0
      ; 6, 115, 2
      ; 7, 67, 1
      ; 8, 19, 0
      ; 9, 121, 2
      ]
  in
  print_endline (Measurement.to_string_hum with_nuisance);
  [%expect
    {|
    test: 0.00ns/call + 3.00ns overhead/batch (3 samples)
    test: 0.00 peak_heap_words
    test: 2.00ns/call + 3.00ns overhead/batch (10 samples) (+ 50.00ns/minor_gc)
    test: 0.09 minor_gcs/call + 0.49 overhead/batch
    test: 0.00 peak_heap_words
    |}]
;;

let%expect_test "negative coefficients scale their unit and carry their sign"
  =
  (* Negative intercepts are routine (the intercept is free to undercut the
     runs = 0 batch); a -2ms one must print as "- 2.00ms", scaled like its
     positive twin — never unscaled as "+ -2000000.00ns". Same for a negative
     nuisance coefficient. *)
  let negative_overhead =
    measurement [ 0, -2_000_000, 0; 1, -1_995_000, 0; 2, -1_990_000, 0 ]
  in
  print_endline (Measurement.to_string_hum negative_overhead);
  (* y = 3 + 2*runs - 50*minor_gcs, exactly. *)
  let negative_nuisance =
    measurement
      [ 0, 3, 0
      ; 1, -45, 1
      ; 2, 7, 0
      ; 3, -91, 2
      ; 4, -39, 1
      ; 5, 13, 0
      ; 6, -85, 2
      ; 7, -33, 1
      ; 8, 19, 0
      ; 9, -79, 2
      ]
  in
  print_endline (Measurement.to_string_hum negative_nuisance);
  [%expect
    {|
    test: 5.00us/call - 2.00ms overhead/batch (3 samples)
    test: 0.00 peak_heap_words
    test: 2.00ns/call + 3.00ns overhead/batch (10 samples) (- 50.00ns/minor_gc)
    test: 0.09 minor_gcs/call + 0.49 overhead/batch
    test: 0.00 peak_heap_words
    |}]
;;
