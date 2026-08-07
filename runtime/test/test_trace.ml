open! Core
open Expect_test_helpers_core

(* [Trace.save]'s merge, exercised on raw JSON: the previous file's shelves
   become baselines of the shelves the fresh run re-measured, and everything
   the run didn't touch survives verbatim. *)

let merge ~previous ~fresh =
  Babel_bench_runtime.Trace.For_testing.merge
    ~previous:(Yojson.Safe.from_string previous)
    ~fresh:(Yojson.Safe.from_string fresh)
  |> Yojson.Safe.pretty_to_string
  |> print_endline
;;

(* A one-shelf wall compact enough to read in expect output. *)
let wall ~file shelves =
  sprintf
    {|{ "file": %S, "shelves": [ %s ] }|}
    file
    (String.concat shelves ~sep:", ")
;;

let shelf ?extra ?baseline ~name ~line ~nanos () =
  let extra = Option.value_map extra ~default:"" ~f:(fun e -> e ^ ", ") in
  let baseline =
    Option.value_map baseline ~default:"" ~f:(fun b ->
      sprintf {|, "baseline": %s|} b)
  in
  sprintf
    {|{ %s"function": %S, "line": %d, "per_call": { "nanos": %g },
        "samples": [ { "runs": 1, "nanos": %g } ]%s }|}
    extra
    name
    line
    nanos
    nanos
    baseline
;;

let walls ws = sprintf {|{ "walls": [ %s ] }|} (String.concat ws ~sep:", ")

let%expect_test "full rerun: every re-measured shelf gains a baseline" =
  merge
    ~previous:
      (walls
         [ wall
             ~file:"demo/demo.ml"
             [ shelf ~name:"fib" ~line:4 ~nanos:100. ()
             ; shelf ~name:"quicksort" ~line:9 ~nanos:500. ()
             ]
         ])
    ~fresh:
      (walls
         [ wall
             ~file:"demo/demo.ml"
             [ shelf ~name:"fib" ~line:4 ~nanos:25. ()
             ; shelf ~name:"quicksort" ~line:9 ~nanos:500. ()
             ]
         ]);
  [%expect
    {|
    {
      "walls": [
        {
          "file": "demo/demo.ml",
          "shelves": [
            {
              "function": "fib",
              "line": 4,
              "per_call": { "nanos": 25 },
              "samples": [ { "runs": 1, "nanos": 25 } ],
              "baseline": {
                "per_call": { "nanos": 100 },
                "samples": [ { "runs": 1, "nanos": 100 } ]
              }
            },
            {
              "function": "quicksort",
              "line": 9,
              "per_call": { "nanos": 500 },
              "samples": [ { "runs": 1, "nanos": 500 } ],
              "baseline": {
                "per_call": { "nanos": 500 },
                "samples": [ { "runs": 1, "nanos": 500 } ]
              }
            }
          ]
        }
      ]
    }
    |}]
;;

let%expect_test "filtered rerun: only fib re-measured; the shelf it left \
                 alone keeps unknown fields and its old baseline"
  =
  merge
    ~previous:
      (walls
         [ wall
             ~file:"demo/demo.ml"
             [ shelf ~name:"fib" ~line:4 ~nanos:100. ()
             ; shelf
                 ~extra:{|"model": { "predictors": [ "one", "runs" ] }|}
                 ~baseline:
                   {|{ "per_call": { "nanos": 900 }, "samples": [] }|}
                 ~name:"quicksort"
                 ~line:9
                 ~nanos:500.
                 ()
             ]
         ])
    ~fresh:
      (walls
         [ wall
             ~file:"demo/demo.ml"
             [ shelf ~name:"fib" ~line:4 ~nanos:25. () ]
         ]);
  [%expect
    {|
    {
      "walls": [
        {
          "file": "demo/demo.ml",
          "shelves": [
            {
              "function": "fib",
              "line": 4,
              "per_call": { "nanos": 25 },
              "samples": [ { "runs": 1, "nanos": 25 } ],
              "baseline": {
                "per_call": { "nanos": 100 },
                "samples": [ { "runs": 1, "nanos": 100 } ]
              }
            },
            {
              "model": { "predictors": [ "one", "runs" ] },
              "function": "quicksort",
              "line": 9,
              "per_call": { "nanos": 500 },
              "samples": [ { "runs": 1, "nanos": 500 } ],
              "baseline": { "per_call": { "nanos": 900 }, "samples": [] }
            }
          ]
        }
      ]
    }
    |}]
;;

let%expect_test "a re-measured shelf's old baseline is dropped: one \
                 baseline deep, last run only"
  =
  merge
    ~previous:
      (walls
         [ wall
             ~file:"demo/demo.ml"
             [ shelf
                 ~baseline:
                   {|{ "per_call": { "nanos": 400 }, "samples": [] }|}
                 ~name:"fib"
                 ~line:4
                 ~nanos:100.
                 ()
             ]
         ])
    ~fresh:
      (walls
         [ wall
             ~file:"demo/demo.ml"
             [ shelf ~name:"fib" ~line:4 ~nanos:25. () ]
         ]);
  [%expect
    {|
    {
      "walls": [
        {
          "file": "demo/demo.ml",
          "shelves": [
            {
              "function": "fib",
              "line": 4,
              "per_call": { "nanos": 25 },
              "samples": [ { "runs": 1, "nanos": 25 } ],
              "baseline": {
                "per_call": { "nanos": 100 },
                "samples": [ { "runs": 1, "nanos": 100 } ]
              }
            }
          ]
        }
      ]
    }
    |}]
;;

let%expect_test "an edited function moved lines: still matched by name, and \
                 the shelf takes the new line"
  =
  merge
    ~previous:
      (walls
         [ wall
             ~file:"demo/demo.ml"
             [ shelf ~name:"fib" ~line:4 ~nanos:100. () ]
         ])
    ~fresh:
      (walls
         [ wall
             ~file:"demo/demo.ml"
             [ shelf ~name:"fib" ~line:11 ~nanos:25. () ]
         ]);
  [%expect
    {|
    {
      "walls": [
        {
          "file": "demo/demo.ml",
          "shelves": [
            {
              "function": "fib",
              "line": 11,
              "per_call": { "nanos": 25 },
              "samples": [ { "runs": 1, "nanos": 25 } ],
              "baseline": {
                "per_call": { "nanos": 100 },
                "samples": [ { "runs": 1, "nanos": 100 } ]
              }
            }
          ]
        }
      ]
    }
    |}]
;;

let%expect_test "duplicate names: the unmoved binding pairs by exact line \
                 first, so the moved one inherits the right history"
  =
  (* Two bindings both named [size]. The line-30 one didn't move; the line-3
     one moved to line 5. If bare-name matching ran first, fresh size@5 could
     steal size@30's measurement. *)
  merge
    ~previous:
      (walls
         [ wall
             ~file:"demo/maps.ml"
             [ shelf ~name:"size" ~line:3 ~nanos:111. ()
             ; shelf ~name:"size" ~line:30 ~nanos:333. ()
             ]
         ])
    ~fresh:
      (walls
         [ wall
             ~file:"demo/maps.ml"
             [ shelf ~name:"size" ~line:5 ~nanos:1. ()
             ; shelf ~name:"size" ~line:30 ~nanos:3. ()
             ]
         ]);
  [%expect
    {|
    {
      "walls": [
        {
          "file": "demo/maps.ml",
          "shelves": [
            {
              "function": "size",
              "line": 5,
              "per_call": { "nanos": 1 },
              "samples": [ { "runs": 1, "nanos": 1 } ],
              "baseline": {
                "per_call": { "nanos": 111 },
                "samples": [ { "runs": 1, "nanos": 111 } ]
              }
            },
            {
              "function": "size",
              "line": 30,
              "per_call": { "nanos": 3 },
              "samples": [ { "runs": 1, "nanos": 3 } ],
              "baseline": {
                "per_call": { "nanos": 333 },
                "samples": [ { "runs": 1, "nanos": 333 } ]
              }
            }
          ]
        }
      ]
    }
    |}]
;;

let%expect_test "new function appears baseline-free; a deleted function's \
                 shelf survives; walls new to the run are appended"
  =
  merge
    ~previous:
      (walls
         [ wall
             ~file:"demo/demo.ml"
             [ shelf ~name:"gone" ~line:2 ~nanos:100. () ]
         ])
    ~fresh:
      (walls
         [ wall
             ~file:"demo/demo.ml"
             [ shelf ~name:"flob" ~line:8 ~nanos:25. () ]
         ; wall
             ~file:"demo/maps.ml"
             [ shelf ~name:"size" ~line:3 ~nanos:7. () ]
         ]);
  [%expect
    {|
    {
      "walls": [
        {
          "file": "demo/demo.ml",
          "shelves": [
            {
              "function": "gone",
              "line": 2,
              "per_call": { "nanos": 100 },
              "samples": [ { "runs": 1, "nanos": 100 } ]
            },
            {
              "function": "flob",
              "line": 8,
              "per_call": { "nanos": 25 },
              "samples": [ { "runs": 1, "nanos": 25 } ]
            }
          ]
        },
        {
          "file": "demo/maps.ml",
          "shelves": [
            {
              "function": "size",
              "line": 3,
              "per_call": { "nanos": 7 },
              "samples": [ { "runs": 1, "nanos": 7 } ]
            }
          ]
        }
      ]
    }
    |}]
;;

let%expect_test "the previous shelf's models ride into the baseline, so the \
                 viewer can score the old fit the way it scores the new"
  =
  merge
    ~previous:
      (walls
         [ wall
             ~file:"demo/demo.ml"
             [ shelf
                 ~extra:
                   {|"models": { "nanos": { "predictors": [ "one", "runs" ],
                                           "coefficients": [ 3.0, 100.0 ] } }|}
                 ~name:"fib"
                 ~line:4
                 ~nanos:100.
                 ()
             ]
         ])
    ~fresh:
      (walls
         [ wall
             ~file:"demo/demo.ml"
             [ shelf ~name:"fib" ~line:4 ~nanos:25. () ]
         ]);
  [%expect
    {|
    {
      "walls": [
        {
          "file": "demo/demo.ml",
          "shelves": [
            {
              "function": "fib",
              "line": 4,
              "per_call": { "nanos": 25 },
              "samples": [ { "runs": 1, "nanos": 25 } ],
              "baseline": {
                "per_call": { "nanos": 100 },
                "samples": [ { "runs": 1, "nanos": 100 } ],
                "models": {
                  "nanos": {
                    "predictors": [ "one", "runs" ],
                    "coefficients": [ 3.0, 100.0 ]
                  }
                }
              }
            }
          ]
        }
      ]
    }
    |}]
;;

let%expect_test "each shelf keeps the harness_floor of the run that \
                 measured it: the fresh shelf its own, the baseline the \
                 previous run's"
  =
  merge
    ~previous:
      (walls
         [ wall
             ~file:"demo/demo.ml"
             [ shelf
                 ~extra:{|"harness_floor": { "nanos": 30.0 }|}
                 ~name:"fib"
                 ~line:4
                 ~nanos:100.
                 ()
             ]
         ])
    ~fresh:
      (walls
         [ wall
             ~file:"demo/demo.ml"
             [ shelf
                 ~extra:{|"harness_floor": { "nanos": 24.8 }|}
                 ~name:"fib"
                 ~line:4
                 ~nanos:25.
                 ()
             ]
         ]);
  [%expect
    {|
    {
      "walls": [
        {
          "file": "demo/demo.ml",
          "shelves": [
            {
              "harness_floor": { "nanos": 24.8 },
              "function": "fib",
              "line": 4,
              "per_call": { "nanos": 25 },
              "samples": [ { "runs": 1, "nanos": 25 } ],
              "baseline": {
                "per_call": { "nanos": 100 },
                "samples": [ { "runs": 1, "nanos": 100 } ],
                "harness_floor": { "nanos": 30.0 }
              }
            }
          ]
        }
      ]
    }
    |}]
;;

let%expect_test "wall-level fields only the previous file carries survive \
                 the merge"
  =
  merge
    ~previous:
      (sprintf
         {|{ "walls": [ { "file": "demo/demo.ml", "annotation": "hand-noted",
                          "shelves": [ %s ] } ] }|}
         (shelf ~name:"fib" ~line:4 ~nanos:100. ()))
    ~fresh:
      (walls
         [ wall
             ~file:"demo/demo.ml"
             [ shelf ~name:"fib" ~line:4 ~nanos:25. () ]
         ]);
  [%expect
    {|
    {
      "walls": [
        {
          "file": "demo/demo.ml",
          "shelves": [
            {
              "function": "fib",
              "line": 4,
              "per_call": { "nanos": 25 },
              "samples": [ { "runs": 1, "nanos": 25 } ],
              "baseline": {
                "per_call": { "nanos": 100 },
                "samples": [ { "runs": 1, "nanos": 100 } ]
              }
            }
          ],
          "annotation": "hand-noted"
        }
      ]
    }
    |}]
;;

let%expect_test "the writing runtime's version wins the merge; top-level \
                 fields only the previous file carries survive"
  =
  merge
    ~previous:
      (sprintf
         {|{ "version": 1, "written_by": "an older runtime",
             "walls": [ %s ] }|}
         (wall
            ~file:"demo/demo.ml"
            [ shelf ~name:"fib" ~line:4 ~nanos:100. () ]))
    ~fresh:
      (sprintf
         {|{ "version": 1, "walls": [ %s ] }|}
         (wall
            ~file:"demo/demo.ml"
            [ shelf ~name:"fib" ~line:4 ~nanos:25. () ]));
  [%expect
    {|
    {
      "version": 1,
      "walls": [
        {
          "file": "demo/demo.ml",
          "shelves": [
            {
              "function": "fib",
              "line": 4,
              "per_call": { "nanos": 25 },
              "samples": [ { "runs": 1, "nanos": 25 } ],
              "baseline": {
                "per_call": { "nanos": 100 },
                "samples": [ { "runs": 1, "nanos": 100 } ]
              }
            }
          ]
        }
      ],
      "written_by": "an older runtime"
    }
    |}]
;;

let%expect_test "a file that parses as JSON but is not a trace refuses to \
                 merge (save then falls back to a fresh write)"
  =
  require_does_raise (fun () ->
    Babel_bench_runtime.Trace.For_testing.merge
      ~previous:(Yojson.Safe.from_string {|{ "not_walls": [] }|})
      ~fresh:(Yojson.Safe.from_string {|{ "walls": [] }|}));
  [%expect {| ("Trace.merge: missing field" (name walls)) |}]
;;
