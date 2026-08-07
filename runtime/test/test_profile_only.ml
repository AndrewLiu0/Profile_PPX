open! Core

(* The PROFILE_ONLY pattern language: bare names match anywhere,
   [file:function] pins to a file by full path or [/]-boundary suffix.
   [first_match] names the pattern that fired — what
   [Babel_bench_runtime.bench] records so unfired patterns can warn at exit. *)

let show ~filter cases =
  let t = Babel_bench_runtime.Profile_only.of_string filter in
  List.iter cases ~f:(fun (file, function_name) ->
    printf
      "%-24s %-10s %s\n"
      file
      function_name
      (match
         Babel_bench_runtime.Profile_only.first_match t ~file ~function_name
       with
       | Some pattern -> "matches " ^ pattern
       | None -> "no"))
;;

let%expect_test "a bare name matches that function in any file" =
  show
    ~filter:"fib"
    [ "demo/demo.ml", "fib"; "demo/maps.ml", "fib"; "demo/demo.ml", "fib2" ];
  [%expect
    {|
    demo/demo.ml             fib        matches fib
    demo/maps.ml             fib        matches fib
    demo/demo.ml             fib2       no
    |}]
;;

let%expect_test "file:function pins to the file, by full path or basename" =
  show
    ~filter:"demo.ml:fib"
    [ "demo/demo.ml", "fib"; "demo/maps.ml", "fib"; "demo.ml", "fib" ];
  [%expect
    {|
    demo/demo.ml             fib        matches demo.ml:fib
    demo/maps.ml             fib        no
    demo.ml                  fib        matches demo.ml:fib
    |}];
  show
    ~filter:"demo/demo.ml:fib"
    [ "demo/demo.ml", "fib"; "lib/demo/demo.ml", "fib" ];
  [%expect
    {|
    demo/demo.ml             fib        matches demo/demo.ml:fib
    lib/demo/demo.ml         fib        matches demo/demo.ml:fib
    |}]
;;

let%expect_test "the file suffix only matches at a / boundary" =
  show ~filter:"o.ml:fib" [ "demo/demo.ml", "fib"; "demo/o.ml", "fib" ];
  [%expect
    {|
    demo/demo.ml             fib        no
    demo/o.ml                fib        matches o.ml:fib
    |}]
;;

let%expect_test "comma-separated patterns, whitespace ignored, first hit \
                 names itself"
  =
  show
    ~filter:" fib , maps.ml:size "
    [ "demo/demo.ml", "fib"
    ; "demo/maps.ml", "size"
    ; "demo/demo.ml", "size"
    ; "demo/maps.ml", "quicksort"
    ];
  [%expect
    {|
    demo/demo.ml             fib        matches fib
    demo/maps.ml             size       matches maps.ml:size
    demo/demo.ml             size       no
    demo/maps.ml             quicksort  no
    |}]
;;

let%expect_test "colon edges: whitespace around the colon is noise, an \
                 empty file side degrades to a bare name, a pattern naming \
                 no function is dropped"
  =
  show
    ~filter:"demo.ml: fib, :size, sort:"
    [ "demo/demo.ml", "fib"
    ; "demo/maps.ml", "size"
    ; "demo/sorting.ml", "sort"
    ];
  [%expect
    {|
    demo/demo.ml             fib        matches demo.ml: fib
    demo/maps.ml             size       matches :size
    demo/sorting.ml          sort       no
    |}];
  print_s
    [%sexp
      (Babel_bench_runtime.Profile_only.pattern_texts
         (Babel_bench_runtime.Profile_only.of_string
            "demo.ml: fib, :size, sort:")
       : string list)];
  [%expect {| ("demo.ml: fib" :size) |}]
;;

let%expect_test "an all-whitespace filter matches nothing (from_env treats \
                 it as unset before it gets here)"
  =
  show ~filter:" , " [ "demo/demo.ml", "fib" ];
  [%expect {| demo/demo.ml             fib        no |}]
;;
