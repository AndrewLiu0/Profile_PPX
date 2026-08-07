open! Core

(* The naming helpers are where the .cmt reader has been bitten twice already
   (a single '_' inside a module name defeating a rindex hunt; dune's
   executable wrapper leaking into display names), so they get the direct
   tests. The filesystem/typedtree halves are exercised end to end by the
   demo run instead - they need a real build tree. *)

let%expect_test "display_unit_name undoes dune's mangling" =
  List.iter
    [ "dune__exe__Demo"
    ; "runtime__Trace"
    ; "runtime__Sample_structure"
    ; "sample_structure"
    ; "runtime__"
    ; "main"
    ]
    ~f:(fun base ->
      printf "%-28s -> %s\n" base (Type_table.display_unit_name base));
  [%expect
    {|
    dune__exe__Demo              -> Demo
    runtime__Trace               -> Runtime.Trace
    runtime__Sample_structure    -> Runtime.Sample_structure
    sample_structure             -> Sample_structure
    runtime__                    -> Runtime
    main                         -> Main
    |}]
;;

let%expect_test "normalize_path_name canonicalizes cross-unit access paths" =
  List.iter
    [ "Dune__exe.A.point"
      (* exe wrapper: dropped, matches unit A's own rows *)
    ; "Runtime__Sample_structure.t" (* mangled lib head: dotted *)
    ; "Mylib.A.point" (* already canonical *)
    ; "Sample_structure.t" (* unmangled alias head: untouched *)
    ; "Stdlib.Gc.Memprof.tracker"
    ]
    ~f:(fun path ->
      printf "%-30s -> %s\n" path (Type_table.normalize_path_name path));
  [%expect
    {|
    Dune__exe.A.point              -> A.point
    Runtime__Sample_structure.t    -> Runtime.Sample_structure.t
    Mylib.A.point                  -> Mylib.A.point
    Sample_structure.t             -> Sample_structure.t
    Stdlib.Gc.Memprof.tracker      -> Stdlib.Gc.Memprof.tracker
    |}]
;;

let%expect_test "words are header-free, and unboxed means zero" =
  let words fields representation =
    Type_table.words_of_representation ~fields representation
  in
  printf "float 2f  -> %d\n" (words 2 Types.Record_float);
  printf "ufloat 3f -> %d\n" (words 3 Types.Record_ufloat);
  printf "unboxed   -> %d\n" (words 1 Types.Record_unboxed);
  [%expect
    {|
    float 2f  -> 2
    ufloat 3f -> 3
    unboxed   -> 0
    |}]
;;
