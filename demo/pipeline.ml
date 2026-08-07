(* A guided tour of the record-type-count pipeline: every runtime
   intermediate, printed in the order data flows. Run from the root:

   dune build @check dune exec type_table/bin/main.exe -- -o type_table.json
   PROFILE_TYPE_TABLE=$PWD/type_table.json dune exec demo/pipeline.exe

   The compile-time half cannot print from in here: see the ppx rewrite with
   [dune describe pp demo/pipeline.ml], and the typedtree the type_table tool
   reads with [ocamlc -dtypedtree]. Self-contained on purpose - [demo.ml]'s
   types demonstrate reconciliation, while these three exist one-per-rule
   (and an executable module cannot be imported by another anyway).

   The ppx instruments EVERY record literal in every file it preprocesses,
   %profile or not - but [Type_counts.incr] only counts while
   [Babel_bench_runtime.bench] has the gate open ([Type_counts.active]).
   Stages 2-3 open that gate by hand, with the exact call [bench] makes for
   you automatically, to show the mechanism directly. *)

type tag =
  { label : int
  ; weight : int
  }
(* dynamic fields -> incr: always counted, always kept *)

type knob =
  { mutable clicks : int
  ; step : int
  }
(* constant-LOOKING literal, MUTABLE type -> incr_constant, but the join
   keeps it: a mutable-field record allocates fresh every time *)

type unit_box = { u : int }
(* constant literal, immutable type -> incr_constant, and the join drops it:
   the compiler allocated this block once, statically *)

let sink : Obj.t list ref = ref []

(* Escape everything, so the optimizer stack-allocates nothing and the heap
   books stay comparable. *)
let keep v = sink := Obj.repr v :: !sink

(* NOT [%profile]d - calling it plain counts nothing at all; stages 2-3 open
   [Type_counts]'s gate by hand around it to show why. *)
let build_tags n =
  for i = 1 to n do
    keep { label = i; weight = i }
  done
;;

let%profile pipeline_demo n =
  for i = 1 to n do
    keep { label = i; weight = 2 * i };
    keep { clicks = 0; step = 1 };
    keep { u = 7 }
  done;
  List.length !sink
;;

(* Touches every field (and mutates the mutable one) so the demo compiles
   without warning waivers. *)
let checksum (t : tag) (k : knob) (b : unit_box) =
  k.clicks <- k.clicks + 1;
  t.label + t.weight + k.clicks + k.step + b.u
;;

let banner stage title =
  Printf.printf "\n========== STAGE %d - %s ==========\n" stage title
;;

let counters () =
  print_string
    (Babel_bench_runtime.Type_counts.to_string
       (Babel_bench_runtime.Type_counts.create ()))
;;

(* This file's rows of the site->type sidecar, verbatim. *)
let print_our_sites table_file =
  let open Yojson.Safe.Util in
  Yojson.Safe.from_file table_file
  |> member "sites"
  |> to_list
  |> List.filter (fun row ->
    String.starts_with
      ~prefix:"demo/pipeline.ml"
      (member "site" row |> to_string))
  |> fun rows -> print_endline (Yojson.Safe.pretty_to_string (`List rows))
;;

(* This file's shelves of a saved trace: the joined "types" rows next to the
   same window's book total, for reconciling by eye. *)
let print_our_shelves trace_file =
  let open Yojson.Safe.Util in
  Yojson.Safe.from_file trace_file
  |> member "walls"
  |> to_list
  |> List.filter (fun wall ->
    String.equal "demo/pipeline.ml" (member "file" wall |> to_string))
  |> List.concat_map (fun wall -> member "shelves" wall |> to_list)
  |> List.iter (fun shelf ->
    let window =
      member "samples" shelf
      |> to_list
      |> List.fold_left
           (fun acc sample ->
             let words key =
               match member key sample with
               | `Int i -> float_of_int i
               | `Float f -> f
               | _ -> 0.
             in
             acc +. words "minor_words" +. words "major_words")
           0.
    in
    Printf.printf
      "  shelf %s - measured window %.0f words (minor+major):\n%s\n"
      (member "function" shelf |> to_string)
      window
      (Yojson.Safe.pretty_to_string (member "types" shelf)))
;;

let () =
  Babel_bench_runtime.set_default_quota
    (Babel_bench_runtime.Quota.Num_calls 1);
  banner 1 "compile time (not printable from here)";
  Printf.printf
    "  Every literal below was rewritten at build time to\n\
    \  (Babel_bench_runtime.Type_counts.incr[_constant] \
     ~site:\"file:line:col\"; ...) -\n\
    \  unconditionally, %%profile or not. What gates it is stage 2:\n";
  banner 2 "the gate: incr counts nothing until something opens it";
  Printf.printf
    "  build_tags 5, called plain (no bench call on the stack):\n";
  build_tags 5;
  counters ();
  Printf.printf
    "  Babel_bench_runtime.Type_counts.set_active is exactly what \
     Babel_bench_runtime.bench\n\
    \  calls for you around a %%profile call. Opening it by hand around\n\
    \  the SAME build_tags 5 call:\n";
  Babel_bench_runtime.Type_counts.set_active true;
  build_tags 5;
  Babel_bench_runtime.Type_counts.set_active false;
  counters ();
  banner 3 "a window: two snapshots, subtracted (still needs the gate open)";
  Babel_bench_runtime.Type_counts.set_active true;
  let baseline = Babel_bench_runtime.Type_counts.create () in
  build_tags 3;
  let window =
    Babel_bench_runtime.Type_counts.diff
      ~baseline
      ~current:(Babel_bench_runtime.Type_counts.create ())
  in
  Babel_bench_runtime.Type_counts.set_active false;
  print_string (Babel_bench_runtime.Type_counts.to_string window);
  banner 4 "a profiled call (bench brackets the measured run only)";
  Printf.printf "  pipeline_demo 1000 = %d\n" (pipeline_demo 1000);
  Printf.printf "  counters after (note the (constant literal) tags):\n";
  counters ();
  banner 5 "the sidecar: sites resolved from the .cmt typedtree";
  (match Sys.getenv_opt Babel_bench_runtime.Trace.type_table_env_var with
   | None ->
     Printf.printf
       "  %s unset - stage 6 will show raw <site> rows\n"
       Babel_bench_runtime.Trace.type_table_env_var
   | Some table_file -> print_our_sites table_file);
  banner 6 "the join: counts x table -> per-type rows";
  Printf.printf
    "  knob KEPT (constant-looking but mutable), unit_box DROPPED\n\
    \  (constant + immutable = static); the gap under the window total\n\
    \  is the [keep] cons cells (3 per iteration, 2w each) + bracket:\n";
  let preview = "pipeline_trace_preview.json" in
  Babel_bench_runtime.Trace.save ~filename:preview;
  print_our_shelves preview;
  banner 7 "records outside any %profile call are not counted at all";
  let before = Babel_bench_runtime.Type_counts.create () in
  Printf.printf
    "  checksum = %d - built with no bench call anywhere on the stack:\n"
    (checksum { label = 1; weight = 2 } { clicks = 0; step = 1 } { u = 7 });
  match
    Babel_bench_runtime.Type_counts.diff
      ~baseline:before
      ~current:(Babel_bench_runtime.Type_counts.create ())
  with
  | [] ->
    Printf.printf
      "  table unchanged - incr no-op'd on all three of checksum's literals\n"
  | window -> print_string (Babel_bench_runtime.Type_counts.to_string window)
;;
