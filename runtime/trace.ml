open Core

type entry =
  { file : string
  ; line : int
  ; function_name : string
  ; measurement : Measurement.t
  }

(* Prepended as measurements finish, so this holds them newest-first. *)
let entries : entry list ref = ref []

let record ~file ~line ~function_name measurement =
  entries := { file; line; function_name; measurement } :: !entries
;;

let env_var = "PROFILE_TRACE"

(* babel_trace.json: a wall per source file in first-measured order, a shelf
   per profiled binding sorted by line. A binding measured more than once
   (the profiled function re-entered from the top level) keeps only its
   latest measurement — one shelf per binding is the contract. *)
let to_yojson () : Yojson.Safe.t =
  let in_order = List.rev !entries in
  let shelf_key e = e.file, e.line, e.function_name in
  let key_equal (file, line, name) (file', line', name') =
    String.equal file file' && line = line' && String.equal name name'
  in
  let latest_per_shelf =
    List.fold in_order ~init:[] ~f:(fun acc e ->
      (shelf_key e, e)
      :: List.Assoc.remove acc (shelf_key e) ~equal:key_equal)
    |> List.rev_map ~f:snd
  in
  let files_in_order =
    List.fold latest_per_shelf ~init:[] ~f:(fun acc e ->
      if List.mem acc e.file ~equal:String.equal then acc else e.file :: acc)
    |> List.rev
  in
  let shelf_to_json e =
    `Assoc
      [ "function", `String e.function_name
      ; "line", `Int e.line
      ; "per_call", Measurement.per_call_to_yojson e.measurement
      ; "models", Measurement.models_to_yojson e.measurement
      ; "summary", Measurement.summary_to_yojson e.measurement
      ; "samples", Measurement.samples_to_yojson e.measurement
      ]
  in
  let wall_to_json file =
    let shelves =
      List.filter latest_per_shelf ~f:(fun e -> String.equal e.file file)
      |> List.sort ~compare:(fun a b -> Int.compare a.line b.line)
    in
    `Assoc
      [ "file", `String file
      ; "shelves", `List (List.map shelves ~f:shelf_to_json)
      ]
  in
  `Assoc [ "walls", `List (List.map files_in_order ~f:wall_to_json) ]
;;

(* ——— Merge-on-save ———

   When [save] finds an existing trace at [filename], the fresh run merges
   into it instead of replacing it: every shelf measured this run tucks the
   file's previous measurement into its ["baseline"] field, and everything
   the run did not measure — shelves filtered out by PROFILE_ONLY, whole
   walls, fields this writer doesn't know about — rides along verbatim. That
   keeps comparison inside one file, which is what lets the hosted viewer
   render a before/after from a single drop.

   The merge works on raw JSON rather than re-parsing into typed values: a
   shelf written by a newer (or older) runtime keeps whatever fields it
   carries. *)

let member name = function
  | `Assoc fields -> List.Assoc.find fields name ~equal:String.equal
  | _ -> None
;;

let member_exn name json =
  match member name json with
  | Some v -> v
  | None -> raise_s [%message "Trace.merge: missing field" (name : string)]
;;

let to_list_exn = function
  | `List l -> l
  | _ -> raise_s [%message "Trace.merge: expected a list"]
;;

let to_string_exn = function
  | `String s -> s
  | _ -> raise_s [%message "Trace.merge: expected a string"]
;;

let to_int_exn = function
  | `Int i -> i
  | _ -> raise_s [%message "Trace.merge: expected an int"]
;;

let wall_file w = to_string_exn (member_exn "file" w)
let wall_shelves w = to_list_exn (member_exn "shelves" w)
let shelf_function s = to_string_exn (member_exn "function" s)
let shelf_line s = to_int_exn (member_exn "line" s)

(* The previous shelf backing a fresh one is matched by function name: an
   edited function usually moves lines, so the line can't be identity. Exact
   (function, line) pairs claim first, so when a file profiles two bindings
   with the same name (nested modules) the unmoved one can't steal the
   other's history; leftovers pair by name in shelf order. Each previous
   shelf backs at most one fresh shelf. *)
let pair_with_previous ~previous_shelves ~fresh_shelves =
  let claimed = Array.create ~len:(List.length previous_shelves) false in
  let claim ~accept fresh_shelf =
    List.findi previous_shelves ~f:(fun i prev ->
      (not claimed.(i)) && accept ~prev ~fresh:fresh_shelf)
    |> Option.map ~f:(fun (i, prev) ->
      claimed.(i) <- true;
      prev)
  in
  let same_name ~prev ~fresh =
    String.equal (shelf_function prev) (shelf_function fresh)
  in
  let exact ~prev ~fresh =
    same_name ~prev ~fresh && shelf_line prev = shelf_line fresh
  in
  let exact_pairs =
    List.map fresh_shelves ~f:(fun fresh -> fresh, claim ~accept:exact fresh)
  in
  let pairs =
    List.map exact_pairs ~f:(fun (fresh, matched) ->
      match matched with
      | Some _ as m -> fresh, m
      | None -> fresh, claim ~accept:same_name fresh)
  in
  let kept = List.filteri previous_shelves ~f:(fun i _ -> not claimed.(i)) in
  pairs, kept
;;

(* The baseline holds the previous [per_call] + [samples] (the fitted slopes
   and the scatter behind them) — plus [models] when the previous run wrote
   it, so the viewer can score the old fit the same way it scores the new
   one. A previous shelf's own [baseline] is dropped — one baseline deep,
   last run only. *)
let with_baseline ~previous fresh_shelf =
  let baseline =
    `Assoc
      ([ "per_call", member_exn "per_call" previous
       ; "samples", member_exn "samples" previous
       ]
       @
       match member "models" previous with
       | Some models -> [ "models", models ]
       | None -> [])
  in
  match fresh_shelf with
  | `Assoc fields ->
    `Assoc
      (List.Assoc.remove fields "baseline" ~equal:String.equal
       @ [ "baseline", baseline ])
  | other -> other
;;

let merge ~previous ~fresh =
  let previous_walls = to_list_exn (member_exn "walls" previous) in
  let fresh_walls = to_list_exn (member_exn "walls" fresh) in
  let find_wall walls file =
    List.find walls ~f:(fun w -> String.equal (wall_file w) file)
  in
  let merge_wall previous_wall fresh_wall =
    let pairs, kept =
      pair_with_previous
        ~previous_shelves:(wall_shelves previous_wall)
        ~fresh_shelves:(wall_shelves fresh_wall)
    in
    let merged =
      List.map pairs ~f:(fun (fresh_shelf, matched) ->
        match matched with
        | Some previous -> with_baseline ~previous fresh_shelf
        | None -> fresh_shelf)
    in
    let shelves =
      List.stable_sort (merged @ kept) ~compare:(fun a b ->
        Int.compare (shelf_line a) (shelf_line b))
    in
    (* Fresh wall fields win, but wall-level fields only the previous file
       carries (written by another runtime version) ride along. *)
    match fresh_wall, previous_wall with
    | `Assoc fresh_fields, `Assoc previous_fields ->
      let merged_fields =
        List.map fresh_fields ~f:(fun (name, v) ->
          if String.equal name "shelves"
          then name, `List shelves
          else name, v)
      in
      let fresh_has name =
        List.Assoc.mem fresh_fields name ~equal:String.equal
      in
      `Assoc
        (merged_fields
         @ List.filter previous_fields ~f:(fun (name, _) ->
           not (fresh_has name)))
    | other, _ -> other
  in
  (* Previous file's wall order first — a filtered rerun shouldn't reshuffle
     the library — then walls new to this run in their fresh order. *)
  let merged_walls =
    List.map previous_walls ~f:(fun previous_wall ->
      match find_wall fresh_walls (wall_file previous_wall) with
      | Some fresh_wall -> merge_wall previous_wall fresh_wall
      | None -> previous_wall)
    @ List.filter fresh_walls ~f:(fun fresh_wall ->
      Option.is_none (find_wall previous_walls (wall_file fresh_wall)))
  in
  `Assoc [ "walls", `List merged_walls ]
;;

let save ~filename =
  let fresh = to_yojson () in
  let trace =
    if Stdlib.Sys.file_exists filename
    then (
      match merge ~previous:(Yojson.Safe.from_file filename) ~fresh with
      | merged -> merged
      | exception exn ->
        eprintf
          "[profile] %s exists but is not a mergeable trace (%s); writing a \
           fresh trace\n\
           %!"
          filename
          (Exn.to_string exn);
        fresh)
    else fresh
  in
  (* [save] runs from at_exit: an unwritable path (say, a directory) must
     cost the warning below, never the program's exit status. *)
  match Yojson.Safe.to_file filename trace with
  | () -> ()
  | exception exn ->
    eprintf
      "[profile] could not write %s (%s); trace not saved\n%!"
      filename
      (Exn.to_string exn)
;;

module For_testing = struct
  let merge = merge
end

(* Exporting is opt-in via the environment so plain runs stay report-only:
   the collector always accumulates (a handful of records), but only an exit
   with [PROFILE_TRACE=path] set writes the file. *)
let () =
  at_exit (fun () ->
    match Sys.getenv env_var with
    | None -> ()
    | Some filename -> save ~filename)
;;
