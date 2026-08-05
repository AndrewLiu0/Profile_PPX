open Core

type matcher =
  | Function of string
  | In_file of
      { file : string
      ; function_name : string
      }

(* Each pattern keeps the text it was parsed from: it's what the at-exit
   warning prints when a pattern never fires. *)
type pattern =
  { text : string
  ; matcher : matcher
  }

type t =
  { raw : string
  ; patterns : pattern list
  }

let env_var = "PROFILE_ONLY"

(* [file:function] splits on the last colon so a future path with a colon in
   it stays on the file side. Whitespace around the colon is noise ("demo.ml:
   fib" means demo.ml:fib); an empty file side degrades to a bare name; a
   pattern naming no function can never match, so it drops rather than
   silently doing nothing. *)
let pattern_of_string text =
  match String.rsplit2 text ~on:':' with
  | None -> Some { text; matcher = Function text }
  | Some (file, function_name) ->
    let file = String.strip file in
    let function_name = String.strip function_name in
    if String.is_empty function_name
    then None
    else if String.is_empty file
    then Some { text; matcher = Function function_name }
    else Some { text; matcher = In_file { file; function_name } }
;;

let of_string raw =
  let patterns =
    String.split raw ~on:','
    |> List.map ~f:String.strip
    |> List.filter ~f:(Fn.non String.is_empty)
    |> List.filter_map ~f:pattern_of_string
  in
  { raw; patterns }
;;

let from_env () =
  match Sys.getenv env_var with
  | None -> None
  | Some raw ->
    let t = of_string raw in
    if List.is_empty t.patterns then None else Some t
;;

(* A pattern's file part matches on the full path or any suffix that starts
   at a [/] boundary: [demo.ml] accepts [demo/demo.ml] but not [my_demo.ml]. *)
let file_matches ~pattern_file ~file =
  String.equal pattern_file file
  || String.is_suffix file ~suffix:("/" ^ pattern_file)
;;

let first_match t ~file ~function_name =
  List.find t.patterns ~f:(fun { matcher; _ } ->
    match matcher with
    | Function name -> String.equal name function_name
    | In_file { file = pattern_file; function_name = name } ->
      String.equal name function_name && file_matches ~pattern_file ~file)
  |> Option.map ~f:(fun p -> p.text)
;;

let matches t ~file ~function_name =
  Option.is_some (first_match t ~file ~function_name)
;;

let pattern_texts t = List.map t.patterns ~f:(fun p -> p.text)
let to_string t = t.raw
