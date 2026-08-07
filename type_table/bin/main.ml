(* CLI for {!Type_table}. Usage, from the project root:

   dune build @check dune exec type_table/bin/main.exe -- -o type_table.json

   then run the profiled binary with PROFILE_TYPE_TABLE naming that file.
   Scans _build/default by default (override with positional directories);
   @check matters because executables only get .cmt files from it. *)

let default_scan_root = "_build/default"

let () =
  let output = ref "type_table.json" in
  let roots = ref [] in
  Arg.parse
    [ ( "-o"
      , Arg.Set_string output
      , "FILE output path (default type_table.json)" )
    ]
    (fun root -> roots := root :: !roots)
    "type_table [-o FILE] [build-dirs...]  resolve record sites from .cmt \
     files";
  let roots =
    match !roots with [] -> [ default_scan_root ] | roots -> List.rev roots
  in
  let rows = Type_table.table_of_roots roots in
  (match rows with
   | [] ->
     Printf.eprintf
       "[type_table] no record sites found under %s - did you run 'dune \
        build @check'?\n\
        %!"
       (String.concat ", " roots)
   | _ :: _ -> ());
  Yojson.Safe.to_file !output (Type_table.to_json rows);
  Printf.printf "%d sites -> %s\n%!" (List.length rows) !output
;;
