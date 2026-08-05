open Core

type region =
  { start_addr : int64
  ; end_addr : int64
  ; perms : string
  ; pathname : string
  }

type t = region list

(* Parse one line of /proc/self/maps: "start-end perms offset dev inode
   pathname" pathname is absent (or whitespace-only) for anonymous mappings.

   Addresses are Int64, not the native 63-bit [int]: legacy entries like the
   vsyscall page sit at 0xffffffffff600000, near the top of the full 64-bit
   range, which overflows a 63-bit signed int. *)
let parse_line (line : string) : region =
  let fields =
    String.split line ~on:' '
    |> List.filter ~f:(fun s -> not (String.is_empty s))
  in
  match fields with
  | range :: perms :: _offset :: _dev :: _inode :: rest ->
    let start_addr, end_addr =
      match String.lsplit2 range ~on:'-' with
      | Some (lo, hi) ->
        Int64.of_string ("0x" ^ lo), Int64.of_string ("0x" ^ hi)
      | None -> failwith (sprintf "malformed address range: %s" range)
    in
    { start_addr; end_addr; perms; pathname = String.concat rest ~sep:" " }
  | _ -> failwith (sprintf "malformed /proc/self/maps line: %s" line)
;;

let snapshot () : t =
  In_channel.read_all "/proc/self/maps"
  |> String.split_lines
  |> List.filter ~f:(fun line -> not (String.is_empty (String.strip line)))
  |> List.map ~f:parse_line
;;

let new_regions ~(baseline : t) ~(current : t) : region list =
  List.filter current ~f:(fun r ->
    not
      (List.exists baseline ~f:(fun b ->
         Int64.equal b.start_addr r.start_addr
         && Int64.equal b.end_addr r.end_addr)))
;;

let looks_heap_like (region : region) : bool =
  String.is_empty (String.strip region.pathname)
  && String.length region.perms >= 2
  && Char.equal region.perms.[0] 'r'
  && Char.equal region.perms.[1] 'w'
;;
