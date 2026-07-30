open Core

type t = {
  rss : int;
  peak_rss : int;
  swap : int;
  rss_anon : int;
  rss_file : int;
  rss_shmem : int;
  minor_faults : int;
  major_faults : int;
  voluntary_ctxt_switches : int;
  nonvoluntary_ctxt_switches : int;
  pte : int;
}

let zero () : t =
  {
    rss = 0;
    peak_rss = 0;
    swap = 0;
    rss_anon = 0;
    rss_file = 0;
    rss_shmem = 0;
    minor_faults = 0;
    major_faults = 0;
    voluntary_ctxt_switches = 0;
    nonvoluntary_ctxt_switches = 0;
    pte = 0;
  }

(* Find "Key:\t  NNN kB" (or "Key:\t  NNN" for non-size fields) in the
   contents of /proc/self/status and return NNN. *)
let read_status_field (contents : string) (key : string) : int =
  let prefix = key ^ ":" in
  let matching_line =
    String.split_lines contents
    |> List.find_map ~f:(fun line ->
         if String.is_prefix line ~prefix
         then Some (String.drop_prefix line (String.length prefix))
         else None)
  in
  match matching_line with
  | None -> failwith (sprintf "no %s field in /proc/self/status" key)
  | Some rest ->
    (match String.strip rest |> String.split ~on:' ' with
     | num :: _ -> Int.of_string num
     | [] -> failwith (sprintf "empty %s field in /proc/self/status" key))
;;

(* /proc/self/stat is one line, space-separated - except field 2 (comm) is
   parenthesized and can itself contain spaces/parens. Find the last ')',
   space-split what follows, pull out minflt (field 10) and majflt
   (field 12). *)
let read_stat_faults (contents : string) : int * int =
  let line = String.strip contents in
  match String.rindex line ')' with
  | None -> failwith "malformed /proc/self/stat: no ')' found"
  | Some close_paren ->
    let rest = String.drop_prefix line (close_paren + 1) in
    let fields =
      String.split rest ~on:' ' |> List.filter ~f:(fun s -> not (String.is_empty s))
    in
    (* fields.(0) is field 3 (state) in /proc/self/stat's own 1-indexed
       numbering, since fields 1-2 (pid, comm) were consumed above. minflt
       is overall field 10 -> index 7 here; majflt is field 12 -> index 9. *)
    (match List.nth fields 7, List.nth fields 9 with
     | Some minflt, Some majflt -> Int.of_string minflt, Int.of_string majflt
     | _ -> failwith "malformed /proc/self/stat: missing flt fields")
;;

let snapshot () : t =
  let status = In_channel.read_all "/proc/self/status" in
  let stat = In_channel.read_all "/proc/self/stat" in
  let minor_faults, major_faults = read_stat_faults stat in
  {
    rss = read_status_field status "VmRSS";
    peak_rss = read_status_field status "VmHWM";
    swap = read_status_field status "VmSwap";
    rss_anon = read_status_field status "RssAnon";
    rss_file = read_status_field status "RssFile";
    rss_shmem = read_status_field status "RssShmem";
    minor_faults;
    major_faults;
    voluntary_ctxt_switches = read_status_field status "voluntary_ctxt_switches";
    nonvoluntary_ctxt_switches =
      read_status_field status "nonvoluntary_ctxt_switches";
    pte = read_status_field status "VmPTE";
  }
;;

let diff (current : t) (baseline : t) : t =
  {
    rss = current.rss - baseline.rss;
    peak_rss = current.peak_rss - baseline.peak_rss;
    swap = current.swap - baseline.swap;
    rss_anon = current.rss_anon - baseline.rss_anon;
    rss_file = current.rss_file - baseline.rss_file;
    rss_shmem = current.rss_shmem - baseline.rss_shmem;
    minor_faults = current.minor_faults - baseline.minor_faults;
    major_faults = current.major_faults - baseline.major_faults;
    voluntary_ctxt_switches =
      current.voluntary_ctxt_switches - baseline.voluntary_ctxt_switches;
    nonvoluntary_ctxt_switches =
      current.nonvoluntary_ctxt_switches - baseline.nonvoluntary_ctxt_switches;
    pte = current.pte - baseline.pte;
  }
;;
