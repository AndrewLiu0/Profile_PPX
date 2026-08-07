(* Stdlib [Hashtbl] here, not Core's, and the match-on-exception lookup
   below, all for one property: a steady-state [incr] must not allocate. It
   runs once per instrumented record construction while a [Memprof] tracker
   samples at rate 1.0, so any heap word it allocated would be sampled and
   attributed to the profiled function - the same self-observation trap
   [stop_gc_tracker] once hit (~314 phantom words per bracket).
   [Hashtbl.find] hashes in C, walks the bucket, and either returns the
   stored cell directly or raises the static [Not_found] - no [option], no
   closure, nothing boxed on either path. Only a site's first-ever bump
   allocates: its counter cell, and possibly a table resize. *)

module Counter = struct
  type t =
    { mutable count : int
    ; constant : bool
    (* the ppx judged the literal syntactically constant; a site's
       classification is a property of its source text, so it never changes
       after the first bump *)
    }
end

let by_site : (string, Counter.t) Hashtbl.t = Hashtbl.create 97

(* True for the dynamic extent of a [Babel_bench_runtime.bench] call -
   set/cleared there, alongside [currently_benchmarking], covering the same
   span (direct run through every measured batch). A ppx-generated [incr]
   call is unconditional in the source: it fires for every record literal in
   every instrumented file, whether or not that file has any [%profile]
   binding. This flag is what actually confines counting to "while a profiled
   call is running" - including a plain helper function a profiled call
   happens to invoke, since the flag travels with the call stack, not with
   lexical position in the source. *)
let active = ref false
let set_active is_active = active := is_active
let is_active () = !active

let bump ~site ~constant =
  if !active
  then (
    match Hashtbl.find by_site site with
    | counter -> counter.count <- counter.count + 1
    | exception Not_found ->
      Hashtbl.add by_site site { Counter.count = 1; constant })
;;

let incr ~site = bump ~site ~constant:false
let incr_constant ~site = bump ~site ~constant:true

module Entry = struct
  type t =
    { site : string
    ; count : int
    ; constant : bool
    }
end

type t = Entry.t list

let create () : t =
  Hashtbl.fold
    (fun site (counter : Counter.t) acc ->
      { Entry.site; count = counter.count; constant = counter.constant }
      :: acc)
    by_site
    []
  |> List.sort (fun (a : Entry.t) (b : Entry.t) ->
    Int.compare b.count a.count)
;;

(* Counts only grow, so [current] minus [baseline] cannot go negative; the
   [> 0] filter just drops sites that did not move this window. *)
let diff ~(baseline : t) ~(current : t) : t =
  let before : (string, int) Hashtbl.t = Hashtbl.create 97 in
  List.iter
    (fun (e : Entry.t) -> Hashtbl.replace before e.site e.count)
    baseline;
  List.filter_map
    (fun (e : Entry.t) ->
      let was =
        match Hashtbl.find_opt before e.site with
        | None -> 0
        | Some count -> count
      in
      let count = e.count - was in
      if count > 0 then Some { e with Entry.count } else None)
    current
;;

let to_string (t : t) : string =
  let buf = Buffer.create 256 in
  Buffer.add_string buf "record constructions by site:\n";
  (match t with
   | [] -> Buffer.add_string buf "  (none)\n"
   | entries ->
     List.iter
       (fun (e : Entry.t) ->
         Buffer.add_string
           buf
           (Printf.sprintf
              "  %8d  %s%s\n"
              e.count
              e.site
              (if e.constant then "  (constant literal)" else "")))
       entries);
  Buffer.contents buf
;;
