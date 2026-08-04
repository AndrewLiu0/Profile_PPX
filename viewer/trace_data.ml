open Core

(* The viewer's half of the babel_trace.json contract. Metric names are
   data discovered from [per_call], not schema — nothing in here hard-codes
   a metric beyond giving "nanos" its time formatting elsewhere. *)

module Sample = struct
  type t =
    { runs : int
    ; metrics : (string * float) list
    }

  let value t ~metric = List.Assoc.find t.metrics metric ~equal:String.equal
end

(* One allocating call site this shelf's binding left outstanding. Not a
   binding itself: it is wherever the allocation happened, which may be a
   caller's line, and one binding usually owns several. Where the
   [live_words] book says how much a call retains, these say where. *)
module Leak = struct
  type t =
    { site : string (* display form, e.g. "demo/demo.ml:42 (Demo.log_event)" *)
    ; file : string option
    ; line : int option
    ; allocs : int
    ; words : int
    }
end

(* One band of the allocation-size histogram. Unlike every other figure on
   a shelf this is a distribution rather than a scalar, which is why it is
   not a metric (and so cannot be a book — a book is one number). *)
module Size_bucket = struct
  type t =
    { bucket : string (* opaque label, e.g. "2-2w", "8193-16384w" *)
    ; count : int
    }
end

(* One row of the per-type breakdown: what the measured window's record
   constructions were made of, resolved from the build's typedtree and
   already summed per type by the export. Same window and same
   header-free words as the size histogram, so rows decompose the
   allocation books beside them. A distribution again, not a metric.
   [words] is [None] when the export had no table row for the site — the
   count is real, only its size and identity are missing, and
   [type_name] then shows the bare site in angle brackets. *)
module Type_row = struct
  type t =
    { type_name : string (* display form, e.g. "Demo.point" *)
    ; allocs : int
    ; words : int option
    }
end

module Shelf = struct
  type t =
    { function_name : string
    ; line : int
    ; per_call : (string * float) list (* export order: nanos first *)
    ; summary : (string * float) list (* the metrics no regression fits *)
    ; samples : Sample.t list
    ; leaks : Leak.t list (* biggest first *)
    ; sizes : (string * Size_bucket.t list) list
      (* heap name -> buckets, smallest first; heap names are data, like
         metric names, so a third heap would need no change here *)
    ; types : Type_row.t list (* fattest first, unresolved rows last *)
    }
end

module Wall = struct
  type t =
    { file : string
    ; shelves : Shelf.t list
    }
end

type t = { walls : Wall.t list }

let number = function
  | `Float f -> Some f
  | `Int i -> Some (Float.of_int i)
  | `Intlit s -> Float.of_string_opt s
  | _ -> None
;;

let parse_exn json_text =
  let open Yojson.Safe.Util in
  let json = Yojson.Safe.from_string json_text in
  let sample j =
    let metrics =
      to_assoc j
      |> List.filter_map ~f:(fun (name, v) ->
        if String.equal name "runs"
        then None
        else Option.map (number v) ~f:(fun v -> name, v))
    in
    { Sample.runs = member "runs" j |> to_int; metrics }
  in
  let shelf j =
    { Shelf.function_name = member "function" j |> to_string
    ; line = member "line" j |> to_int
    ; per_call =
        member "per_call" j
        |> to_assoc
        |> List.filter_map ~f:(fun (name, v) ->
          Option.map (number v) ~f:(fun v -> name, v))
    ; summary =
        (* absent in traces written before the summary book existed *)
        (match member "summary" j with
         | `Null -> []
         | s ->
           to_assoc s
           |> List.filter_map ~f:(fun (name, v) ->
             Option.map (number v) ~f:(fun v -> name, v)))
    ; samples = member "samples" j |> to_list |> List.map ~f:sample
    ; leaks =
        (* absent in traces written before per-shelf leaks existed *)
        (match member "leaks" j with
         | `Null -> []
         | l ->
           to_list l
           |> List.map ~f:(fun e ->
             let str name =
               match member name e with
               | `String s -> Some s
               | _ -> None
             in
             { Leak.site = Option.value (str "site") ~default:"<unknown location>"
             ; file = str "file"
             ; line =
                 (match member "line" e with
                  | `Int i -> Some i
                  | _ -> None)
             ; allocs = member "allocs" e |> to_int
             ; words = member "words" e |> to_int
             }))
    ; sizes =
        (* absent in traces written before the histogram was exported *)
        (match member "sizes" j with
         | `Null -> []
         | s ->
           to_assoc s
           |> List.map ~f:(fun (heap, buckets) ->
             ( heap
             , to_list buckets
               |> List.map ~f:(fun b ->
                 { Size_bucket.bucket = member "bucket" b |> to_string
                 ; count = member "count" b |> to_int
                 }) )))
    ; types =
        (* absent in traces written before per-type counts existed *)
        (match member "types" j with
         | `Null -> []
         | l ->
           to_list l
           |> List.map ~f:(fun r ->
             { Type_row.type_name = member "type" r |> to_string
             ; allocs = member "allocs" r |> to_int
             ; words =
                 (match member "words" r with
                  | `Int words -> Some words
                  | _ -> None)
             }))
    }
  in
  let wall j =
    { Wall.file = member "file" j |> to_string
    ; shelves = member "shelves" j |> to_list |> List.map ~f:shelf
    }
  in
  { walls = member "walls" json |> to_list |> List.map ~f:wall }
;;

let parse json_text =
  match parse_exn json_text with
  | t -> Ok t
  | exception exn -> Error (Exn.to_string exn)
;;

(* ——— Derived geometry-facing views ——— *)

module Book_id = struct
  type t =
    { function_name : string
    ; metric : string
    }
  [@@deriving equal, sexp_of]
end

module Book = struct
  type t =
    { id : Book_id.t
    ; line : int
    ; value : float
    }
end

(* Book thickness in px at 1x: t = clamp(8 + 6 * log10 v, 6, 46). The floor
   keeps tiny metrics clickable, the ceiling keeps alloc_large on the
   shelf. *)
let thickness value =
  Float.clamp_exn (8. +. (6. *. Float.log10 value)) ~min:6. ~max:46.
;;

(* A zero metric renders no book — and "zero" includes regression noise:
   fitted slopes land at ±1e-7 rather than 0.0, so anything under half a
   hundredth (the printed report's own cutoff) counts as no book. *)
let book_epsilon = 0.005

let books_of_shelf (shelf : Shelf.t) =
  List.filter_map shelf.per_call ~f:(fun (metric, value) ->
    if Float.(value > book_epsilon)
    then
      Some
        { Book.id = { function_name = shelf.function_name; metric }
        ; line = shelf.line
        ; value
        }
    else None)
;;

let books_of_wall (wall : Wall.t) = List.concat_map wall.shelves ~f:books_of_shelf

(* All of a wall's books ranked fattest to thinnest; the head is the hot
   book. Ties break toward shelf order. *)
let sorted_books (wall : Wall.t) =
  List.stable_sort
    (books_of_wall wall)
    ~compare:(fun a b -> Float.compare b.Book.value a.Book.value)
;;

let hot_book wall = List.hd (sorted_books wall)

let max_log wall =
  books_of_wall wall
  |> List.map ~f:(fun b -> Float.log10 b.Book.value)
  |> List.max_elt ~compare:Float.compare
  |> Option.value ~default:1.
;;

let find_wall t ~file = List.find t.walls ~f:(fun w -> String.equal w.Wall.file file)

let find_shelf (wall : Wall.t) ~function_name =
  List.find wall.shelves ~f:(fun s -> String.equal s.Shelf.function_name function_name)
;;

(* Two [let%profile] bindings may share a name (nested modules), so
   anything navigating to a specific shelf keys on the line as well. *)
let find_shelf_at (wall : Wall.t) ~function_name ~line =
  List.find wall.shelves ~f:(fun s ->
    String.equal s.Shelf.function_name function_name && s.line = line)
;;
