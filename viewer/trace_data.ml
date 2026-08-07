open Core

(* The viewer's half of the babel_trace.json contract. Metric names are data
   discovered from [per_call], not schema — nothing in here hard-codes a
   metric beyond giving "nanos" its time formatting elsewhere. *)

module Sample = struct
  type t =
    { runs : int
    ; metrics : (string * float) list
    }
  [@@deriving sexp_of]

  let value t ~metric = List.Assoc.find t.metrics metric ~equal:String.equal
end

module Fit = struct
  (* The regression model the runtime selected for one metric: the shelf's
     [per_call] slope is this model's "runs" coefficient, and the other terms
     (an intercept on "one", GC-event nuisances) say what else the fit
     charged. Only newer runtimes write it, so readers treat the whole field
     as optional. *)
  type t =
    { predictors : string list
    ; coefficients : float list (* same length, predictor order *)
    ; bic : float option (* omitted by the writer when not finite *)
    }
  [@@deriving sexp_of]

  (* Predictor/coefficient pairs in predictor order. Empty when the two lists
     disagree in length — the parser never keeps such an entry, so this only
     guards hand-built values. *)
  let terms t =
    match List.zip t.predictors t.coefficients with
    | Ok terms -> terms
    | Unequal_lengths -> []
  ;;

  let coefficient t ~predictor =
    List.Assoc.find (terms t) predictor ~equal:String.equal
  ;;

  (* A predictor column's value for one sample: "one" is the constant
     predictor, "runs" lives on the sample itself, and every other name is a
     recorded metric. *)
  let term_value (sample : Sample.t) ~predictor =
    match predictor with
    | "one" -> Some 1.
    | "runs" -> Some (Float.of_int sample.runs)
    | metric -> Sample.value sample ~metric
  ;;

  (* The model's prediction for one sample; [None] when a predictor column is
     missing from the sample (a foreign or truncated trace). *)
  let predict t sample =
    match List.zip t.predictors t.coefficients with
    | Unequal_lengths -> None
    | Ok terms ->
      List.fold terms ~init:(Some 0.) ~f:(fun acc (predictor, coefficient) ->
        Option.both acc (term_value sample ~predictor)
        |> Option.map ~f:(fun (acc, v) -> acc +. (coefficient *. v)))
  ;;
end

module Baseline = struct
  (* A shelf's previous measurement, tucked in by the runtime's merge-on-save
     when the same trace file is written again: the fitted slopes and the
     scatter behind them (plus the models behind the slopes, when the
     previous run wrote them), one run deep. *)
  type t =
    { per_call : (string * float) list
    ; samples : Sample.t list
    ; models : (string * Fit.t) list
    }
  [@@deriving sexp_of]

  let find_model t ~metric =
    List.Assoc.find t.models metric ~equal:String.equal
  ;;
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
    ; rate : float option
      (* fitted words-retained-per-call — the slope of [series], and the
         actual leak signal; [None] when too few batches to fit *)
    ; series : (int * int) list
      (* (cumulative runs, outstanding words) at each measured batch's
         end — the sparkline's points; rising = leaking, flat = kept *)
    }
  [@@deriving sexp_of]
end

(* One band of the allocation-size histogram. Unlike every other figure on
   a shelf this is a distribution rather than a scalar, which is why it is
   not a metric (and so cannot be a book — a book is one number). *)
module Size_bucket = struct
  type t =
    { bucket : string (* opaque label, e.g. "2-2w", "8193-16384w" *)
    ; count : int
    }
  [@@deriving sexp_of]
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
  [@@deriving sexp_of]
end

module Shelf = struct
  type t =
    { function_name : string
    ; line : int
    ; per_call : (string * float) list (* export order: nanos first *)
    ; models : (string * Fit.t) list (* the fit behind each per_call slope *)
    ; summary : (string * float) list (* the metrics no regression fits *)
    ; samples : Sample.t list
    ; baseline : Baseline.t option (* the run before, when re-measured *)
    ; leaks : Leak.t list (* biggest first *)
    ; sizes : (string * Size_bucket.t list) list
      (* heap name -> buckets, smallest first; heap names are data, like
         metric names, so a third heap would need no change here *)
    ; types : Type_row.t list (* fattest first, unresolved rows last *)
    }
  [@@deriving sexp_of]

  (* The selected model behind one metric's slope, when the trace carries it
     — traces written before models existed simply have none. *)
  let find_model t ~metric =
    List.Assoc.find t.models metric ~equal:String.equal
  ;;

  (* The baseline's fitted slope for one metric, when the previous run
     measured it — what the book screen's delta compares against. *)
  let baseline_slope t ~metric =
    Option.bind t.baseline ~f:(fun (b : Baseline.t) ->
      List.Assoc.find b.per_call metric ~equal:String.equal)
  ;;
end

module Wall = struct
  type t =
    { file : string
    ; shelves : Shelf.t list
    }
  [@@deriving sexp_of]
end

type t = { walls : Wall.t list } [@@deriving sexp_of]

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
  (* [`Null]-tolerant readers for the fields older (or hand-merged) traces
     may omit: a missing assoc or list reads as empty. *)
  let metrics_or_empty = function
    | `Null -> []
    | j ->
      to_assoc j
      |> List.filter_map ~f:(fun (name, v) ->
        Option.map (number v) ~f:(fun v -> name, v))
  in
  let samples_or_empty = function
    | `Null -> []
    | j -> to_list j |> List.map ~f:sample
  in
  (* One "models" entry: [None] (skip, don't fail) unless it carries string
     predictors and numeric coefficients of the same length — old and foreign
     traces must keep parsing whatever else they hold. *)
  let fit_or_none j =
    match
      let predictors =
        member "predictors" j |> to_list |> List.map ~f:to_string
      in
      let coefficients =
        member "coefficients" j
        |> to_list
        |> List.map ~f:(fun v ->
          match number v with
          | Some v -> v
          | None -> failwith "non-numeric coefficient")
      in
      if List.length predictors <> List.length coefficients
      then failwith "predictor/coefficient length mismatch";
      { Fit.predictors; coefficients; bic = number (member "bic" j) }
    with
    | fit -> Some fit
    | exception _ -> None
  in
  let models_or_empty = function
    | `Assoc entries ->
      List.filter_map entries ~f:(fun (name, v) ->
        Option.map (fit_or_none v) ~f:(fun fit -> name, fit))
    | _ -> []
  in
  let shelf j =
    { Shelf.function_name = member "function" j |> to_string
    ; line = member "line" j |> to_int
    ; per_call =
        member "per_call" j
        |> to_assoc
        |> List.filter_map ~f:(fun (name, v) ->
          Option.map (number v) ~f:(fun v -> name, v))
    ; models =
        (* absent in traces written before model selection existed *)
        models_or_empty (member "models" j)
    ; summary =
        (* absent in traces written before the summary book existed *)
        metrics_or_empty (member "summary" j)
    ; samples = member "samples" j |> to_list |> List.map ~f:sample
    ; baseline =
        (* present only on shelves a merge-on-save re-measured *)
        (match member "baseline" j with
         | `Null -> None
         | b ->
           Some
             { Baseline.per_call = metrics_or_empty (member "per_call" b)
             ; samples = samples_or_empty (member "samples" b)
             ; models = models_or_empty (member "models" b)
             })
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
             ; rate =
                 (* absent in traces written before per-site rates *)
                 (match member "rate" e with
                  | `Float rate -> Some rate
                  | `Int rate -> Some (Float.of_int rate)
                  | _ -> None)
             ; series =
                 (match member "series" e with
                  | `Null -> []
                  | s ->
                    to_list s
                    |> List.map ~f:(fun point ->
                      ( member "runs" point |> to_int
                      , member "words" point |> to_int )))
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
  (* The line rides along because a name alone is ambiguous: two
     [let%profile] bindings may share a name (nested modules), and a book
     clicked straight off the case must reopen on its own shelf. *)
  type t =
    { function_name : string
    ; line : int
    ; metric : string
    }
  [@@deriving equal, sexp_of]
end

module Book = struct
  type t =
    { id : Book_id.t
    ; value : float
    }
end

(* Thickness works in log base 5: a book five times the value is one step
   fatter, which spreads nearby magnitudes further apart than log10 did. *)
let log5 value = Float.log value /. Float.log 5.

(* Book thickness in px at 1x: t = clamp(8 + 6 * log5 v, 6, 46). The floor
   keeps tiny metrics clickable, the ceiling keeps alloc_large on the shelf. *)
let thickness value =
  Float.clamp_exn (8. +. (6. *. log5 value)) ~min:6. ~max:46.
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
        { Book.id =
            { function_name = shelf.function_name
            ; line = shelf.line
            ; metric
            }
        ; value
        }
    else None)
;;

let books_of_wall (wall : Wall.t) =
  List.concat_map wall.shelves ~f:books_of_shelf
;;

(* Beside its metric books a shelf may shelve special volumes, addressed
   by sentinel metric names rather than [per_call] entries: the almanac
   (["summary"]) and the plates volume below — the shelf's
   distributions, which are not scalars and so can never be books with
   a thickness of their own. A real metric spelled like a sentinel
   would collide; the profiler's are all *_words/*_allocs/*_gcs/nanos,
   so none does. *)
let allocations_metric = "allocations"

(* Whether the shelf has a plates volume to open: any sampled size
   bucket in any heap, or any per-type row. *)
let has_allocations (shelf : Shelf.t) =
  (not (List.is_empty shelf.types))
  || List.exists shelf.sizes ~f:(fun (_, buckets) ->
    not (List.is_empty buckets))
;;

(* The third special volume: the ledger of what this binding's calls
   left outstanding, by allocating line — net retention, where the
   plates volume is gross construction. Its own book for the same
   reason as the plates volume: a per-site table with a time series is
   not a scalar, and buried in a live_* book's margin it answered a
   question nobody could see being asked. *)
let leaks_metric = "leaks"
let has_leaks (shelf : Shelf.t) = not (List.is_empty shelf.leaks)

(* All of a wall's books ranked fattest to thinnest; the head is the hot
   book. Ties break toward shelf order. *)
let sorted_books (wall : Wall.t) =
  List.stable_sort (books_of_wall wall) ~compare:(fun a b ->
    Float.compare b.Book.value a.Book.value)
;;

let hot_book wall = List.hd (sorted_books wall)

let max_log wall =
  books_of_wall wall
  |> List.map ~f:(fun b -> log5 b.Book.value)
  |> List.max_elt ~compare:Float.compare
  |> Option.value ~default:1.
;;

let find_wall t ~file =
  List.find t.walls ~f:(fun w -> String.equal w.Wall.file file)
;;

let find_shelf (wall : Wall.t) ~function_name =
  List.find wall.shelves ~f:(fun s ->
    String.equal s.Shelf.function_name function_name)
;;

(* Two [let%profile] bindings may share a name (nested modules), so anything
   navigating to a specific shelf keys on the line as well. *)
let find_shelf_at (wall : Wall.t) ~function_name ~line =
  List.find wall.shelves ~f:(fun s ->
    String.equal s.Shelf.function_name function_name && s.line = line)
;;
