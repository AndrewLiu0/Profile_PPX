open Core

(* Number dress code, matched to the mock: "24.3 ns", "1.96 µs", "118.0 µs",
   "12.04 w", "4096 w", "1 048 576 w", "log 3.29". *)

(* Thousands grouped with spaces, the engraving convention: 1 048 576. *)
let grouped_int v =
  let s = sprintf "%.0f" (Float.round_nearest v) in
  let neg, digits =
    if String.is_prefix s ~prefix:"-"
    then true, String.drop_prefix s 1
    else false, s
  in
  let n = String.length digits in
  let groups =
    List.groupi (String.to_list digits) ~break:(fun i _ _ ->
      (n - i) mod 3 = 0)
    |> List.map ~f:String.of_char_list
  in
  (if neg then "-" else "") ^ String.concat ~sep:" " groups
;;

(* Three-ish significant figures: 1.96, 24.3, 118.0, 4096. *)
let sig3 v =
  let a = Float.abs v in
  if Float.(a >= 1000.)
  then grouped_int v
  else if Float.(a >= 100.)
  then sprintf "%.1f" v
  else if Float.(a >= 10.)
  then sprintf "%.2f" v
  else sprintf "%.2f" v
;;

let time_units = [ 1e9, "s"; 1e6, "ms"; 1e3, "µs"; 1., "ns" ]

let time_unit_for nanos =
  List.find time_units ~f:(fun (unit_scale, _) ->
    Float.( >= ) nanos unit_scale)
  |> Option.value ~default:(1., "ns")
;;

(* Three-ish significant figures with the unit picked by magnitude: "1.96
   µs", "24.3 ns", "118.0 µs". *)
let nanos v =
  let scale, unit_ = time_unit_for (Float.abs v) in
  let scaled = v /. scale in
  let num =
    if Float.(abs scaled < 10.)
    then sprintf "%.2f" scaled
    else if Float.(abs scaled < 100.)
    then sprintf "%.1f" scaled
    else sig3 scaled
  in
  num ^ " " ^ unit_
;;

(* The time metric's display name follows the unit its value lands in: a book
   worth 2.03 µs is a book of micros, not nanos. Every other metric is its
   own name. *)
let time_name v =
  match snd (time_unit_for (Float.abs v)) with
  | "s" -> "seconds"
  | "ms" -> "millis"
  | "µs" -> "micros"
  | _ -> "nanos"
;;

let metric_name ~metric v =
  if String.equal metric "nanos" then time_name v else metric
;;

let is_words metric = String.is_suffix metric ~suffix:"_words"

(* A metric's per-call value with its unit: time for nanos, "w" for word
   counters, bare numbers for the rest (the metric name is the unit). *)
let metric_value ~metric v =
  if String.equal metric "nanos"
  then nanos v
  else if is_words metric
  then sig3 v ^ " w"
  else sig3 v
;;

let log10_label v = sprintf "%.2f" (Float.log10 v)

(* Axis ticks: a 1/2/5 step sized to give [target] ticks under [max].

   Comparisons use prefix [Float.( > )] rather than a local [Float.(...)]
   open: inside the open, [max_value] silently resolves to [Float.max_value]
   (1.8e308), which type-checks and turns the collect loop into an unbounded
   one. *)
let nice_ticks ~max_value ~target =
  if Float.( <= ) max_value 0.
  then []
  else (
    let raw = max_value /. Float.of_int target in
    let mag = 10. ** Float.round_down (Float.log10 raw) in
    let step =
      let r = raw /. mag in
      if Float.(r <= 1.)
      then mag
      else if Float.(r <= 2.)
      then 2. *. mag
      else if Float.(r <= 2.5)
      then 2.5 *. mag
      else if Float.(r <= 5.)
      then 5. *. mag
      else 10. *. mag
    in
    let rec collect acc v =
      if Float.( > ) v max_value
      then List.rev acc
      else collect (v :: acc) (v +. step)
    in
    collect [] step)
;;
