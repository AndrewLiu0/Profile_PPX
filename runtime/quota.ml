open Core

type t =
  | Span of Time_float.Span.t
  | Num_calls of int

let default = Span (Time_float.Span.of_sec Defaults.quota_secs)

let fulfilled t ~start ~num_calls =
  match t with
  | Span span ->
    Time_float.Span.( >= ) (Time_float.diff (Time_float.now ()) start) span
  | Num_calls n -> num_calls >= n
;;

let max_count = function
  | Span _ -> Int.max_value
  | Num_calls n -> n
;;
