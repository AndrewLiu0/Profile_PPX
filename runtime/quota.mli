open Core

(** When to stop taking samples *)
type t =
  | Span of Time_float.Span.t
  | Num_calls of int

val default : t

(** [fulfilled t ~start ~num_calls] is [true] once the quota is used up (1s
    has passed or n calls have been made) *)
val fulfilled : t -> start:Time_float.t -> num_calls:int -> bool

(** Upper bound on total calls implied by the quota *)
val max_count : t -> int
