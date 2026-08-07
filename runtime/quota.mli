open Core

(** When to stop taking samples *)
type t =
  | Span of Time_float.Span.t
  | Num_calls of int

val default : t

(** [fulfilled t ~start ~num_calls] is [true] once the quota is used up (the
    span has passed or n calls have been made; {!default} is [Span] of
    [Defaults.quota_secs]) *)
val fulfilled : t -> start:Time_float.t -> num_calls:int -> bool

(** Upper bound on total calls implied by the quota *)
val max_count : t -> int
