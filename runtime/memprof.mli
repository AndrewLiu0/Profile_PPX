module Stat : sig
  type t

  val zero : unit -> t
end

type t

val set_print_stats : bool -> unit
val start_gc_tracker : unit -> t
val stop_gc_tracker : t -> Stat.t
