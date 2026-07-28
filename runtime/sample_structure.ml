open Core

type t =
  { mutable runs : int
  ; mutable nanos : Int63.t
  ; mutable memprof_stats : Memprof.Stat.t
  }

let create () =
  { runs = 0; nanos = Int63.zero; memprof_stats = Memprof.Stat.zero () }
;;
